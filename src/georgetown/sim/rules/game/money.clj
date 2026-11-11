(ns georgetown.sim.rules.game.money
  (:require
    [datascript.core :as d]
    [event.render :as-alias render]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.events :as events]))

(defn interest-demurrage-rate [ratio]
  ;; to prevent hoarding / incentive cash spending, money loses value over time
  ;; bad things happen when actors lose all their money, and when citizens lose all their money
  ;; target a 50:50 split, with larger % the further away from 50:50
  ;; which should act as a regulator
  ;; y = 0.005 * ln( x / ( 1 - x ) )
  (cond
    (<= ratio 0)
    10
    (<= 1 ratio)
    0.01
    :else
    (- 1 (* 0.005 (Math/log (/ ratio
                               (- 1 ratio)))))))

(defn actor-type-money-total [db actor-type]
  (or (d/q '[:find (sum ?amount) .
             :with ?stock
             :in $ ?actor-type
             :where
             [?actor :actor/type ?actor-type]
             [?actor :actor/stocks ?stock]
             [?stock :stock/resource :resource/money]
             [?stock :stock/amount ?amount]]
           db
           actor-type)
      0.0))

(defn citizen-money-total [db]
  (or (d/q '[:find (sum ?amount) .
             :with ?stock
             :where
             [_ :citizen/stocks ?stock]
             [?stock :stock/resource :resource/money]
             [?stock :stock/amount ?amount]]
           db)
      0.0))

(defn net-money-total [db]
  (+ (actor-type-money-total db :actor.type/state)
     (actor-type-money-total db :actor.type/oligarch)
     (citizen-money-total db)))

(defn cash-ratio [db]
  (let [net-money (net-money-total db)]
    (if (zero? net-money)
      0
      (/ (actor-type-money-total db :actor.type/oligarch) net-money))))

(defn demurrage-delta [money rate]
  (- (* money rate) money))

(tr/defrule stabilization-rate
  "The demurrage rate follows the oligarchs' share of all money"
  :what
  [?island :island/id _]
  [(cash-ratio $) ?ratio]
  [(interest-demurrage-rate ?ratio) ?rate]
  :then
  [:db/add ?island :island/stabilization-rate (double ?rate)])

(tr/defrule demurrage
  "Oligarch cash gains or loses value to regulate the oligarch:citizen money split; the government is the counterparty"
  :what
  [_ :island/stabilization-rate ?rate]
  [?government :actor/type :actor.type/state]
  [?government :actor/stocks ?government-stock]
  [?government-stock :stock/resource :resource/money]
  [?actor :actor/type :actor.type/oligarch]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?stock :stock/amount ?money]
  [(pos? ?money)]
  :then
  [:tr/update ?stock :stock/amount + (demurrage-delta ?money ?rate)]
  [:tr/update ?government-stock :stock/amount - (demurrage-delta ?money ?rate)]
  [:tr/update ?actor :actor/private-stats assoc
   :stats.private/stabilization-payment (double (demurrage-delta ?money ?rate))])

(defn closed-private-stats
  [{:stats.private/keys [opening-balance stabilization-payment]} money]
  {:stats.private/net-cashflow (double (- money (or opening-balance 0)))
   :stats.private/stabilization-payment (double (or stabilization-payment 0))})

(tr/defrule close-private-stats
  "Oligarchs' net cashflow for the tick"
  :what
  [?actor :actor/type :actor.type/oligarch]
  [(get-else $ ?actor :actor/private-stats {}) ?private-stats]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?stock :stock/amount ?money]
  :then
  [:db/add ?actor :actor/private-stats (closed-private-stats ?private-stats ?money)])

;; docs.bankruptcy - if an actor's money balance ever falls below 0, they are bankrupt;
;; they stay on the island, flagged, without property
(tr/defrule bankruptcy
  "Oligarchs with a negative balance go bankrupt; the government absorbs the debt"
  :what
  [?actor :actor/type :actor.type/oligarch]
  [?actor :actor/id ?actor-id]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?stock :stock/amount ?money]
  [(neg? ?money)]
  [?government :actor/type :actor.type/state]
  [?government :actor/stocks ?government-stock]
  [?government-stock :stock/resource :resource/money]
  :then
  [:db/add ?actor :actor/bankrupt? true]
  [:db/add ?stock :stock/amount 0.0]
  [:tr/update ?government-stock :stock/amount + ?money]
  (events/event
    {:event/type :event.type/actor-bankrupt
     :event/render [[::render/actor {:actor-id ?actor-id}]
                    " went bankrupt"]}))

(tr/defrule foreclose-improvements
  "Bankrupt actors' improvements are removed"
  :what
  [?actor :actor/bankrupt? true]
  [?actor :actor/deeds ?deed]
  [?lot :lot/deed ?deed]
  [?lot :lot/improvement ?improvement]
  :then
  [:db/retractEntity ?improvement])

(tr/defrule foreclose-deeds
  "Bankrupt actors' lots become free"
  :what
  [?actor :actor/bankrupt? true]
  [?actor :actor/deeds ?deed]
  :then
  [:db/retractEntity ?deed])

(tr/defrule write-off-loans
  "Bankrupt actors' loans are written off"
  :what
  [?actor :actor/bankrupt? true]
  [?actor :actor/loans ?loan]
  :then
  [:db/retractEntity ?loan])
