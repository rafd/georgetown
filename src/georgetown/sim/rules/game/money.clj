(ns georgetown.sim.rules.game.money
  (:require
    [datascript.core :as d]
    [event.render :as-alias render]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.events :as events]
    [georgetown.sim.rules.util.stocks :as stocks]))

(defn interest-demurrage-rate [ratio]
  ;; to prevent hoarding / incentive cash spending, money loses value over time
  ;; bad things happen when actors lose all their money, and when citizens lose all their money
  ;; target a 50:50 split, with larger % the further away from 50:50
  ;; which should act as a regulator
  ;; y = 1 - 0.005 * ln( x / ( 1 - x ) ), x clamped to [0.01, 0.99]
  (let [x (-> ratio (max 0.01) (min 0.99))]
    (- 1 (* 0.005 (Math/log (/ x (- 1 x)))))))

(defn citizen-rate
  "Citizens get the mirror of the oligarch rate"
  [oligarch-rate]
  (- 2 oligarch-rate))

(defn actor-type-money-total [island-db actor-type]
  (or (d/q '[:find (sum ?amount) .
             :with ?stock
             :in $ ?actor-type
             :where
             [?actor :actor/type ?actor-type]
             [?actor :actor/stocks ?stock]
             [?stock :stock/resource :resource/money]
             [?stock :stock/amount ?amount]]
           island-db
           actor-type)
      0.0))

(defn citizen-money-total [island-db]
  (or (d/q '[:find (sum ?amount) .
             :with ?stock
             :where
             [_ :citizen/stocks ?stock]
             [?stock :stock/resource :resource/money]
             [?stock :stock/amount ?amount]]
           island-db)
      0.0))

(defn cash-ratio
  "Oligarchs' share of oligarch + citizen money"
  [island-db]
  (let [oligarch-money (actor-type-money-total island-db :actor.type/oligarch)
        private-money (+ oligarch-money (citizen-money-total island-db))]
    (if (pos? private-money)
      (/ oligarch-money private-money)
      0)))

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
  (stocks/transfer {:from ?government
                    :from-attr :actor/stocks
                    :to ?actor
                    :to-attr :actor/stocks
                    :resource :resource/money
                    :amount (demurrage-delta ?money ?rate)
                    :flow :flow/demurrage})
  [:tr/update ?actor :actor/private-stats assoc
   :stats.private/stabilization-payment (double (demurrage-delta ?money ?rate))])

(tr/defrule citizens-demurrage
  "Citizen cash moves opposite to oligarch cash; the government is the counterparty"
  :what
  [_ :island/stabilization-rate ?rate]
  [?government :actor/type :actor.type/state]
  [?government :actor/stocks ?government-stock]
  [?government-stock :stock/resource :resource/money]
  [?citizen :citizen/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?stock :stock/amount ?money]
  [(pos? ?money)]
  :then
  (stocks/transfer {:from ?government
                    :from-attr :actor/stocks
                    :to ?citizen
                    :to-attr :citizen/stocks
                    :resource :resource/money
                    :amount (demurrage-delta ?money (citizen-rate ?rate))
                    :flow :flow/citizens-demurrage}))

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
  (stocks/transfer {:from ?government
                    :from-attr :actor/stocks
                    :to ?actor
                    :to-attr :actor/stocks
                    :resource :resource/money
                    :amount (- ?money)
                    :flow :flow/bankruptcy})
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
  (stocks/departure ?improvement :improvement/stocks :flow/bankruptcy)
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
  [?loan :loan/amount ?amount]
  :then
  (stocks/record-for ?actor :actor/stocks :resource/debt :flow/write-off (- ?amount))
  [:db/retractEntity ?loan])
