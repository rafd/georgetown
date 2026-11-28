(ns georgetown.sim.rules.game.actors.oligarch
  (:require
    [datascript.core :as d]
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.view :as view]
    [georgetown.sim.time :as time]))

(defn bot-ids [world]
  (->> (view/oligarchs world)
       (keep (fn [[actor-id actor]]
               (when (and (:actor/bot? actor)
                          (not (:actor/bankrupt? actor)))
                 actor-id)))))

(defn rent [clearing-price]
  (Math/round (double clearing-price)))

(tr/defrule oligarch-rents
  "At night, bot oligarchs set house rents to the shelter clearing price"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?market :market/resource :resource/shelter]
  [?market :market/stats ?stats]
  [(get ?stats :clearing-price) ?clearing-price]
  [(rent ?clearing-price) ?rent]
  [?actor :actor/type :actor.type/oligarch]
  [?actor :actor/bot? true]
  [?actor :actor/deeds ?deed]
  [?lot :lot/deed ?deed]
  [?lot :lot/improvement ?improvement]
  [?improvement :improvement/offers ?offer]
  [?offer :offer/type :offer/house.rental]
  [?offer :offer/amount ?amount]
  [(not= ?rent ?amount)]
  :then
  [:db/add ?offer :offer/amount ?rent])

(defn house-profitable?
  [world actor-id clearing-price]
  (let [daily-revenue (* clearing-price
                         (:offerable/capacity (blueprints/offerables :offer/house.rental)))
        daily-loan-payment (-> (get-in world [:world/actors actor-id :actor/loan-count] 0)
                               debt/next-potential-loan
                               :loan/daily-payment-amount)]
    (< daily-loan-payment daily-revenue)))

(defn investment-lot-id
  "The free lot a bot oligarch builds a house on; nil when it does not invest"
  [world actor-id clearing-price free-lot-ids]
  (let [lot-id (some-> (seq free-lot-ids)
                       shuffle
                       first)]
    (when (and lot-id
               (house-profitable? world actor-id clearing-price))
      lot-id)))

;; each bot invests at most once a run, so only the lots taken by earlier bots need tracking
(defn house-investments
  "[actor-id lot-id] per bot oligarch that builds a house"
  [island-db]
  (let [{:world/keys [shelter-market-stats free-lots] :as world}
        (view/world island-db #{:world/shelter-market-stats :world/free-lots :world/actors})
        clearing-price (:clearing-price shelter-market-stats)]
    (when (and clearing-price
               (pos? (or (:unserved-count shelter-market-stats) 0)))
      (->> (bot-ids world)
           (reduce (fn [{:keys [free-lot-ids] :as memo} actor-id]
                     (if-let [lot-id (investment-lot-id world actor-id clearing-price free-lot-ids)]
                       (-> memo
                           (update :free-lot-ids disj lot-id)
                           (update :investments conj [actor-id lot-id]))
                       memo))
                   {:free-lot-ids (->> free-lots
                                       (filter (fn [[_lot-id lot]]
                                                 (blueprints/placeable? :improvement.type/house lot)))
                                       keys
                                       set)
                    :investments []})
           :investments))))

(defn loan-count [island-db actor-eid]
  (count (:actor/loans (d/entity island-db actor-eid))))

(defn house-investment-txs
  "Borrows when short of money, then claims the lot and builds the house"
  [{:keys [actor-id money loan-count clearing-price] :as investment}]
  (concat
    (when (< money (:blueprint/price (blueprints/blueprints :improvement.type/house)))
      (actions/borrow-txs actor-id loan-count))
    (actions/claim-and-build-txs (-> investment
                                     (select-keys [:actor-id :state-actor-id :lot-id :lot :epoch])
                                     (assoc :improvement-type :improvement.type/house
                                            :offer-amounts {:offer/house.rental (rent clearing-price)})))))

(tr/defrule oligarch-investment
  "At night, bot oligarchs borrow and build a house when rent covers the loan payment"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [(house-investments $) [[?actor-id ?lot-id] ...]]
  [?actor :actor/id ?actor-id]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?stock :stock/amount ?money]
  [(loan-count $ ?actor) ?loan-count]
  [?lot :lot/id ?lot-id]
  [?lot :lot/x ?x]
  [?lot :lot/y ?y]
  [?state :actor/type :actor.type/state]
  [?state :actor/id ?state-id]
  [?market :market/resource :resource/shelter]
  [?market :market/stats ?stats]
  [(get ?stats :clearing-price) ?clearing-price]
  :then
  (house-investment-txs {:actor-id ?actor-id
                         :money ?money
                         :loan-count ?loan-count
                         :clearing-price ?clearing-price
                         :state-actor-id ?state-id
                         :lot-id ?lot-id
                         :lot {:lot/x ?x
                               :lot/y ?y}
                         :epoch ?epoch}))
