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
  "The lot a bot oligarch builds a house on; nil when it does not invest"
  [world actor-id clearing-price lot-ids]
  (let [lot-id (some-> (seq lot-ids)
                       shuffle
                       first)]
    (when (and lot-id
               (house-profitable? world actor-id clearing-price))
      lot-id)))

;; each bot invests at most once a run, so only the lots taken by earlier bots need tracking
(defn house-investments
  "{:actor-id :lot-id :wild-lot} per bot oligarch that builds a house;
   :wild-lot is set when the lot must first be bought from the homesteaders"
  [island-db]
  (let [{:world/keys [shelter-market-stats free-lots wild-lots] :as world}
        (view/world island-db #{:world/shelter-market-stats :world/free-lots :world/wild-lots :world/actors})
        clearing-price (:clearing-price shelter-market-stats)
        candidate-lots (merge free-lots wild-lots)]
    (when (and clearing-price
               (pos? (or (:unserved-count shelter-market-stats) 0)))
      (->> (bot-ids world)
           (reduce (fn [{:keys [lot-ids] :as memo} actor-id]
                     (if-let [lot-id (investment-lot-id world actor-id clearing-price lot-ids)]
                       (-> memo
                           (update :lot-ids disj lot-id)
                           (update :investments conj {:actor-id actor-id
                                                      :lot-id lot-id
                                                      :wild-lot (wild-lots lot-id)}))
                       memo))
                   {:lot-ids (->> candidate-lots
                                  (filter (fn [[_lot-id lot]]
                                            (blueprints/placeable? :improvement.type/house lot)))
                                  keys
                                  set)
                    :investments []})
           :investments))))

(defn loan-count [island-db actor-eid]
  (count (:actor/loans (d/entity island-db actor-eid))))

(defn house-investment-txs
  "Borrows when short of money, then claims (or buys and clears) the lot and builds the house"
  [{:keys [actor-id money loan-count clearing-price lot-id epoch wild-lot] :as investment}]
  (let [build (-> investment
                  (select-keys [:actor-id :state-actor-id :lot-id :lot :epoch])
                  (assoc :improvement-type :improvement.type/house
                         :offer-amounts {:offer/house.rental (rent clearing-price)}))]
    (concat
      (when (< money (:blueprint/price (blueprints/blueprints :improvement.type/house)))
        (actions/borrow-txs actor-id loan-count))
      (if wild-lot
        ;; wilderness price is 0, so the homesteaders get no refund
        (concat
          (actions/transfer-deed-txs {:actor-id actor-id
                                      :lot-id lot-id
                                      :deed-id (:wild-lot/deed-id wild-lot)
                                      :rate (:wild-lot/rate wild-lot)
                                      :epoch epoch})
          (actions/clear-wild-txs (:wild-lot/improvement-id wild-lot))
          (actions/build-txs build))
        (actions/claim-and-build-txs build)))))

(tr/defrule oligarch-investment
  "At night, bot oligarchs borrow and build a house when rent covers the loan payment"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [(house-investments $) [?investment ...]]
  [(get ?investment :actor-id) ?actor-id]
  [(get ?investment :lot-id) ?lot-id]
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
                         :wild-lot (:wild-lot ?investment)
                         :lot {:lot/x ?x
                               :lot/y ?y}
                         :epoch ?epoch}))
