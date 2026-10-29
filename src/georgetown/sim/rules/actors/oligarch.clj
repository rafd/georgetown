(ns georgetown.sim.rules.actors.oligarch
  (:require
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.world :as world]))

(defn bot-ids [world]
  (->> (world/oligarchs world)
       (keep (fn [[actor-id actor]]
               (when (:actor/bot? actor)
                 actor-id)))))

(defn oligarch-rents
  {:rule/description "At night, bot oligarchs set house rents to the shelter clearing price"
   :rule/inputs #{:world/shift :world/shelter-market-stats :world/offers :world/actors}
   :rule/outputs #{:world/txs}}
  [{:world/keys [shift shelter-market-stats offers] :as world}]
  (let [clearing-price (:clearing-price shelter-market-stats)
        bot-ids (set (bot-ids world))]
    {:world/txs (if (and (= :time-shift/night shift)
                         clearing-price)
                  (let [rent (Math/round (double clearing-price))]
                    (->> offers
                         (filter (fn [offer]
                                   (and (= :offer/house.rental (:offer/type offer))
                                        (contains? bot-ids (:offer/owner-id offer))
                                        (not= rent (:offer/amount offer)))))
                         (mapv (fn [offer]
                                 (actions/set-offer-amount-tx (:offer/id offer) rent)))))
                  [])}))

(defn house-profitable?
  [world actor-id clearing-price]
  (let [daily-revenue (* clearing-price
                         (:offerable/capacity (blueprints/offerables :offer/house.rental)))
        daily-loan-payment (-> (get-in world [:world/actors actor-id :actor/loan-count] 0)
                               debt/next-potential-loan
                               :loan/daily-payment-amount)]
    (< daily-loan-payment daily-revenue)))

(defn invest
  [world actor-id clearing-price]
  (let [price (:blueprint/price (blueprints/blueprints :improvement.type/house))
        lot-id (some-> (keys (:world/free-lots world))
                       shuffle
                       first)]
    (if (and lot-id
             (house-profitable? world actor-id clearing-price))
      (-> world
          (cond->
            (< (get-in world [:world/actors actor-id :actor/money-balance]) price)
            (actions/borrow actor-id))
          (actions/claim-and-build {:actor-id actor-id
                                    :lot-id lot-id
                                    :improvement-type :improvement.type/house
                                    :offer-amounts {:offer/house.rental (Math/round (double clearing-price))}}))
      world)))

(defn oligarch-investment
  {:rule/description "At night, bot oligarchs borrow and build a house when rent covers the loan payment"
   :rule/inputs #{:world/shift :world/shelter-market-stats :world/epoch}
   :rule/mutates #{:world/free-lots :world/actors}
   :rule/outputs #{:world/txs :world/events}}
  [{:world/keys [shift shelter-market-stats] :as world}]
  (let [clearing-price (:clearing-price shelter-market-stats)]
    (-> (if (and (= :time-shift/night shift)
                 clearing-price
                 (pos? (or (:unserved-count shelter-market-stats) 0)))
          (->> (bot-ids world)
               (reduce (fn [memo actor-id]
                         (invest memo actor-id clearing-price))
                       world))
          world)
        (select-keys [:world/free-lots :world/actors :world/txs :world/events])
        (as-> outputs
          (merge {:world/txs []
                  :world/events []}
                 outputs)))))

(def rules
  [#'oligarch-rents
   #'oligarch-investment])
