(ns georgetown.sim.rules.food-market
  (:require
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.market :as m]
    [georgetown.sim.world :as world]))

(defn food-sale-tenders
  "Sequential per actor, so combined offers cannot sell more food than the actor holds."
  [world]
  (->> (:world/offers world)
       (filter (fn [offer]
                 (= :offer.category/food-sale (:offer/category offer))))
       (group-by :offer/owner-id)
       (mapcat (fn [[owner-id owner-offers]]
                 (:tenders
                   (->> owner-offers
                        (reduce (fn [{:keys [remaining-food tenders]} offer]
                                  (let [labour-needed (blueprints/effect-sum offer :effect.direction/from-self :resource/labour)
                                        capacity (or (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                                                     ##Inf)
                                        quantity (Math/floor
                                                   (min remaining-food
                                                        capacity
                                                        (world/offer-stock-limited-uses world offer)))]
                                    {:remaining-food (- remaining-food quantity)
                                     :tenders (conj tenders
                                                    {:tender/offer-id (:offer/id offer)
                                                     :tender/actor-id owner-id
                                                     :tender/improvement-id (:offer/improvement-id offer)
                                                     :tender/unit-price (:offer/amount offer)
                                                     :tender/capacity capacity
                                                     :tender/labour-per-unit labour-needed
                                                     :tender/supply [:resource/food quantity]
                                                     :tender/demand [:resource/money (* quantity (:offer/amount offer))]})}))
                                {:remaining-food (world/actor-stock-amount world owner-id :resource/food)
                                 :tenders []})))))))

(defn ration-round-robin
  "Returns citizen-id -> units; 1 unit per order per round until supply runs out."
  [orders supply]
  (loop [queue (into clojure.lang.PersistentQueue/EMPTY (shuffle orders))
         supply supply
         allocation {}]
    (if (or (empty? queue)
            (not (pos? supply)))
      allocation
      (let [{:keys [citizen units] :as order} (peek queue)
            citizen-id (:citizen/id citizen)
            allocated (inc (get allocation citizen-id 0))]
        (recur (cond-> (pop queue)
                 (< allocated units) (conj order))
               (dec supply)
               (assoc allocation citizen-id allocated))))))

(defn offer-utilization
  ;; the tender fill ratio is relative to the stock-limited quantity,
  ;; so it reads as full when the actor runs out of food or labour
  [fill-amount capacity]
  (double
    (if (= ##Inf capacity)
      (if (pos? fill-amount)
        1
        0)
      (/ fill-amount capacity))))

(defn citizen-food-wanted
  [world citizen]
  (-> (- constants/citizen-food-stock-target
         (world/citizen-stock-amount world (:citizen/id citizen) :resource/food))
      Math/floor
      long
      (max 0)))

(defn run-food-market
  [world]
  (let [tenders (food-sale-tenders world)
        citizens (->> (:world/citizens world)
                      vals
                      (filter (fn [citizen]
                                (pos? (citizen-food-wanted world citizen)))))
        {:keys [clearing-price demand orders demand-filled supply-consumed final-tenders available-supply]}
        (m/clear-market :resource/food citizens tenders (fn [citizen]
                                                        (citizen-food-wanted world citizen)))
        average-price (if (pos? demand-filled)
                        (/ supply-consumed demand-filled)
                        0.0)
        allocation (ration-round-robin orders (long demand-filled))]
    (-> world
        ;; buyers pay the average unit price, so money exactly matches supplier receipts
        (as-> world*
          (reduce (fn [memo [citizen-id units]]
                    (-> memo
                        (world/update-citizen-savings citizen-id (- (* units average-price)))
                        (world/update-citizen-stock citizen-id :resource/food + units)))
                  world*
                  allocation))
        (as-> world*
          (reduce (fn [memo tender]
                    (let [fill-amount (or (:tender/fill-amount tender) 0)
                          revenue (* fill-amount (:tender/unit-price tender))]
                      (-> memo
                          (world/update-actor-money (:tender/actor-id tender) revenue)
                          (world/update-actor-stock (:tender/actor-id tender) :resource/food - fill-amount)
                          (world/update-improvement-stock (:tender/improvement-id tender) :resource/labour -
                                                          (* fill-amount (:tender/labour-per-unit tender 0.0)))
                          (assoc-in [:world/utilizations (:tender/offer-id tender)]
                                    (offer-utilization fill-amount (:tender/capacity tender))))))
                  world*
                  final-tenders))
        (assoc :world/food-market-stats
               {:demand demand
                :affordable-demand (->> orders
                                        (map :units)
                                        (reduce + 0))
                :available-supply available-supply
                :supply demand-filled
                :clearing-price clearing-price
                :average-price average-price
                :cost supply-consumed
                :unserved-count (- (count citizens) (count allocation))}))))

(defn food-market
  {:rule/description "Citizens buy food from actor food-sale offers"
   :rule/inputs #{:world/offers}
   :rule/mutates #{:world/citizens :world/actors :world/improvements :world/utilizations}
   :rule/outputs #{:world/food-market-stats :world/public-stats}}
  [world]
  (-> world
      run-food-market
      (as-> world*
        (assoc world* :world/public-stats
               {:sim.out/resources {:resource/food (:world/food-market-stats world*)}}))
      (select-keys [:world/citizens
                    :world/actors
                    :world/improvements
                    :world/utilizations
                    :world/food-market-stats
                    :world/public-stats])))

(def rules
  [#'food-market])
