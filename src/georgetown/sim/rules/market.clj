(ns georgetown.sim.rules.market
  (:require
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.market :as m]
    [georgetown.sim.constants :as constants]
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
                   (reduce
                     (fn [{:keys [remaining-food tenders]} offer]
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
                      :tenders []}
                     owner-offers))))))

(defn housing-tenders
  [world]
  (->> (:world/offers world)
       (filter blueprints/shelter-offer?)
       (map (fn [offer]
              (let [capacity (or (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                                 0)
                    ;; var-less shelter (homesteads) is free
                    rent (or (:offer/amount offer) 0)]
                {:tender/offer-id (:offer/id offer)
                 :tender/actor-id (:offer/owner-id offer)
                 :tender/improvement-id (:offer/improvement-id offer)
                 :tender/unit-price rent
                 :tender/supply [:resource/shelter capacity]
                 :tender/demand [:resource/money (* capacity rent)]})))))

(defn affordable-units
  [savings wanted clearing-price]
  (cond
    (nil? clearing-price) 0
    (zero? clearing-price) wanted
    :else (min wanted (long (Math/floor (/ savings clearing-price))))))

(defn clear-market
  "Two passes: pass 1 sets the clearing price; citizens buy only the units they
  can afford at it; pass 2, at the reduced demand, determines which suppliers sell."
  [resource citizens tenders demand-fn]
  (let [demand (->> citizens
                    (map demand-fn)
                    (reduce + 0))
        total-savings (->> citizens
                           (map :citizen/savings)
                           (reduce + 0.0))
        {clearing-price :market/clearing-unit-price}
        (m/market resource demand
                  :resource/money total-savings
                  tenders)
        orders (->> citizens
                    (map (fn [citizen]
                           {:citizen citizen
                            :units (affordable-units (:citizen/savings citizen)
                                                     (demand-fn citizen)
                                                     clearing-price)}))
                    (filter (fn [order]
                              (pos? (:units order)))))
        buyers (map :citizen orders)
        {demand-filled :market/demand-filled
         supply-consumed :market/supply-consumed
         final-tenders :market/tenders}
        (m/market resource (->> orders
                                (map :units)
                                (reduce + 0))
                  :resource/money (->> buyers
                                       (map :citizen/savings)
                                       (reduce + 0.0))
                  tenders)]
    {:clearing-price clearing-price
     :demand demand
     :orders orders
     :buyers buyers
     :demand-filled demand-filled
     :supply-consumed supply-consumed
     :final-tenders final-tenders
     :available-supply (->> tenders
                            (map (fn [tender]
                                   (second (:tender/supply tender))))
                            (reduce + 0))}))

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
        (clear-market :resource/food citizens tenders (fn [citizen]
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
   :rule/inputs #{:world/offers :world/citizens :world/actors
                  :world/improvements :world/utilizations}
   :rule/outputs #{:world/citizens :world/actors :world/improvements :world/utilizations
                   :world/food-market-stats :world/public-stats}}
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

(defn shelter-market
  {:rule/description "At night, housing offers set the shelter clearing price; allocation decides who rents"
   :rule/inputs #{:world/shift :world/offers :world/citizens :world/previous-public-stats}
   :rule/outputs #{:world/shelter-market-stats}}
  [{:world/keys [shift citizens previous-public-stats] :as world}]
  {:world/shelter-market-stats
   (if (= :time-shift/night shift)
     (let [citizens (vals citizens)
           {:keys [clearing-price buyers available-supply]}
           (clear-market :resource/shelter citizens (housing-tenders world) (constantly 1))]
       {:demand (count citizens)
        :affordable-demand (count buyers)
        :available-supply available-supply
        :clearing-price clearing-price})
     ;; shelter is rented once a day, so day shifts report last night
     (get-in previous-public-stats [:sim.out/resources :resource/shelter]))})

(def rules
  [#'food-market
   #'shelter-market])
