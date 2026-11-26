(ns georgetown.sim.rules.game.food-market
  (:require
    [datascript.core :as d]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.market :as m]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.rules.util.view :as view]))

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
                                                        (view/offer-stock-limited-uses world offer)))]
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
                                {:remaining-food (view/actor-stock-amount world owner-id :resource/food)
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
         (view/citizen-stock-amount world (:citizen/id citizen) :resource/food))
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
        ;; buyers pay the average unit price, so money exactly matches supplier receipts
        average-price (if (pos? demand-filled)
                        (/ supply-consumed demand-filled)
                        0.0)
        allocation (ration-round-robin orders (long demand-filled))]
    {:food-market/allocation allocation
     :food-market/tenders final-tenders
     :food-market/stats {:demand demand
                         :affordable-demand (->> orders
                                                 (map :units)
                                                 (reduce + 0))
                         :available-supply available-supply
                         :supply demand-filled
                         :clearing-price clearing-price
                         :average-price average-price
                         :cost supply-consumed
                         :unserved-count (- (count citizens) (count allocation))}}))

(defn food-market-facts
  "[eid attribute value] per decision of one market run: citizen food orders, offer fills and the market stats"
  [db market-eid]
  (let [{:food-market/keys [allocation tenders stats]}
        (run-food-market (view/world db #{:world/citizens
                                          :world/actors
                                          :world/improvements
                                          :world/offers}))]
    (concat
      [[market-eid :market/stats stats]]
      (map (fn [[citizen-id units]]
             [(d/entid db [:citizen/id citizen-id]) :citizen/food-order (double units)])
           allocation)
      (keep (fn [tender]
              (let [fill-amount (or (:tender/fill-amount tender) 0)]
                (when (pos? fill-amount)
                  [(d/entid db [:offer/id (:tender/offer-id tender)]) :offer/fill (double fill-amount)])))
            tenders))))

(defn fact-tx
  [eid attribute value]
  [:db/add eid attribute value])

(tr/defrule food-market
  "Citizens order food from actor food-sale offers"
  :what
  [?market :market/resource :resource/food]
  [(food-market-facts $ ?market) [[?e ?attribute ?value] ...]]
  :then
  (fact-tx ?e ?attribute ?value))

(tr/defrule food-purchases
  "Citizens pay for the food they ordered, and receive it"
  :what
  [?citizen :citizen/food-order ?units]
  [?market :market/resource :resource/food]
  [?market :market/stats ?stats]
  [(get ?stats :average-price) ?average-price]
  :then
  (stocks/add ?citizen :citizen/stocks :resource/money (- (* ?units ?average-price)) :flow/food-market)
  (stocks/add ?citizen :citizen/stocks :resource/food ?units :flow/food-market))

(defn labour-per-unit
  [offer-type amount]
  (blueprints/effect-sum {:offer/type offer-type
                          :offer/amount amount}
                         :effect.direction/from-self
                         :resource/labour))

(defn offer-capacity
  [offer-type]
  (or (:offerable/capacity (blueprints/offerables offer-type))
      ##Inf))

(tr/defrule food-sales
  "Sellers are paid for the food they sold, and their improvement uses labour to sell it"
  :what
  [?offer :offer/fill ?fill]
  [?offer :offer/type ?offer-type]
  [?offer :offer/amount ?unit-price]
  [?improvement :improvement/offers ?offer]
  [?lot :lot/improvement ?improvement]
  [?lot :lot/deed ?deed]
  [?actor :actor/deeds ?deed]
  :then
  (stocks/add ?actor :actor/stocks :resource/money (* ?fill ?unit-price) :flow/food-market)
  (stocks/add ?actor :actor/stocks :resource/food (- ?fill) :flow/food-market)
  (stocks/add ?improvement :improvement/stocks :resource/labour (- (* ?fill (labour-per-unit ?offer-type ?unit-price))) :flow/food-selling)
  [:db/add ?offer :offer/utilization (offer-utilization ?fill (offer-capacity ?offer-type))])

(tr/defrule clear-food-orders
  "Food orders last one tick"
  :what
  [?citizen :citizen/food-order ?units]
  :then
  [:db/retract ?citizen :citizen/food-order ?units])

(tr/defrule clear-offer-fills
  "Offer fills last one tick"
  :what
  [?offer :offer/fill ?fill]
  :then
  [:db/retract ?offer :offer/fill ?fill])
