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
  [world]
  (->> (:world/offers world)
       (filter (fn [offer]
                 (= :offer.category/food-sale (:offer/category offer))))
       (map (fn [offer]
              (let [capacity (or (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                                 ##Inf)
                    ;; stock-limited by the market's own food and work
                    quantity (Math/floor
                               (min capacity
                                    (view/offer-stock-limited-uses world offer)))]
                {:tender/offer-id (:offer/id offer)
                 :tender/actor-id (:offer/owner-id offer)
                 :tender/improvement-id (:offer/improvement-id offer)
                 :tender/unit-price (:offer/amount offer)
                 :tender/capacity capacity
                 :tender/work-per-unit (blueprints/effect-sum offer :effect.direction/from-self :resource/work)
                 :tender/supply [:resource/food quantity]
                 :tender/demand [:resource/money (* quantity (:offer/amount offer))]})))))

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
  ;; so it reads as full when the actor runs out of food or work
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
  [island-db market-eid]
  (let [{:food-market/keys [allocation tenders stats]}
        (run-food-market (view/world island-db #{:world/citizens
                                          :world/actors
                                          :world/improvements
                                          :world/offers}))]
    (concat
      [[market-eid :market/stats stats]]
      (map (fn [[citizen-id units]]
             [(d/entid island-db [:citizen/id citizen-id]) :citizen/food-order (double units)])
           allocation)
      (keep (fn [tender]
              (let [fill-amount (or (:tender/fill-amount tender) 0)]
                (when (pos? fill-amount)
                  [(d/entid island-db [:offer/id (:tender/offer-id tender)]) :offer/fill (double fill-amount)])))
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

(defn self-uses
  "[resource amount-per-unit] per resource the offer takes from its improvement's stocks"
  [offer-type amount]
  (let [offer {:offer/type offer-type
               :offer/amount amount}]
    (->> (:offerable/effects (blueprints/offerables offer-type))
         (keep (fn [[direction resource _amount]]
                 (when (= :effect.direction/from-self direction)
                   resource)))
         distinct
         (map (fn [resource]
                [resource (blueprints/effect-sum offer :effect.direction/from-self resource)])))))

(defn self-use-flow
  [resource]
  (if (= :resource/work resource)
    :flow/food-selling
    :flow/food-market))

(defn self-use-txs
  [improvement offer-type unit-price fill]
  (->> (self-uses offer-type unit-price)
       (map (fn [[resource per-unit]]
              (stocks/add improvement :improvement/stocks resource (- (* fill per-unit)) (self-use-flow resource))))))

(defn offer-capacity
  [offer-type]
  (or (:offerable/capacity (blueprints/offerables offer-type))
      ##Inf))

(tr/defrule food-sales
  "Sellers are paid for the food they sold, which leaves their market's stock along with the work to sell it"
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
  (self-use-txs ?improvement ?offer-type ?unit-price ?fill)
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
