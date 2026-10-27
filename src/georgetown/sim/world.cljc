(ns georgetown.sim.world
  (:require
    [georgetown.sim.blueprints :as blueprints]))

(defn actor-stock-amount [world actor-id resource]
  (or (get-in world [:world/actors actor-id :actor/stocks resource :stock/amount])
      0.0))

(defn improvement-stock-amount [world improvement-id resource]
  (or (get-in world [:world/improvements improvement-id :improvement/stocks resource :stock/amount])
      0.0))

(defn offer-stock-limited-uses
  "How many times an offer can be served from its improvement's stocks (##Inf when it consumes none)"
  [world offer]
  (->> (:offerable/effects (blueprints/offerables (:offer/type offer)))
       (keep (fn [[direction resource _amount]]
               (when (= :effect.direction/from-self direction)
                 resource)))
       distinct
       (map (fn [resource]
              (Math/floor
                (/ (improvement-stock-amount world (:offer/improvement-id offer) resource)
                   (blueprints/effect-sum offer :effect.direction/from-self resource)))))
       (reduce min ##Inf)))

(defn citizen-stock-amount [world citizen-id resource]
  (or (get-in world [:world/citizens citizen-id :citizen/stocks resource :stock/amount])
      0.0))

(defn actor-ids-of-type [world actor-type]
  (->> (:world/actors world)
       (keep (fn [[actor-id actor]]
               (when (= actor-type (:actor/type actor))
                 actor-id)))))

(defn oligarchs [world]
  (->> (:world/actors world)
       (filter (fn [[_actor-id actor]]
                 (= :actor.type/oligarch (:actor/type actor))))
       (into {})))

(defn state-actor-id [world]
  (first (actor-ids-of-type world :actor.type/state)))

(defn state-money-balance [world]
  (get-in world [:world/actors (state-actor-id world) :actor/money-balance] 0))

(defn update-actor-stock [world actor-id resource f amount]
  (update-in world [:world/actors actor-id :actor/stocks resource]
             (fn [stock]
               (-> (or stock {:stock/resource resource
                              :stock/amount 0.0})
                   (update :stock/amount (fn [existing]
                                           (max 0.0 (f existing amount))))))))

(defn update-improvement-stock [world improvement-id resource f amount]
  (update-in world [:world/improvements improvement-id :improvement/stocks resource]
             (fn [stock]
               (-> (or stock {:stock/resource resource
                              :stock/amount 0.0})
                   (update :stock/amount (fn [existing]
                                           (max 0.0 (f existing amount))))))))

(defn update-citizen-stock [world citizen-id resource f amount]
  (update-in world [:world/citizens citizen-id :citizen/stocks resource]
             (fn [stock]
               (-> (or stock {:stock/resource resource
                              :stock/amount 0.0})
                   (update :stock/amount (fn [existing]
                                           (max 0.0 (f existing amount))))))))

(defn update-actor-money [world actor-id amount]
  (update-in world [:world/actors actor-id :actor/money-balance] + amount))

(defn update-citizen-savings [world citizen-id amount]
  (update-in world [:world/citizens citizen-id :citizen/savings]
             (fn [savings]
               (max 0.0 (+ savings amount)))))
