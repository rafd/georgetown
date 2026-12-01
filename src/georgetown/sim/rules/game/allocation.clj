(ns georgetown.sim.rules.game.allocation
  (:require
    [clojure.set :as set]
    [datascript.core :as d]
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.allocate :as allocate]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.view :as view]
    [georgetown.sim.time :as time]
    [georgetown.sim.util.math :as math]))

(defn offer-effective-capacity
  "Blueprint capacity, further limited by the improvement's stocks; nil when unlimited"
  [world offer]
  (let [capacity (:offerable/capacity (blueprints/offerables (:offer/type offer)))
        stock-limit (min (view/offer-stock-limited-uses world offer)
                         (view/offer-site-work-limited-uses world offer))
        effective (if capacity
                    (min capacity stock-limit)
                    stock-limit)]
    (when (not= ##Inf effective)
      effective)))

;; low, medium, high
(def wild-value-bucket-count 3)

(defn wild-value-bucket
  "0 .. bucket-count - 1"
  [yield-factor]
  (-> (* yield-factor wild-value-bucket-count)
      Math/floor
      long
      (max 0)
      (min (dec wild-value-bucket-count))))

(defn wild-value-bucket-factor
  "the bucket's middle yield factor"
  [bucket]
  (/ (+ bucket 0.5)
     wild-value-bucket-count))

(defn with-wild-value
  "Wild offers carry a coarse expected yield, so the allocator values a depleted lot less;
  coarse, so that lots in a bucket still differ only by travel (see allocate/nearest-group-offers)"
  [wild-yield-factors offer]
  (if-let [yield-factor (get wild-yield-factors (:offer/improvement-id offer))]
    (let [bucket (wild-value-bucket yield-factor)]
      (assoc offer
        :allocate/value-bucket bucket
        :allocate/food-factor (wild-value-bucket-factor bucket)))
    offer))

(defn shift-time-offers
  [world]
  (let [shift (:world/shift world)
        ;; get, not a keyword call: tests pass plain world maps without it
        wild-yield-factors (get world :world/wild-yield-factors)]
    (->> (:world/offers world)
         (filter (fn [offer]
                   (and (= :offer.category/time (:offer/category offer))
                        (contains? (:offerable/time-shifts (blueprints/offerables (:offer/type offer)))
                                   shift))))
         (map (fn [offer]
                (assoc offer
                  :allocate/citizen-money-cost (blueprints/effect-sum offer :effect.direction/from-citizen :resource/money)
                  :allocate/wage (blueprints/effect-sum offer :effect.direction/from-actor :resource/money)
                  :allocate/capacity (offer-effective-capacity world offer))))
         (map (fn [offer]
                (with-wild-value wild-yield-factors offer)))
         (remove (fn [offer]
                   (and (some? (:allocate/capacity offer))
                        (zero? (:allocate/capacity offer))))))))

(defn unhoused-tagged-citizen-ids
  [citizens]
  (->> citizens
       (keep (fn [[citizen-id citizen]]
               (when (contains? (:citizen/tags citizen) :citizen.tag/unhoused)
                 citizen-id)))
       set))

(defn actor-budgets
  [actors]
  (->> actors
       (map (fn [[actor-id actor]]
              [actor-id
               (max 0 (view/actor-money actor))]))
       (into {})))

(def allocation-world-keys
  #{:world/shift :world/offers :world/citizens-with-traits :world/actors :world/improvements
    :world/food-market-stats :world/shelter-market-stats :world/wild-yield-factors})

(defn allocation-inputs
  [world]
  {:night? (= :time-shift/night (:world/shift world))
   :time-offers (shift-time-offers world)
   :budgets (actor-budgets (:world/actors world))
   :prices {:food-price (get-in world [:world/food-market-stats :clearing-price])
            :shelter-price (get-in world [:world/shelter-market-stats :clearing-price])}})

(defn shift-assignments
  "[citizen-id offer-id] per citizen with a time offer this shift"
  [island-db]
  (let [world (view/world island-db allocation-world-keys)
        {:keys [night? time-offers budgets prices]} (allocation-inputs world)]
    (->> (allocate/allocate-shift
           {:allocate.in/citizens (vals (:world/citizens-with-traits world))
            :allocate.in/offers time-offers
            :allocate.in/actor-budgets budgets
            :allocate.in/food-price (:food-price prices)
            :allocate.in/shelter-price (:shelter-price prices)
            :allocate.in/idle-stress (if night?
                                       constants/unhoused-stress-increase
                                       0.0)})
         (filter (fn [[_citizen-id offer-id]]
                   offer-id))
         vec)))

(tr/defrule clear-assignments
  "Assignments last one shift"
  :what
  [?citizen :citizen/offer ?offer]
  :then
  [:db/retract ?citizen :citizen/offer ?offer])

(tr/defrule shift-allocation
  "Citizens are assigned to time offers (jobs, leisure and, at night, shelter) for the shift"
  :what
  [?island :island/id _]
  [(shift-assignments $) [[?citizen-id ?offer-id] ...]]
  [?citizen :citizen/id ?citizen-id]
  [?offer :offer/id ?offer-id]
  :then
  [:db/add ?citizen :citizen/offer ?offer])

;; before stock-effects, so budgets and stocks are the allocation's inputs
(defn labour-market-stats
  [island-db]
  (let [world (view/world island-db allocation-world-keys)
        {:keys [time-offers budgets prices]} (allocation-inputs world)
        citizens (:world/citizens-with-traits world)
        offers-by-id (->> time-offers
                          (map (fn [offer]
                                 [(:offer/id offer) offer]))
                          (into {}))
        employed-citizen-ids (->> citizens
                                  (keep (fn [[citizen-id citizen]]
                                          (when (some->> (get-in citizen [:citizen/offer :offer/id])
                                                         offers-by-id
                                                         allocate/paid-offer?)
                                            citizen-id)))
                                  set)
        job-seeker-ids (->> citizens
                            (keep (fn [[citizen-id citizen]]
                                    (when (allocate/job-seeker? citizen prices)
                                      citizen-id)))
                            set)]
    {:employed-count (count employed-citizen-ids)
     :idle-count (->> (vals citizens)
                      (remove :citizen/offer)
                      count)
     :job-seeker-count (count job-seeker-ids)
     :job-seekers-employed-count (count (set/intersection job-seeker-ids
                                                         employed-citizen-ids))
     :job-openings (allocate/job-openings time-offers budgets)}))

(tr/defrule labour-market
  "Employment and job openings for the shift"
  :what
  [?market :market/resource :resource/labour]
  [(labour-market-stats $) ?stats]
  :then
  [:db/add ?market :market/stats ?stats])

(defn assigned-count [island-db offer-eid]
  (count (d/q '[:find ?citizen
                :in $ ?offer
                :where
                [?citizen :citizen/offer ?offer]]
              island-db
              offer-eid)))

(defn assigned-utilization [offer-type assigned]
  (let [capacity (:offerable/capacity (blueprints/offerables offer-type))]
    (double
      (if capacity
        (/ assigned capacity)
        1))))

(tr/defrule assigned-utilizations
  "Time offers are used by the citizens assigned to them"
  :what
  [?citizen :citizen/offer ?offer]
  [?offer :offer/type ?offer-type]
  [(assigned-count $ ?offer) ?assigned]
  :then
  [:db/add ?offer :offer/utilization (assigned-utilization ?offer-type ?assigned)])

(defn housed? [island-db citizen-eid]
  (boolean
    (some-> (:citizen/offer (d/entity island-db citizen-eid))
            blueprints/shelter-offer?)))

;; shelter is allocated at night; day shifts keep last night's tags
(tr/defrule tag-unhoused
  "At night, citizens without shelter are unhoused"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?citizen :citizen/id _]
  (not [?citizen :citizen/tags :citizen.tag/unhoused])
  (not [(housed? $ ?citizen)])
  :then
  [:db/add ?citizen :citizen/tags :citizen.tag/unhoused])

(tr/defrule untag-housed
  "At night, citizens with shelter are no longer unhoused"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?citizen :citizen/tags :citizen.tag/unhoused]
  [(housed? $ ?citizen)]
  :then
  [:db/retract ?citizen :citizen/tags :citizen.tag/unhoused])

;; after shift-effects/attribute-effects, whose travel stress starts from the previous lot
(tr/defrule relocate
  "Citizens end the shift at the lot of their assigned offer"
  :what
  [?citizen :citizen/offer ?offer]
  [?improvement :improvement/offers ?offer]
  [?lot :lot/improvement ?improvement]
  :then
  [:db/add ?citizen :citizen/lot ?lot])

(tr/defrule unhoused->stress
  "At night, unhoused citizens become stressed"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?citizen :citizen/tags :citizen.tag/unhoused]
  [?citizen :citizen/physical-stress ?physical-stress]
  [?citizen :citizen/mental-stress ?mental-stress]
  :then
  {:db/id ?citizen
   :citizen/physical-stress (math/clamp01 (+ ?physical-stress constants/unhoused-stress-increase))
   :citizen/mental-stress (math/clamp01 (+ ?mental-stress constants/unhoused-stress-increase))})


#_(rcf/enable!)

(rcf/tests
  "shift-time-offers"
  (let [world-with-work
        (fn [work]
          {:world/shift :time-shift/morning
           :world/improvements {:gym {:improvement/type :improvement.type/gym
                                      :improvement/stocks {:resource/work {:stock/resource :resource/work
                                                                           :stock/amount work}}}
                                :park {:improvement/type :improvement.type/park
                                       :improvement/stocks {}}}
           :world/offers [{:offer/id :workout
                           :offer/type :offer/gym.workout
                           :offer/amount 5
                           :offer/owner-id :actor-1
                           :offer/improvement-id :gym
                           :offer/category :offer.category/time}
                          {:offer/id :gym-job
                           :offer/type :offer/gym.job
                           :offer/amount 10
                           :offer/owner-id :actor-1
                           :offer/improvement-id :gym
                           :offer/category :offer.category/time}
                          {:offer/id :stroll
                           :offer/type :offer/park.leisure
                           :offer/owner-id :actor-1
                           :offer/improvement-id :park
                           :offer/category :offer.category/time}]})
        capacities-by-offer-id
        (fn [world]
          (->> (shift-time-offers world)
               (map (fn [offer]
                      [(:offer/id offer) (:allocate/capacity offer)]))
               (into {})))]

    "no work stock: work-consuming offer is dropped; others keep blueprint capacity"
    (capacities-by-offer-id (world-with-work 0.0))
    := {:gym-job 1
        :stroll 50}

    "work stock limits capacity (0.12 / 0.05 per workout = 2)"
    (capacities-by-offer-id (world-with-work 0.12))
    := {:workout 2.0
        :gym-job 1
        :stroll 50}

    "ample work stock: blueprint capacity wins"
    (capacities-by-offer-id (world-with-work 100.0))
    := {:workout 15
        :gym-job 1
        :stroll 50})

  "rental is a night time-offer whose money cost is the rent"
  (let [world {:world/improvements {:house {:improvement/type :improvement.type/house
                                            :improvement/stocks {}}}
               :world/offers [{:offer/id :rental
                               :offer/type :offer/house.rental
                               :offer/amount 3
                               :offer/owner-id :actor-1
                               :offer/improvement-id :house
                               :offer/category :offer.category/time}]}]
    (->> (shift-time-offers (assoc world :world/shift :time-shift/night))
         (map (fn [offer]
                [(:offer/id offer) (:allocate/citizen-money-cost offer) (:allocate/wage offer) (:allocate/capacity offer)])))
    := [[:rental 3 0 2]]
    (shift-time-offers (assoc world :world/shift :time-shift/morning))
    := []))
