(ns georgetown.sim.rules.allocation
  (:require
    [clojure.set :as set]
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.allocate :as allocate]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.util.math :as math]
    [georgetown.sim.world :as world]))

(defn productivity [citizen weights]
  (if (seq weights)
    (->> weights
         (map (fn [[skill weight]]
                (* (get citizen skill 0.0) weight)))
         (reduce +))
    1.0))

(defn grow-skills [citizen weights]
  (->> weights
       (reduce (fn [citizen* [skill weight]]
                 (update citizen* skill
                         (fn [level]
                           (math/clamp01 (+ level
                                            (* constants/learn-rate
                                               (get citizen* (blueprints/skill->talent skill))
                                               weight
                                               (- 1 level)))))))
               citizen)))

(defn apply-assignment-effects
  [world citizen-id offer]
  (let [offerable (blueprints/offerables (:offer/type offer))
        citizen (get-in world [:world/citizens citizen-id])
        productivity-factor (productivity citizen (:offerable/skill-productivity-weights offerable))
        world (update-in world [:world/citizens citizen-id]
                         grow-skills (:offerable/skill-productivity-weights offerable))]
    (->> (:offerable/effects offerable)
         (reduce (fn [world* [direction target _ :as effect]]
                   (let [amount (blueprints/resolve-effect-amount offer effect)]
                     (case direction
                       :effect.direction/from-citizen
                       (case target
                         :resource/time world*
                         :resource/money (world/update-citizen-savings world* citizen-id (- amount))
                         world*)
                       :effect.direction/to-citizen
                       (cond
                         (= :resource/money target)
                         (world/update-citizen-savings world* citizen-id amount)
                         (contains? #{:citizen/physical-stress :citizen/mental-stress
                                      :citizen/skill.intellect :citizen/skill.fitness :citizen/skill.social} target)
                         (update-in world* [:world/citizens citizen-id target]
                                    (fn [value] (math/clamp01 (+ value amount))))
                         (= :resource/food target)
                         (world/update-citizen-stock world* citizen-id target +
                                                     (* amount productivity-factor))
                         :else
                         world*)
                       :effect.direction/from-actor
                       (if (= :resource/money target)
                         (world/update-actor-money world* (:offer/owner-id offer) (- amount))
                         (world/update-actor-stock world* (:offer/owner-id offer) target - amount))
                       :effect.direction/to-actor
                       (if (= :resource/money target)
                         (world/update-actor-money world* (:offer/owner-id offer) amount)
                         (world/update-actor-stock world* (:offer/owner-id offer) target +
                                                   (* amount productivity-factor)))
                       :effect.direction/from-self
                       (world/update-improvement-stock world* (:offer/improvement-id offer) target - amount)
                       :effect.direction/to-self
                       (world/update-improvement-stock world* (:offer/improvement-id offer) target +
                                                       (* amount productivity-factor)))))
                 world))))

(defn offer-effective-capacity
  "Blueprint capacity, further limited by the improvement's stocks; nil when unlimited"
  [world offer]
  (let [capacity (:offerable/capacity (blueprints/offerables (:offer/type offer)))
        stock-limit (world/offer-stock-limited-uses world offer)
        effective (if capacity
                    (min capacity stock-limit)
                    stock-limit)]
    (when (not= ##Inf effective)
      effective)))

(defn shift-time-offers
  [world]
  (let [shift (:world/shift world)]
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
         (remove (fn [offer]
                   (and (some? (:allocate/capacity offer))
                        (zero? (:allocate/capacity offer))))))))

(defn previous-unhoused-citizen-ids
  [{:world/keys [previous-public-stats citizens]}]
  (->> (:sim.out/citizen-states previous-public-stats)
       (keep (fn [[citizen-id citizen-state]]
               (when (and (:citizen-state/unhoused? citizen-state)
                          (contains? citizens citizen-id))
                 citizen-id)))
       set))

(defn actor-budgets
  [actors]
  (->> actors
       (map (fn [[actor-id actor]]
              [actor-id
               (max 0 (:actor/money-balance actor))]))
       (into {})))

(defn housed-citizen-ids
  [shift-allocations shift-offers]
  (->> shift-allocations
       (keep (fn [[citizen-id offer-id]]
               (when (some->> offer-id
                              shift-offers
                              blueprints/shelter-offer?)
                 citizen-id)))
       set))

(defn shift-allocation
  {:rule/description "Citizens are assigned to time offers (jobs, leisure and, at night, shelter) for the shift"
   :rule/inputs #{:world/shift :world/offers :world/citizens :world/actors :world/improvements
                  :world/food-market-stats :world/shelter-market-stats :world/previous-public-stats}
   :rule/mutates #{:world/utilizations}
   :rule/outputs #{:world/shift-offers :world/shift-allocations :world/unhoused-citizen-ids
                   :world/public-stats}}
  [world]
  (let [night? (= :time-shift/night (:world/shift world))
        time-offers (shift-time-offers world)
        budgets (actor-budgets (:world/actors world))
        prices {:food-price (get-in world [:world/food-market-stats :clearing-price])
                :shelter-price (get-in world [:world/shelter-market-stats :clearing-price])}
        allocations (allocate/allocate-shift
                      {:allocate.in/citizens (vals (:world/citizens world))
                       :allocate.in/offers time-offers
                       :allocate.in/actor-budgets budgets
                       :allocate.in/food-price (:food-price prices)
                       :allocate.in/shelter-price (:shelter-price prices)
                       :allocate.in/idle-stress (if night?
                                                  constants/unhoused-stress-increase
                                                  0.0)})
        offers-by-id (->> time-offers
                          (map (fn [offer]
                                 [(:offer/id offer) offer]))
                          (into {}))
        assigned-counts (->> allocations
                             vals
                             (remove nil?)
                             frequencies)
        employed-citizen-ids (->> allocations
                                  (keep (fn [[citizen-id offer-id]]
                                          (when (some->> offer-id
                                                         offers-by-id
                                                         allocate/paid-offer?)
                                            citizen-id)))
                                  set)
        job-seeker-ids (->> (:world/citizens world)
                            (keep (fn [[citizen-id citizen]]
                                    (when (allocate/job-seeker? citizen prices)
                                      citizen-id)))
                            set)
        unhoused-citizen-ids (if night?
                               (->> (keys (:world/citizens world))
                                    (remove (housed-citizen-ids allocations offers-by-id))
                                    set)
                               (previous-unhoused-citizen-ids world))]
    {:world/shift-offers offers-by-id
     :world/shift-allocations allocations
     :world/unhoused-citizen-ids unhoused-citizen-ids
     :world/utilizations (->> offers-by-id
                              (reduce (fn [memo [offer-id offer]]
                                        (let [capacity (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                                              assigned (get assigned-counts offer-id 0)]
                                          (assoc memo offer-id
                                                 (double
                                                   (if capacity
                                                     (/ assigned capacity)
                                                     (if (pos? assigned) 1 0))))))
                                      (:world/utilizations world)))
     :world/public-stats {:sim.out/employed-count (count employed-citizen-ids)
                          :sim.out/idle-count (->> allocations
                                                   vals
                                                   (filter nil?)
                                                   count)
                          :sim.out/job-seeker-count (count job-seeker-ids)
                          :sim.out/job-seekers-employed-count (count (set/intersection job-seeker-ids
                                                                                      employed-citizen-ids))
                          :sim.out/job-openings (allocate/job-openings time-offers budgets)
                          :sim.out/citizen-states (->> (keys (:world/citizens world))
                                                       (map (fn [citizen-id]
                                                              [citizen-id
                                                               {:citizen-state/unhoused? (contains? unhoused-citizen-ids citizen-id)
                                                                :citizen-state/last-activity (if-let [offer-id (allocations citizen-id)]
                                                                                               (:offer/type (offers-by-id offer-id))
                                                                                               :activity/idle)}]))
                                                       (into {}))}}))

(defn shift-effects
  {:rule/description "Assigned offers apply their effects; at night, shelter results update the shelter market and unhoused citizens are stressed"
   :rule/inputs #{:world/shift :world/shift-offers :world/shift-allocations :world/unhoused-citizen-ids}
   :rule/mutates #{:world/citizens :world/actors :world/improvements :world/shelter-market-stats}
   :rule/outputs #{:world/public-stats}}
  [{:world/keys [shift shift-offers shift-allocations unhoused-citizen-ids] :as world}]
  (let [night? (= :time-shift/night shift)
        housed-ids (housed-citizen-ids shift-allocations shift-offers)
        rent-paid (->> housed-ids
                       (map (fn [citizen-id]
                              (:allocate/citizen-money-cost (shift-offers (shift-allocations citizen-id)))))
                       (reduce + 0.0))]
    (-> (->> shift-allocations
             (reduce (fn [world* [citizen-id offer-id]]
                       (if offer-id
                         (apply-assignment-effects world* citizen-id (shift-offers offer-id))
                         world*))
                     world))
        (cond->
          night?
          (-> (as-> world*
                (reduce (fn [memo citizen-id]
                          (update-in memo [:world/citizens citizen-id]
                                     citizen/stress-citizen constants/unhoused-stress-increase))
                        world*
                        unhoused-citizen-ids))
              (update :world/shelter-market-stats merge
                      {:supply (count housed-ids)
                       :cost rent-paid
                       :average-price (if (seq housed-ids)
                                        (/ rent-paid (count housed-ids))
                                        0.0)
                       :unserved-count (count unhoused-citizen-ids)})))
        (as-> world*
          (assoc world* :world/public-stats
                 {:sim.out/unhoused-count (:unserved-count (:world/shelter-market-stats world*))
                  :sim.out/resources {:resource/shelter (:world/shelter-market-stats world*)}}))
        (select-keys [:world/citizens
                      :world/actors
                      :world/improvements
                      :world/shelter-market-stats
                      :world/public-stats]))))

(def rules
  [#'shift-allocation
   #'shift-effects])


#_(rcf/enable!)

(rcf/tests
  "shift-time-offers"
  (let [world-with-labour
        (fn [labour]
          {:world/shift :time-shift/morning
           :world/improvements {:gym {:improvement/type :improvement.type/gym
                                      :improvement/stocks {:resource/labour {:stock/resource :resource/labour
                                                                             :stock/amount labour}}}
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

    "no labour stock: labour-consuming offer is dropped; others keep blueprint capacity"
    (capacities-by-offer-id (world-with-labour 0.0))
    := {:gym-job 1
        :stroll 50}

    "labour stock limits capacity (0.12 / 0.05 per workout = 2)"
    (capacities-by-offer-id (world-with-labour 0.12))
    := {:workout 2.0
        :gym-job 1
        :stroll 50}

    "ample labour stock: blueprint capacity wins"
    (capacities-by-offer-id (world-with-labour 100.0))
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
