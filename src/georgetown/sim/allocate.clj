(ns georgetown.sim.allocate
  (:require
    [hyperfiddle.rcf :as rcf]
    [taoensso.telemere :as t]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.time :as time]
    [georgetown.sim.util.ortools :as ortools]))

(defn days-of-savings
  "Food is bought every shift, shelter once a night"
  [savings {:keys [food-price shelter-price]}]
  (let [daily-living-cost (+ (* time/ticks-per-day (or food-price 0.0))
                             (or shelter-price 0.0))]
    (/ savings (max daily-living-cost 0.01))))

(defn job-seeker?
  "Savings cover fewer than job-seeker-days of living costs"
  [citizen prices]
  (< (days-of-savings (citizen/money citizen) prices)
     constants/job-seeker-days))

(defn paid-offer?
  [offer]
  (pos? (:allocate/wage offer)))

(defn job-openings
  "Paid slots this shift; per owner, capped by how many wages the budget covers.
  Uses the owner's lowest wage, so mixed-wage owners get an upper bound."
  [offers actor-budgets]
  (->> offers
       (filter paid-offer?)
       (group-by :offer/owner-id)
       (map (fn [[owner-id owner-offers]]
              (let [capacity-sum (->> owner-offers
                                      (map (fn [offer]
                                             (or (:allocate/capacity offer)
                                                 ##Inf)))
                                      (reduce + 0.0))
                    budget-slots (Math/floor (/ (get actor-budgets owner-id 0)
                                                (->> owner-offers
                                                     (map :allocate/wage)
                                                     (reduce min))))]
                (min capacity-sum budget-slots))))
       (reduce + 0.0)
       long))

;; convex, so relief matters more when stress is high (emigration risk is perceived-stress^4)
(defn stress-cost
  [preference stress]
  (* (- 1 preference)
     (+ stress (* stress stress))))

(defn stress-marginal-cost
  [preference stress]
  (* (- 1 preference)
     (+ 1 (* 2 stress))))

(defn citizen-offer-joy
  "Joy a citizen expects from spending the current shift on an offer
  (nil = idle, which at night means going unhoused: :idle-stress).
  Ending the shift unable to afford the next meal counts as expected hunger stress.
  Travelling from the citizen's lot to the offer's lot counts as physical stress."
  [citizen offer {:keys [idle-stress food-price effect-sum] :as context}]
  (let [offerable (blueprints/offerables (:offer/type offer))
        weights (:offerable/skill-productivity-weights offerable)
        income (effect-sum offer :effect.direction/to-citizen :resource/money)
        money-cost (effect-sum offer :effect.direction/from-citizen :resource/money)
        savings-after (max 0.0 (+ (citizen/money citizen) (- income money-cost)))
        ;; wild offers carry their expected yield (allocation/with-wild-value)
        food-after (+ (citizen/food citizen)
                      (* (or (:allocate/food-factor offer) 1.0)
                         (effect-sum offer :effect.direction/to-citizen :resource/food)))
        anticipated-stress (+ (if offer 0.0 (or idle-stress 0.0))
                              (if (and (< food-after 1)
                                       (< savings-after (or food-price 0.0)))
                                constants/hungry-stress-increase
                                0.0))
        travel-stress (if offer
                        (citizen/travel-stress (:citizen/lot citizen) (:offer/lot offer))
                        0.0)
        ;; food in stock is valued as meals that no longer need to be bought
        days-of-savings (days-of-savings (+ savings-after
                                            (* food-after (or food-price 0.0)))
                                         context)
        ;; log, not saturating: marginal value of a day of savings is 1/(1 + days),
        ;; so a wage matters both when broke and with weeks of savings
        security-term (* (:citizen/preference.security citizen)
                         (Math/log (+ 1.0 days-of-savings)))
        activity-term (->> (:offerable/activity-weights offerable)
                           (map (fn [[preference weight]]
                                  (* (get citizen preference 0.0)
                                     weight)))
                           (reduce + 0.0))
        self-improvement-term (* (:citizen/preference.self-improvement citizen)
                                 (->> weights
                                      (map (fn [[skill weight]]
                                             (* weight
                                                (get citizen (blueprints/skill->talent skill))
                                                (- 1 (get citizen skill)))))
                                      (reduce + 0.0)))
        ;; not clamped at 1 (the sim clamps), so stress added at max stress still costs
        stress-relief-term (->> {:citizen/physical-stress :citizen/preference.physical-stress
                                 :citizen/mental-stress :citizen/preference.mental-stress}
                                (map (fn [[stress-key preference-key]]
                                       (let [preference (get citizen preference-key)
                                             stress (get citizen stress-key)
                                             effect (+ anticipated-stress
                                                       (if offer
                                                         (effect-sum offer :effect.direction/to-citizen stress-key)
                                                         0.0))
                                             stress-after-unclamped (max 0.0 (+ stress effect))]
                                         (- (stress-cost preference stress)
                                            (stress-cost preference stress-after-unclamped)))))
                                (reduce + 0.0))
        ;; separate from stress-relief-term, so travel still counts when relief takes stress to 0;
        ;; otherwise all equal offers tie and citizens swap lots at random
        travel-term (- (* (stress-marginal-cost (:citizen/preference.physical-stress citizen)
                                                (:citizen/physical-stress citizen))
                          travel-stress))]
    (max 0.0
         (+ (* constants/joy-weight-security security-term)
            (* constants/joy-weight-activity activity-term)
            (* constants/joy-weight-self-improvement self-improvement-term)
            (* constants/joy-weight-stress (+ stress-relief-term travel-term))))))

(defn greedy-allocations
  "Feasible {citizen-id offer-id}, highest coefficient first"
  [{:keys [pairs actor-budgets]}]
  (->> pairs
       (sort-by (fn [pair]
                  (- (:pair/coefficient pair))))
       (reduce (fn [{:keys [allocations remaining-capacities remaining-budgets] :as memo}
                    {[citizen-id offer-id] :pair/id offer :pair/offer}]
                 (let [owner-id (:offer/owner-id offer)
                       wage (:allocate/wage offer)
                       capacity (get remaining-capacities offer-id (:allocate/capacity offer))
                       budget (get remaining-budgets owner-id (get actor-budgets owner-id 0))]
                   (if (or (contains? allocations citizen-id)
                           (and capacity
                                (< capacity 1))
                           (and (paid-offer? offer)
                                (< budget (Math/round (double wage)))))
                     memo
                     (cond-> (assoc-in memo [:allocations citizen-id] offer-id)
                       capacity
                       (assoc-in [:remaining-capacities offer-id] (dec capacity))
                       (paid-offer? offer)
                       (assoc-in [:remaining-budgets owner-id] (- budget (Math/round (double wage))))))))
               {:allocations {}
                :remaining-capacities {}
                :remaining-budgets {}})
       :allocations))

;; offers of one group differ only by lot, so for each citizen their joy differs only by travel;
;; a citizen considers the nearest ones of a large group (wilderness, shore), enough for
;; everyone on its lot plus some spare, which keeps the solver's pair count small
(def nearest-offer-spare-count 4)

;; wild groups are split into value buckets, and each bucket adds its own spares
(def nearest-bucket-offer-spare-count 2)

(defn offer-group-key [offer]
  [(:offer/type offer)
   (:offer/amount offer)
   (:offer/owner-id offer)
   (:allocate/value-bucket offer)])

(defn nearest-group-offers
  [{:keys [group-offers lot citizens-on-lot]}]
  (let [capacity (or (->> group-offers
                          (keep :allocate/capacity)
                          (reduce min ##Inf))
                     ##Inf)
        spare-count (if (:allocate/value-bucket (first group-offers))
                      nearest-bucket-offer-spare-count
                      nearest-offer-spare-count)
        offer-count (if (= ##Inf capacity)
                      spare-count
                      (+ spare-count
                         (long (Math/ceil (/ citizens-on-lot capacity)))))]
    (if (<= (count group-offers) offer-count)
      group-offers
      (->> group-offers
           (sort-by (fn [offer]
                      (environment/lot-distance lot (:offer/lot offer))))
           (take offer-count)))))

(defn candidate-offers-by-lot
  "citizen lot -> offers to consider (all of small groups, the nearest of large ones)"
  [citizens offers]
  (let [groups (vals (group-by offer-group-key offers))
        citizen-count-by-lot (frequencies (map :citizen/lot citizens))]
    (->> citizen-count-by-lot
         (map (fn [[lot citizens-on-lot]]
                [lot (->> groups
                          (mapcat (fn [group-offers]
                                    (nearest-group-offers {:group-offers group-offers
                                                           :lot lot
                                                           :citizens-on-lot citizens-on-lot})))
                          vec)]))
         (into {}))))

(defn allocate-shift
  "Assigns each citizen's current shift to at most one time-offer (nil = idle),
  maximizing the sum over citizens of sqrt(joy of the chosen offer), subject to
  offer capacities and actor wage budgets.
  The solver is time-limited; a greedy solution warm-starts it and is the fallback
  when it finds nothing in time."
  [{:allocate.in/keys [citizens offers actor-budgets food-price shelter-price idle-stress]}]
  (let [context {:food-price food-price
                 :shelter-price shelter-price
                 :idle-stress (or idle-stress 0.0)
                 :effect-sum (memoize blueprints/effect-sum)}
        idle-allocations (->> citizens
                              (map (fn [citizen]
                                     [(:citizen/id citizen) nil]))
                              (into {}))
        idle-sqrt-joy-by-citizen-id (->> citizens
                                         (map (fn [citizen]
                                                [(:citizen/id citizen)
                                                 (Math/sqrt (citizen-offer-joy citizen nil context))]))
                                         (into {}))
        ;; coefficients are net of idling, so leaving a citizen unassigned == idle,
        ;; and pairs with a coefficient <= 0 can never improve the objective;
        ;; jitter breaks ties randomly (the solver itself is deterministic)
        candidate-offers (candidate-offers-by-lot citizens offers)
        pairs (vec
                (for [citizen citizens
                      offer (candidate-offers (:citizen/lot citizen))
                      :when (and (<= (:allocate/citizen-money-cost offer)
                                     (citizen/money citizen))
                                 (<= (:allocate/wage offer)
                                     (get actor-budgets (:offer/owner-id offer) 0)))
                      :let [coefficient (+ (Math/round
                                             (* 1000.0
                                                (- (Math/sqrt (citizen-offer-joy citizen offer context))
                                                   (idle-sqrt-joy-by-citizen-id (:citizen/id citizen)))))
                                           (- (rand-int 3) 1))]
                      :when (pos? coefficient)]
                  {:pair/id [(:citizen/id citizen) (:offer/id offer)]
                   :pair/offer offer
                   :pair/coefficient coefficient}))]
    (if (empty? pairs)
      idle-allocations
      (let [greedy (t/trace! {:id :allocate/greedy}
                     (greedy-allocations {:pairs pairs
                                          :actor-budgets actor-budgets}))
            citizen-constraints
            (->> pairs
                 (group-by (fn [pair]
                             (first (:pair/id pair))))
                 (map (fn [[_citizen-id citizen-pairs]]
                        [:at-most-one (->> citizen-pairs
                                           (map :pair/id))])))
            capacity-constraints
            (->> pairs
                 (group-by (fn [pair]
                             (second (:pair/id pair))))
                 (keep (fn [[_offer-id offer-pairs]]
                         (when-let [capacity (:allocate/capacity (:pair/offer (first offer-pairs)))]
                           [:<= (->> offer-pairs
                                     (map (fn [pair]
                                            [(:pair/id pair) 1]))
                                     (into {}))
                            capacity]))))
            budget-constraints
            (->> pairs
                 (filter (fn [pair]
                           (paid-offer? (:pair/offer pair))))
                 (group-by (fn [pair]
                             (:offer/owner-id (:pair/offer pair))))
                 (map (fn [[owner-id owner-pairs]]
                        [:<= (->> owner-pairs
                                  (map (fn [pair]
                                         [(:pair/id pair)
                                          (Math/round (double (:allocate/wage (:pair/offer pair))))]))
                                  (into {}))
                         (long (Math/floor (double (get actor-budgets owner-id 0))))])))
            solution (t/trace! {:id :allocate/ortools}
                       (ortools/solve
                         {:ortools/bool-vars (->> pairs
                                                  (map :pair/id)
                                                  set)
                          :ortools/constraints (concat citizen-constraints
                                                       capacity-constraints
                                                       budget-constraints)
                          :ortools/maximize (->> pairs
                                                 (map (fn [pair]
                                                        [(:pair/id pair) (:pair/coefficient pair)]))
                                                 (into {}))
                          :ortools/hints (->> pairs
                                              (map (fn [{[citizen-id offer-id] :pair/id :as pair}]
                                                     [(:pair/id pair)
                                                      (= offer-id (get greedy citizen-id))]))
                                              (into {}))
                          :ortools/max-time-seconds constants/allocation-max-solve-seconds
                          :ortools/relative-gap-limit constants/allocation-relative-gap-limit}))]
        (merge idle-allocations
               (if solution
                 (into {} (:solve/true-vars solution))
                 greedy))))))

#_(rcf/enable!)

(rcf/tests
  "nearest-group-offers: large groups keep the nearest, enough for the lot's citizens"
  (let [group-offers (->> (range 20)
                          (map (fn [x]
                                 {:offer/id x
                                  :offer/lot {:lot/x x :lot/y 0}
                                  :allocate/capacity 2})))]
    (->> (nearest-group-offers {:group-offers group-offers
                                :lot {:lot/x 0 :lot/y 0}
                                :citizens-on-lot 3})
         (map :offer/id))
    := [0 1 2 3 4 5]
    (count (nearest-group-offers {:group-offers (take 3 group-offers)
                                  :lot {:lot/x 0 :lot/y 0}
                                  :citizens-on-lot 3}))
    := 3)

  "job-seeker?"
  (let [prices {:food-price 5.0
                :shelter-price 5.0}]
    ;; daily living cost = 4 ticks * 5 + 5 = 25; job-seeker-days = 30 days = 750
    (job-seeker? {:citizen/stocks {:resource/money {:stock/amount 740.0}}} prices) := true
    (job-seeker? {:citizen/stocks {:resource/money {:stock/amount 760.0}}} prices) := false)

  "job-openings"
  (let [job (fn [id owner wage capacity]
              {:offer/id id
               :offer/owner-id owner
               :allocate/wage wage
               :allocate/capacity capacity})]

    "capacity-limited"
    (job-openings [(job :a :actor-1 10 3)] {:actor-1 1000}) := 3

    "budget-limited"
    (job-openings [(job :a :actor-1 10 3)] {:actor-1 25}) := 2

    "unlimited capacity counts as budget-limited"
    (job-openings [(job :a :actor-1 10 nil)] {:actor-1 45}) := 4

    "leisure (wage 0) and broke owners contribute nothing"
    (job-openings [(job :stroll :actor-1 0 10)
                   (job :b :actor-2 10 5)]
                  {:actor-1 1000
                   :actor-2 0})
    := 0

    "summed across owners"
    (job-openings [(job :a :actor-1 10 3)
                   (job :b :actor-2 20 2)]
                  {:actor-1 1000
                   :actor-2 20})
    := 4)

  "greedy-allocations respects capacity and budget"
  (let [pair (fn [citizen-id offer coefficient]
               {:pair/id [citizen-id (:offer/id offer)]
                :pair/offer offer
                :pair/coefficient coefficient})
        job {:offer/id :job
             :offer/owner-id :actor-1
             :allocate/wage 10
             :allocate/capacity 1}
        farm {:offer/id :farm
              :offer/owner-id :actor-1
              :allocate/wage 10}]
    (greedy-allocations {:pairs [(pair :a job 5)
                                 (pair :b job 9)
                                 (pair :a farm 3)
                                 (pair :c farm 1)]
                         :actor-budgets {:actor-1 20}})
    := {:b :job
        :a :farm})

  "citizen-offer-joy: stress cost is convex"
  (let [citizen (fn [physical-stress preference]
                  {:citizen/stocks {:resource/money {:stock/amount 100.0}}
                   :citizen/preference.security 0.5
                   :citizen/preference.self-improvement 0.0
                   :citizen/preference.physical-stress preference
                   :citizen/preference.mental-stress 0.5
                   :citizen/physical-stress physical-stress
                   :citizen/mental-stress 0.5})
        ;; :offer/park.leisure has no skill weights
        offer {:offer/type :offer/park.leisure}
        context-with-physical-effect (fn [physical-effect]
                                       {:food-price 5.0
                                        :shelter-price 5.0
                                        :effect-sum (fn [_offer direction resource]
                                                      (if (and (= :effect.direction/to-citizen direction)
                                                               (= :citizen/physical-stress resource))
                                                        physical-effect
                                                        0.0))})
        joy-change (fn [physical-stress preference from-effect to-effect]
                     (- (citizen-offer-joy (citizen physical-stress preference) offer (context-with-physical-effect to-effect))
                        (citizen-offer-joy (citizen physical-stress preference) offer (context-with-physical-effect from-effect))))]

    "relief has more value at high stress"
    (> (joy-change 0.9 0.5 0.0 -0.1)
       (joy-change 0.2 0.5 0.0 -0.1))
    := true

    "added stress still costs at max stress"
    (neg? (joy-change 1.0 0.5 0.0 0.06))
    := true

    "full tolerance ignores stress"
    (joy-change 0.9 1.0 0.0 -0.1)
    := 0.0)

  "allocate-shift"
  (let [base-citizen {:citizen/stocks {:resource/money {:stock/amount 100.0}}
                      :citizen/preference.security 0.5
                      :citizen/preference.self-improvement 0.5
                      :citizen/preference.physical-stress 0.5
                      :citizen/preference.mental-stress 0.5
                      :citizen/preference.spiritual-activity 0.5
                      :citizen/preference.social-activity 0.5
                      :citizen/preference.physical-activity 0.5
                      :citizen/preference.intellectual-activity 0.5
                      :citizen/talent.intellect 0.5
                      :citizen/talent.fitness 0.5
                      :citizen/talent.social 0.5
                      :citizen/skill.intellect 0.5
                      :citizen/skill.fitness 0.5
                      :citizen/skill.social 0.5
                      :citizen/physical-stress 0.5
                      :citizen/mental-stress 0.5}
        ;; :offer/food-market.job has social-heavy skill weights
        job-offer {:offer/id :job
                   :offer/type :offer/food-market.job
                   :offer/amount 10
                   :offer/owner-id :actor-1
                   :allocate/citizen-money-cost 0
                   :allocate/wage 10
                   :allocate/capacity 1}
        prices {:allocate.in/food-price 5.0
                :allocate.in/shelter-price 5.0}]

    "higher-preference citizen wins a capacity-1 job"
    (allocate-shift
      (merge prices
             {:allocate.in/citizens [(merge base-citizen
                                            {:citizen/id :social
                                             :citizen/preference.social-activity 0.9})
                                     (merge base-citizen
                                            {:citizen/id :loner
                                             :citizen/preference.social-activity 0.0})]
              :allocate.in/offers [job-offer]
              :allocate.in/actor-budgets {:actor-1 1000}}))
    := {:social :job
        :loner nil}

    "actor budget limits hires"
    (->> (allocate-shift
           (merge prices
                  {:allocate.in/citizens [(assoc base-citizen :citizen/id :a)
                                          (assoc base-citizen :citizen/id :b)]
                   :allocate.in/offers [{:offer/id :farm-job
                                         :offer/type :offer/farm.job
                                         :offer/amount 10
                                         :offer/owner-id :actor-1
                                         :allocate/citizen-money-cost 0
                                         :allocate/wage 10}]
                   :allocate.in/actor-budgets {:actor-1 10}}))
         vals
         (remove nil?)
         count)
    := 1

    "unaffordable offers are never assigned"
    (allocate-shift
      (merge prices
             {:allocate.in/citizens [(assoc base-citizen :citizen/id :a)]
              :allocate.in/offers [{:offer/id :stroll
                                    :offer/type :offer/park.leisure
                                    :offer/owner-id :actor-1
                                    :allocate/citizen-money-cost 500
                                    :allocate/wage 0}]
              :allocate.in/actor-budgets {:actor-1 1000}}))
    := {:a nil}

    "broke citizen still takes a paying job"
    (allocate-shift
      (merge prices
             {:allocate.in/citizens [(merge base-citizen
                                            {:citizen/id :broke
                                             :citizen/stocks {:resource/money {:stock/amount 0.0}}})]
              :allocate.in/offers [{:offer/id :farm-job
                                    :offer/type :offer/farm.job
                                    :offer/amount 100
                                    :offer/owner-id :actor-1
                                    :allocate/citizen-money-cost 0
                                    :allocate/wage 100}]
              :allocate.in/actor-budgets {:actor-1 1000}}))
    := {:broke :farm-job}

    "broke bookworm takes a low-wage job over free reading"
    (allocate-shift
      {:allocate.in/food-price 2.0
       :allocate.in/shelter-price 5.0
       :allocate.in/citizens [(merge base-citizen
                                     {:citizen/id :bookworm
                                      :citizen/stocks {:resource/money {:stock/amount 0.0}}
                                      :citizen/preference.intellectual-activity 0.7
                                      :citizen/preference.self-improvement 0.3
                                      :citizen/skill.intellect 0.8
                                      :citizen/skill.fitness 0.8
                                      :citizen/skill.social 0.8
                                      :citizen/physical-stress 0.05
                                      :citizen/mental-stress 0.05})]
       :allocate.in/offers [{:offer/id :reading
                             :offer/type :offer/library.reading
                             :offer/owner-id :actor-1
                             :allocate/citizen-money-cost 0
                             :allocate/wage 0
                             :allocate/capacity 20}
                            {:offer/id :market-job
                             :offer/type :offer/food-market.job
                             :offer/amount 8
                             :offer/owner-id :actor-1
                             :allocate/citizen-money-cost 0
                             :allocate/wage 8
                             :allocate/capacity 1}]
       :allocate.in/actor-budgets {:actor-1 1000}})
    := {:bookworm :market-job}

    "funded bookworm keeps reading"
    (allocate-shift
      {:allocate.in/food-price 2.0
       :allocate.in/shelter-price 5.0
       :allocate.in/citizens [(merge base-citizen
                                     {:citizen/id :bookworm
                                      :citizen/stocks {:resource/money {:stock/amount 500.0}}
                                      :citizen/preference.intellectual-activity 0.7
                                      :citizen/preference.self-improvement 0.3
                                      :citizen/skill.intellect 0.8
                                      :citizen/skill.fitness 0.8
                                      :citizen/skill.social 0.8
                                      :citizen/physical-stress 0.05
                                      :citizen/mental-stress 0.05})]
       :allocate.in/offers [{:offer/id :reading
                             :offer/type :offer/library.reading
                             :offer/owner-id :actor-1
                             :allocate/citizen-money-cost 0
                             :allocate/wage 0
                             :allocate/capacity 20}
                            {:offer/id :market-job
                             :offer/type :offer/food-market.job
                             :offer/amount 8
                             :offer/owner-id :actor-1
                             :allocate/citizen-money-cost 0
                             :allocate/wage 8
                             :allocate/capacity 1}]
       :allocate.in/actor-budgets {:actor-1 1000}})
    := {:bookworm :reading}

    "nearer of two equal jobs wins"
    (allocate-shift
      (merge prices
             {:allocate.in/citizens [(assoc base-citizen
                                       :citizen/id :a
                                       :citizen/lot {:lot/x 0
                                                     :lot/y 0})]
              :allocate.in/offers [(assoc job-offer
                                     :offer/id :far
                                     :offer/lot {:lot/x 10
                                                 :lot/y 10})
                                   (assoc job-offer
                                     :offer/id :near
                                     :offer/lot {:lot/x 1
                                                 :lot/y 0})]
              :allocate.in/actor-budgets {:actor-1 1000}}))
    := {:a :near}

    "a far job that pays much more still wins"
    (allocate-shift
      (merge prices
             {:allocate.in/citizens [(assoc base-citizen
                                       :citizen/id :a
                                       :citizen/lot {:lot/x 0
                                                     :lot/y 0})]
              :allocate.in/offers [(assoc job-offer
                                     :offer/id :far
                                     :offer/amount 50
                                     :allocate/wage 50
                                     :offer/lot {:lot/x 8
                                                 :lot/y 0})
                                   (assoc job-offer
                                     :offer/id :near
                                     :offer/lot {:lot/x 1
                                                 :lot/y 0})]
              :allocate.in/actor-budgets {:actor-1 1000}}))
    := {:a :far}

    "travel counts when stress is already at its limit"
    (allocate-shift
      (merge prices
             {:allocate.in/citizens [(assoc base-citizen
                                       :citizen/id :a
                                       :citizen/physical-stress 1.0
                                       :citizen/lot {:lot/x 0
                                                     :lot/y 0})]
              :allocate.in/offers [(assoc job-offer
                                     :offer/id :far
                                     :offer/lot {:lot/x 10
                                                 :lot/y 10})
                                   (assoc job-offer
                                     :offer/id :near
                                     :offer/lot {:lot/x 0
                                                 :lot/y 0})]
              :allocate.in/actor-budgets {:actor-1 1000}}))
    := {:a :near}))
