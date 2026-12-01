(ns georgetown.sim.rules.game.shift-effects
  (:require
    [datascript.core :as d]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.production :as production]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.island :as island]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.time :as time]
    [georgetown.sim.util.math :as math]))

;; each citizen's :citizen/offer is the time offer that shift-allocation assigned for this shift

(defn active-offer? [island-db offer-eid]
  (blueprints/offer-active? (d/entity island-db offer-eid)))

(defn stock-change
  "[holder-kind resource signed-amount], or nil for effects that change no stock (time, shelter, citizen attributes)"
  [offer productivity-factor [direction target _amount :as effect]]
  (let [amount (blueprints/resolve-effect-amount offer effect)
        produced-amount (if (= :resource/money target)
                          amount
                          (* amount productivity-factor))]
    (case direction
      :effect.direction/from-citizen
      (when (= :resource/money target)
        [:citizen target (- amount)])

      :effect.direction/to-citizen
      (cond
        (= :resource/money target)
        [:citizen target amount]

        (= :resource/food target)
        [:citizen target produced-amount])

      :effect.direction/from-actor
      [:actor target (- amount)]

      :effect.direction/to-actor
      [:actor target produced-amount]

      ;; a harvest takes from a wild stock what it yields
      :effect.direction/from-self
      [:improvement target (- produced-amount)]

      :effect.direction/to-self
      [:improvement target produced-amount])))

(defn improvement-stock-amount
  [improvement resource]
  (or (->> (:improvement/stocks improvement)
           (some (fn [stock]
                   (when (= resource (:stock/resource stock))
                     (:stock/amount stock)))))
      0.0))

(defn wild-stock-amount
  [improvement]
  (when-let [resource (first (blueprints/regrowing-stock-resources (:improvement/type improvement)))]
    (improvement-stock-amount improvement resource)))

(defn improvement-worker-count
  [improvement]
  (->> (:improvement/offers improvement)
       (mapcat :citizen/_offer)
       count))

(defn wild-harvest-limit
  "highest productivity factor at which all of the improvement's workers together take no more than its wild stock;
   nil when the offer takes no wild stock"
  [improvement offer]
  (let [base-take (->> (blueprints/regrowing-stock-resources (:improvement/type improvement))
                       (map (fn [resource]
                              (blueprints/effect-sum offer :effect.direction/from-self resource)))
                       (reduce + 0))
        worker-count (improvement-worker-count improvement)]
    (when (and (pos? base-take)
               (pos? worker-count))
      (/ (wild-stock-amount improvement)
         (* worker-count base-take)))))

(defn stock-changes
  "[holder stocks-attr resource amount offer-type] per changed stock"
  [island-db sites citizen-eid actor-eid lot-eid improvement-eid offer-eid]
  (let [offer (d/entity island-db offer-eid)
        offerable (blueprints/offerables (:offer/type offer))
        improvement (d/entity island-db improvement-eid)
        site (sites (:lot/id (d/entity island-db lot-eid)))
        output-factor (production/output-factor
                        (cond->
                          {:production/offerable offerable
                           :production/skill (production/skill-productivity
                                               (d/entity island-db citizen-eid)
                                               (:offerable/skill-productivity-weights offerable))
                           :production/stock (production/wild-stock-harvest-factor
                                               {:improvement-type (:improvement/type improvement)
                                                :stock-amount (or (wild-stock-amount improvement) 0.0)
                                                :site site})}
                          (:offerable/environment offerable)
                          (assoc :production/site site
                                 :production/day (time/epoch->day-of-year (island/epoch island-db)))))
        productivity-factor (if-let [limit (wild-harvest-limit improvement offer)]
                              (min output-factor limit)
                              output-factor)
        holders {:citizen [citizen-eid :citizen/stocks]
                 :actor [actor-eid :actor/stocks]
                 :improvement [improvement-eid :improvement/stocks]}]
    (->> (:offerable/effects offerable)
         (keep (fn [effect]
                 (stock-change offer productivity-factor effect)))
         ;; summed, as query results are sets
         (reduce (fn [memo [holder-kind resource amount]]
                   (update memo (conj (holders holder-kind) resource) (fnil + 0) amount))
                 {})
         (map (fn [[[holder stocks-attr resource] amount]]
                [holder stocks-attr resource amount (:offer/type offer)])))))

(tr/defrule stock-effects
  "Assigned offers move money and goods between the citizen, the offer's owner and its improvement"
  :what
  [(island/sites $) ?sites]
  [?citizen :citizen/offer ?offer]
  [(active-offer? $ ?offer)]
  [?improvement :improvement/offers ?offer]
  [?lot :lot/improvement ?improvement]
  [?lot :lot/deed ?deed]
  [?actor :actor/deeds ?deed]
  [(stock-changes $ ?sites ?citizen ?actor ?lot ?improvement ?offer) [[?holder ?stocks-attr ?resource ?amount ?offer-type] ...]]
  :then
  (stocks/add ?holder ?stocks-attr ?resource ?amount ?offer-type))

(defn improvement-stock-decay
  "sites keep only their work decaying; materials on site wait for use"
  [improvement-entity resource]
  (if (construction/site-status? (construction/improvement-status improvement-entity))
    (when (= :resource/work resource)
      construction/site-work-decay)
    (blueprints/stock-decay (:improvement/type improvement-entity) resource)))

(defn decaying-stocks
  "[improvement resource delta] per improvement stock that decays"
  [island-db]
  (->> (d/q '[:find ?improvement ?resource ?amount
              :where
              [?improvement :improvement/type _]
              [?improvement :improvement/stocks ?stock]
              [?stock :stock/resource ?resource]
              [?stock :stock/amount ?amount]]
            island-db)
       (keep (fn [[improvement resource amount]]
               (when-let [decay (improvement-stock-decay (d/entity island-db improvement) resource)]
                 (when (pos? amount)
                   [improvement resource (- (* amount decay))]))))))

(tr/defrule stock-decay
  "Improvement stocks lose a blueprint-set fraction each tick"
  :what
  [?island :island/id _]
  [(decaying-stocks $) [[?improvement ?resource ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks ?resource ?delta :flow/decay))

(defn seasonal-stock-changes
  "[improvement resource delta] per wild stock not at its seasonal capacity"
  [island-db]
  (let [sites (island/sites island-db)
        day (time/epoch->day-of-year (island/epoch island-db))]
    (->> (d/q '[:find ?improvement ?improvement-type ?lot-id
                :in $ [?improvement-type ...]
                :where
                [?improvement :improvement/type ?improvement-type]
                [?lot :lot/improvement ?improvement]
                [?lot :lot/id ?lot-id]]
              island-db
              blueprints/regrowing-improvement-types)
         (mapcat (fn [[improvement improvement-type lot-id]]
                   (let [improvement-entity (d/entity island-db improvement)]
                     (->> (blueprints/regrowing-stock-resources improvement-type)
                          (map (fn [resource]
                                 [improvement
                                  resource
                                  (environment/wild-stock-change
                                    {:environment (blueprints/improvement-environment improvement-type)
                                     :site (sites lot-id)
                                     :day day
                                     :rate (blueprints/stock-regrowth improvement-type resource)
                                     :amount (improvement-stock-amount improvement-entity resource)})]))))))
         (remove (fn [[_improvement _resource delta]]
                   (zero? delta))))))

(defn seasonal-stock-flow [delta]
  (if (pos? delta)
    :flow/regrowth
    :flow/decay))

(tr/defrule wild-stock-seasons
  "Wild stocks move toward their seasonal capacity: they regrow in season and die back off-season"
  :what
  [?island :island/id _]
  [(seasonal-stock-changes $) [[?improvement ?resource ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks ?resource ?delta (seasonal-stock-flow ?delta)))

(tr/defrule citizen-food-decay
  "Citizen food spoils slowly"
  :what
  [?citizen :citizen/stocks ?stock]
  [?stock :stock/resource :resource/food]
  [?stock :stock/amount ?amount]
  [(pos? ?amount)]
  :then
  (stocks/add ?citizen :citizen/stocks :resource/food (- (* ?amount constants/citizen-food-decay)) :flow/decay))

(defn food-production
  "net food that assigned offers add to all stocks; transfers between holders cancel out"
  [island-db]
  (let [sites (island/sites island-db)]
    (->> (d/q '[:find ?citizen ?actor ?lot ?improvement ?offer
                :where
                [?citizen :citizen/offer ?offer]
                [?improvement :improvement/offers ?offer]
                [?lot :lot/improvement ?improvement]
                [?lot :lot/deed ?deed]
                [?actor :actor/deeds ?deed]]
              island-db)
         (filter (fn [[_citizen _actor _lot _improvement offer]]
                   (active-offer? island-db offer)))
         (mapcat (fn [[citizen actor lot improvement offer]]
                   (stock-changes island-db sites citizen actor lot improvement offer)))
         (keep (fn [[_holder _stocks-attr resource amount]]
                 (when (= :resource/food resource)
                   amount)))
         (reduce + 0.0))))

;; between stock-effects and attribute-effects, so productivity uses the same skills as stock-effects
(tr/defrule food-production-results
  "Food produced this shift completes the food market stats"
  :what
  [?market :market/resource :resource/food]
  [(food-production $) ?production]
  :then
  [:tr/update ?market :market/stats assoc :production ?production])

(defn offer-lot
  [offer]
  (-> offer
      :improvement/_offers
      :lot/_improvement))

(defn grown-skill-level
  [{:keys [level talent weight]}]
  (math/clamp01 (+ level
                   (* constants/learn-rate
                      talent
                      weight
                      (- 1 level)))))

(defn attribute-changes
  "[attribute value] per changed citizen attribute: skills grow with practice, travel adds physical stress, then the offer's stress and skill effects apply"
  [island-db citizen-eid offer-eid]
  (let [citizen (d/entity island-db citizen-eid)
        offer (d/entity island-db offer-eid)
        travel-stress (citizen/travel-stress (:citizen/lot citizen) (offer-lot offer))
        offerable (blueprints/offerables (:offer/type offer))
        grown-skills (->> (:offerable/skill-productivity-weights offerable)
                          (map (fn [[skill weight]]
                                 [skill (grown-skill-level {:level (get citizen skill)
                                                            :talent (get citizen (blueprints/skill->talent skill))
                                                            :weight weight})]))
                          (into {}))
        ;; not clamped here, so it combines with the offer's own physical stress like in allocate/citizen-offer-joy
        travelled (assoc grown-skills
                    :citizen/physical-stress (+ (:citizen/physical-stress citizen) travel-stress))]
    (->> (:offerable/effects offerable)
         (filter (fn [[direction target _amount]]
                   (and (= :effect.direction/to-citizen direction)
                        (contains? blueprints/citizen-attributes target))))
         (reduce (fn [memo [_direction target _amount :as effect]]
                   (assoc memo target (math/clamp01 (+ (get memo target (get citizen target))
                                                       (blueprints/resolve-effect-amount offer effect)))))
                 travelled)
         (map (fn [[attribute value]]
                [attribute (math/clamp01 value)]))
         vec)))

(defn attribute-tx
  [citizen-eid attribute value]
  [:db/add citizen-eid attribute value])

;; after stock-effects, whose productivity uses the skills from before this shift's growth
(tr/defrule attribute-effects
  "Assigned offers change the citizen's stress, and train their skills"
  :what
  [?citizen :citizen/offer ?offer]
  [(active-offer? $ ?offer)]
  [(attribute-changes $ ?citizen ?offer) [[?attribute ?value] ...]]
  :then
  (attribute-tx ?citizen ?attribute ?value))

(defn shelter-rental-results
  [island-db]
  (let [rents (->> (d/q '[:find ?citizen ?offer
                          :where
                          [?citizen :citizen/offer ?offer]]
                        island-db)
                   (map (fn [[_citizen-eid offer-eid]]
                          (d/entity island-db offer-eid)))
                   (filter (fn [offer]
                             (and (blueprints/offer-active? offer)
                                  (blueprints/shelter-offer? offer))))
                   (map (fn [offer]
                          (blueprints/effect-sum offer :effect.direction/from-citizen :resource/money))))
        rent-paid (reduce + 0.0 rents)]
    {:supply (count rents)
     :cost rent-paid
     :average-price (if (seq rents)
                      (/ rent-paid (count rents))
                      0.0)
     :unserved-count (or (d/q '[:find (count ?citizen) .
                               :where
                               [?citizen :citizen/tags :citizen.tag/unhoused]]
                             island-db)
                         0)}))

(tr/defrule shelter-results
  "At night, who rented and what they paid complete the shelter market stats"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?market :market/resource :resource/shelter]
  [?market :market/stats ?stats]
  [(shelter-rental-results $) ?results]
  :then
  [:db/add ?market :market/stats (merge ?stats ?results)])
