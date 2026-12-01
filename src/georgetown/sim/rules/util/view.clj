(ns georgetown.sim.rules.util.view
  (:require
    [datascript.core :as d]
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.production :as production]
    [georgetown.sim.rules.util.island :as island]
    [georgetown.sim.schema :as schema]))

;; read-only world snapshots for rule fns that reuse map-based sim logic;
;; a snapshot holds only the :world/* keys its rule requests, and reading any other key throws

(defn stocks-by-resource [stocks]
  (->> stocks
       (map (fn [stock]
              [(:stock/resource stock) stock]))
       (into {})))

(def citizen-pattern
  [:citizen/id
   :citizen/tags
   {:citizen/stocks [:stock/id :stock/resource :stock/amount]}
   {:citizen/offer [:offer/id :offer/type]}
   {:citizen/lot [:lot/id :lot/x :lot/y]}])

(def citizen-stress-attributes
  [:citizen/physical-stress
   :citizen/mental-stress])

;; preferences, talents and skills
(def citizen-trait-attributes
  (->> (keys (:entity/citizen schema/schema))
       (filter (fn [attribute]
                 (re-find #"^(preference|talent|skill)\." (name attribute))))
       sort
       vec))

(defn citizens [island-db pattern]
  (->> (d/q '[:find [(pull ?citizen pattern) ...]
              :in $ pattern
              :where
              [?citizen :citizen/id _]]
            island-db
            pattern)
       (map (fn [citizen]
              [(:citizen/id citizen)
               (-> citizen
                   (update :citizen/stocks stocks-by-resource)
                   (update :citizen/tags set))]))
       (into {})))

(defn actors [island-db]
  (->> (d/q '[:find [(pull ?actor [:actor/id
                                    :actor/type
                                    :actor/bot?
                                    :actor/bankrupt?
                                    {:actor/loans [:loan/id]}
                                    {:actor/stocks [:stock/id :stock/resource :stock/amount]}]) ...]
              :where
              [?actor :actor/id _]]
            island-db)
       (map (fn [actor]
              [(:actor/id actor)
               {:actor/type (:actor/type actor)
                :actor/bot? (boolean (:actor/bot? actor))
                :actor/bankrupt? (boolean (:actor/bankrupt? actor))
                :actor/loan-count (count (:actor/loans actor))
                :actor/stocks (stocks-by-resource (:actor/stocks actor))}]))
       (into {})))

(defn improvements [island-db]
  (->> (d/q '[:find (pull ?improvement [:improvement/id
                                         :improvement/type
                                         :improvement/status
                                         :improvement/progress
                                         :improvement/demolition-work
                                         {:improvement/offers [:offer/id
                                                               :offer/type
                                                               :offer/amount]}
                                         {:improvement/stocks [:stock/id :stock/resource :stock/amount]}])
              ?actor-id
              ?x
              ?y
              :where
              [?lot :lot/improvement ?improvement]
              [?lot :lot/x ?x]
              [?lot :lot/y ?y]
              [?lot :lot/deed ?deed]
              [?actor :actor/deeds ?deed]
              [?actor :actor/id ?actor-id]]
            island-db)
       (map (fn [[improvement actor-id x y]]
              [(:improvement/id improvement)
               {:improvement/type (:improvement/type improvement)
                :improvement/status (:improvement/status improvement)
                :improvement/progress (:improvement/progress improvement)
                :improvement/demolition-work (:improvement/demolition-work improvement)
                :improvement/owner-id actor-id
                :improvement/lot {:lot/x x
                                  :lot/y y}
                :improvement/offers (:improvement/offers improvement)
                :improvement/stocks (stocks-by-resource (:improvement/stocks improvement))}]))
       (into {})))

(defn active-offers [improvements]
  (->> improvements
       (mapcat (fn [[improvement-id improvement]]
                 (->> (:improvement/offers improvement)
                      (filter blueprints/offer-active?)
                      (map (fn [offer]
                             (assoc offer
                               :offer/improvement-id improvement-id
                               :offer/owner-id (:improvement/owner-id improvement)
                               :offer/lot (:improvement/lot improvement)
                               :offer/category (blueprints/offer-category offer)))))))))

(defn utilizations [island-db]
  (->> (d/q '[:find ?offer-id ?utilization
              :where
              [?offer :offer/utilization ?utilization]
              [?offer :offer/id ?offer-id]]
            island-db)
       (into {})))

(defn free-lots [island-db]
  (->> (d/q '[:find ?lot-id ?x ?y ?elevation
              :where
              [?lot :lot/id ?lot-id]
              [?lot :lot/x ?x]
              [?lot :lot/y ?y]
              [?lot :lot/elevation ?elevation]
              [(missing? $ ?lot :lot/deed)]
              [(missing? $ ?lot :lot/improvement)]]
            island-db)
       (map (fn [[lot-id x y elevation]]
              [lot-id {:lot/x x
                       :lot/y y
                       :lot/elevation elevation}]))
       (into {})))

(defn wild-lots
  "Homesteader lots that hold wilderness or shore; others may buy them"
  [island-db]
  (->> (d/q '[:find ?lot-id ?x ?y ?elevation ?improvement-id ?improvement-type ?deed-id ?rate ?owner-id
              :in $ [?improvement-type ...]
              :where
              [?improvement :improvement/type ?improvement-type]
              [?improvement :improvement/id ?improvement-id]
              [?lot :lot/improvement ?improvement]
              [?lot :lot/id ?lot-id]
              [?lot :lot/x ?x]
              [?lot :lot/y ?y]
              [?lot :lot/elevation ?elevation]
              [?lot :lot/deed ?deed]
              [?deed :deed/id ?deed-id]
              [?deed :deed/rate ?rate]
              [?owner :actor/deeds ?deed]
              [?owner :actor/type :actor.type/homesteader]
              [?owner :actor/id ?owner-id]]
            island-db
            [:improvement.type/wilderness
             :improvement.type/shore])
       (map (fn [[lot-id x y elevation improvement-id improvement-type deed-id rate owner-id]]
              [lot-id {:lot/x x
                       :lot/y y
                       :lot/elevation elevation
                       :wild-lot/improvement-id improvement-id
                       :wild-lot/improvement-type improvement-type
                       :wild-lot/deed-id deed-id
                       :wild-lot/rate rate
                       :wild-lot/owner-id owner-id}]))
       (into {})))

(defn wild-yield-factors
  "improvement id -> expected yield factor (site richness x stock harvest factor, without skill), for wild improvements"
  [island-db]
  (let [sites (island/sites island-db)]
    (->> (d/q '[:find ?improvement ?improvement-id ?improvement-type ?lot-id
                :in $ [?improvement-type ...]
                :where
                [?improvement :improvement/type ?improvement-type]
                [?improvement :improvement/id ?improvement-id]
                [?lot :lot/improvement ?improvement]
                [?lot :lot/id ?lot-id]]
              island-db
              blueprints/regrowing-improvement-types)
         (map (fn [[improvement improvement-id improvement-type lot-id]]
                (let [resource (first (blueprints/regrowing-stock-resources improvement-type))
                      stock-amount (or (->> (:improvement/stocks (d/entity island-db improvement))
                                            (some (fn [stock]
                                                    (when (= resource (:stock/resource stock))
                                                      (:stock/amount stock)))))
                                       0.0)]
                  [improvement-id
                   (production/expected-wild-yield-factor {:improvement-type improvement-type
                                                           :stock-amount stock-amount
                                                           :site (sites lot-id)})])))
         (into {}))))

(defn world-value
  [island-db world-key improvements]
  (case world-key
    :world/epoch (island/epoch island-db)
    :world/shift (island/shift island-db)
    :world/citizens (citizens island-db citizen-pattern)
    :world/citizens-with-traits (citizens island-db (concat citizen-pattern
                                                     citizen-stress-attributes
                                                     citizen-trait-attributes))
    :world/actors (actors island-db)
    :world/improvements @improvements
    :world/offers (active-offers @improvements)
    :world/utilizations (utilizations island-db)
    :world/free-lots (free-lots island-db)
    :world/wild-lots (wild-lots island-db)
    :world/wild-yield-factors (wild-yield-factors island-db)
    :world/food-market-stats (island/market-stats island-db :resource/food)
    :world/shelter-market-stats (island/market-stats island-db :resource/shelter)))

(defn strict-lookup
  [snapshot]
  (reify clojure.lang.ILookup
    (valAt [this world-key]
      (.valAt this world-key nil))
    (valAt [_ world-key _not-found]
      (if (contains? snapshot world-key)
        (get snapshot world-key)
        (throw (ex-info "World key was not requested"
                        {:world-key world-key
                         :requested-keys (set (keys snapshot))}))))))

(defn world
  [island-db world-keys]
  (let [improvements (delay (improvements island-db))]
    (->> world-keys
         (map (fn [world-key]
                [world-key (world-value island-db world-key improvements)]))
         (into {})
         strict-lookup)))

;; ---- snapshot readers ----

(defn actor-money [actor]
  (get-in actor [:actor/stocks :resource/money :stock/amount] 0.0))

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
       ;; wild stocks do not limit uses; the harvest shrinks with the stock instead
       (remove (fn [resource]
                 (blueprints/stock-regrowth (:blueprint/id (blueprints/offerable-id->blueprint (:offer/type offer)))
                                            resource)))
       (map (fn [resource]
              (Math/floor
                (/ (improvement-stock-amount world (:offer/improvement-id offer) resource)
                   (blueprints/effect-sum offer :effect.direction/from-self resource)))))
       (reduce min ##Inf)))

(defn offer-site-work-limited-uses
  "Construction and demolition jobs hire only for the work the site can use (##Inf for other offers)"
  [world offer]
  (let [status (blueprints/offerable-status (blueprints/offerables (:offer/type offer)))]
    (if (construction/site-status? status)
      (let [improvement (get-in world [:world/improvements (:offer/improvement-id offer)])
            on-hand (->> (:improvement/stocks improvement)
                         (map (fn [[resource stock]]
                                [resource (:stock/amount stock)]))
                         (into {}))
            needed (- (construction/work-limit {:improvement-type (:improvement/type improvement)
                                                :status status
                                                :progress (:improvement/progress improvement)
                                                :target (construction/improvement-work-target improvement)
                                                :on-hand on-hand})
                      (get on-hand :resource/work 0.0))]
        (max 0.0 (Math/ceil needed)))
      ##Inf)))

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

#_(rcf/enable!)

(rcf/tests
  "a snapshot throws on keys its rule did not request"
  (let [snapshot (world (d/db-with (d/empty-db) [{:island/epoch 4}]) #{:world/epoch})]
    (:world/epoch snapshot) := 4
    (try
      (:world/citizens snapshot)
      (catch Exception error
        (ex-data error)))
    := {:world-key :world/citizens
        :requested-keys #{:world/epoch}}))
