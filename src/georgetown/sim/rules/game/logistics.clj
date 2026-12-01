(ns georgetown.sim.rules.game.logistics
  (:require
    [datascript.core :as d]
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.stocks :as stocks]))

(defn sink-shares
  "holder -> share of the moved amount; holders without capacity split before any capped ones"
  [sinks]
  (let [unlimited (->> sinks
                       (filter (fn [[_holder space]]
                                 (= ##Inf space)))
                       (map first))]
    (if (seq unlimited)
      (->> unlimited
           (map (fn [holder]
                  [holder (/ 1.0 (count unlimited))]))
           (into {}))
      (let [total-space (->> (vals sinks)
                             (reduce + 0.0))]
        (->> sinks
             (map (fn [[holder space]]
                    [holder (/ space total-space)]))
             (into {}))))))

(defn distribute
  "[holder delta] per holder; moves as much as fits, taken from sources in proportion to their amount
  and given to sinks in proportion to their free space.
  sources: holder -> amount, sinks: holder -> free space (##Inf when uncapped)"
  [sources sinks]
  (let [sources (->> sources
                     (filter (fn [[_holder amount]]
                               (pos? amount)))
                     (into {}))
        sinks (->> sinks
                   (filter (fn [[_holder space]]
                             (pos? space)))
                   (into {}))
        available (->> (vals sources)
                       (reduce + 0.0))
        space (->> (vals sinks)
                   (reduce + 0.0))
        moved (min available space)]
    (if (pos? moved)
      (concat
        (map (fn [[holder amount]]
               [holder (- (* moved (/ amount available)))])
             sources)
        (map (fn [[holder share]]
               [holder (* moved share)])
             (sink-shares sinks)))
      [])))

(def logistics-resources
  #{:resource/food
    :resource/stone
    :resource/ore
    :resource/wood})

(defn holding
  [{:keys [improvement-entity resource]}]
  (let [improvement-type (:improvement/type improvement-entity)
        status (construction/improvement-status improvement-entity)]
    (when-let [role (construction/holding-role improvement-type status resource)]
      (let [amount (or (:stock/amount (stocks/holder-stock-from-entity improvement-entity :improvement/stocks resource))
                       0.0)]
        {:improvement (:db/id improvement-entity)
         :resource resource
         :role role
         :amount amount
         :space (case role
                  :stock.role/construction (construction/material-space
                                             {:improvement-type improvement-type
                                              :progress (or (:improvement/progress improvement-entity) 0.0)
                                              :resource resource
                                              :on-hand amount})
                  :stock.role/salvage 0.0
                  (- (blueprints/stock-capacity improvement-type resource) amount))}))))

(defn actor-holdings
  "actor -> holdings, for each improvement stock with a logistics role"
  [island-db]
  (->> (d/q '[:find ?actor ?improvement
              :where
              [?actor :actor/deeds ?deed]
              [?lot :lot/deed ?deed]
              [?lot :lot/improvement ?improvement]]
            island-db)
       (mapcat (fn [[actor improvement]]
                 (let [improvement-entity (d/entity island-db improvement)]
                   (->> logistics-resources
                        (keep (fn [resource]
                                (some-> (holding {:improvement-entity improvement-entity
                                                  :resource resource})
                                        (assoc :actor actor))))))))))

(defn moves
  "[improvement resource delta] that move each actor's goods from its from-roles holdings to its to-roles holdings"
  [island-db from-roles to-roles]
  (->> (actor-holdings island-db)
       (group-by (juxt :actor :resource))
       (mapcat (fn [[[_actor resource] holdings]]
                 (->> (distribute (->> holdings
                                       (filter (fn [holding]
                                                 (contains? from-roles (:role holding))))
                                       (map (fn [holding]
                                              [(:improvement holding) (:amount holding)]))
                                       (into {}))
                                  (->> holdings
                                       (filter (fn [holding]
                                                 (contains? to-roles (:role holding))))
                                       (map (fn [holding]
                                              [(:improvement holding) (:space holding)]))
                                       (into {})))
                      (map (fn [[improvement delta]]
                             [improvement resource delta])))))))

(def sources #{:stock.role/output :stock.role/salvage})

(def users #{:stock.role/input :stock.role/construction})

;; rule :what clauses take only $ and ?vars, so each pairing has its own fn
(defn storage->users-moves [island-db]
  (moves island-db #{:stock.role/storage} users))

(defn sources->users-moves [island-db]
  (moves island-db sources users))

(defn sources->storage-moves [island-db]
  (moves island-db sources #{:stock.role/storage}))

;; storage first, so the oldest goods are used first
(tr/defrule storage->users
  "Actors move goods from their storage to their markets and construction sites, up to what they need"
  :what
  [?island :island/id _]
  [(storage->users-moves $) [[?improvement ?resource ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks ?resource ?delta :flow/logistics))

;; so that actors without storage still supply their markets and sites
(tr/defrule sources->users
  "Actors move goods from producers and demolition salvage to what storage did not fill"
  :what
  [?island :island/id _]
  [(sources->users-moves $) [[?improvement ?resource ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks ?resource ?delta :flow/logistics))

(tr/defrule sources->storage
  "Actors move the rest of their produced and salvaged goods to their storage, up to its capacity"
  :what
  [?island :island/id _]
  [(sources->storage-moves $) [[?improvement ?resource ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks ?resource ?delta :flow/logistics))

#_(rcf/enable!)

(rcf/tests
  (let [deltas (fn [sources sinks]
                 (->> (distribute sources sinks)
                      (into {})))]

    "moves everything when it fits, in proportion to free space"
    (deltas {:farm-a 30.0
             :farm-b 10.0}
            {:market-a 100.0
             :market-b 300.0})
    := {:farm-a -30.0
        :farm-b -10.0
        :market-a 10.0
        :market-b 30.0}

    "moves only what fits, taking from sources in proportion"
    (deltas {:farm-a 300.0
             :farm-b 100.0}
            {:market-a 40.0})
    := {:farm-a -30.0
        :farm-b -10.0
        :market-a 40.0}

    "nothing moves without sinks"
    (deltas {:farm-a 30.0} {})
    := {}

    "full sinks take nothing"
    (deltas {:farm-a 30.0} {:market-a 0.0})
    := {}

    "uncapped sinks take everything"
    (deltas {:farm-a 30.0} {:silo-a ##Inf
                            :market-a 10.0})
    := {:farm-a -30.0
        :silo-a 30.0}))
