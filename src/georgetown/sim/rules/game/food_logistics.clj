(ns georgetown.sim.rules.game.food-logistics
  (:require
    [datascript.core :as d]
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.blueprints :as blueprints]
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

(defn actor-food-holdings
  "{:actor :improvement :role :amount :space} per improvement with a food stock role"
  [island-db]
  (->> (d/q '[:find ?actor ?improvement ?improvement-type
              :where
              [?actor :actor/deeds ?deed]
              [?lot :lot/deed ?deed]
              [?lot :lot/improvement ?improvement]
              [?improvement :improvement/type ?improvement-type]]
            island-db)
       (keep (fn [[actor improvement improvement-type]]
               (when-let [role (blueprints/stock-role improvement-type :resource/food)]
                 (let [amount (or (:stock/amount (stocks/holder-stock island-db improvement :improvement/stocks :resource/food))
                                  0.0)]
                   {:actor actor
                    :improvement improvement
                    :role role
                    :amount amount
                    :space (- (blueprints/stock-capacity improvement-type :resource/food) amount)}))))))

(defn food-moves
  "[improvement delta] that move each actor's food from its from-role improvements to its to-role improvements"
  [island-db from-role to-role]
  (->> (actor-food-holdings island-db)
       (group-by :actor)
       vals
       (mapcat (fn [holdings]
                 (distribute (->> holdings
                                  (filter (fn [holding]
                                            (= from-role (:role holding))))
                                  (map (fn [holding]
                                         [(:improvement holding) (:amount holding)]))
                                  (into {}))
                             (->> holdings
                                  (filter (fn [holding]
                                            (= to-role (:role holding))))
                                  (map (fn [holding]
                                         [(:improvement holding) (:space holding)]))
                                  (into {})))))))

;; silos first, so the oldest food reaches markets first
(tr/defrule silos->markets
  "Actors move food from their silos to their markets, up to market capacity"
  :what
  [?island :island/id _]
  [(food-moves $ :stock.role/storage :stock.role/input) [[?improvement ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks :resource/food ?delta :flow/logistics))

;; so that actors without silos still supply their markets
(tr/defrule farms->markets
  "Actors move food from their farms to market space that their silos did not fill"
  :what
  [?island :island/id _]
  [(food-moves $ :stock.role/output :stock.role/input) [[?improvement ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks :resource/food ?delta :flow/logistics))

(tr/defrule farms->silos
  "Actors move the rest of their farm food to their silos, up to silo capacity"
  :what
  [?island :island/id _]
  [(food-moves $ :stock.role/output :stock.role/storage) [[?improvement ?delta] ...]]
  :then
  (stocks/add ?improvement :improvement/stocks :resource/food ?delta :flow/logistics))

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
