(ns georgetown.sim.rules.game.population
  (:require
    [event.render :as-alias render]
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.events :as events]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.schema :as schema]))

;; the unused args make the query call these once per row

(defn gives-birth? [_parent]
  (< (rand) constants/birth-chance-per-citizen-per-tick))

(defn baby [_parent]
  (citizen/random ::schema/generator-baby))

(defn arrival-txs
  [island citizen flow-key]
  (->> (:citizen/stocks citizen)
       (remove (fn [stock]
                 (zero? (:stock/amount stock))))
       (map (fn [stock]
              (stocks/record island (stocks/flow (:stock/resource stock) flow-key :sector/citizens (:stock/amount stock)))))))

(tr/defrule births
  "Citizens may give birth"
  :what
  [?island :island/citizens ?parent]
  [(gives-birth? ?parent)]
  [(baby ?parent) ?baby]
  :then
  {:db/id ?island
   :island/citizens [?baby]}
  (arrival-txs ?island ?baby :flow/birth)
  (events/event
    {:event/type :event.type/citizen-born
     :event/render [[::render/citizen {:citizen-id (:citizen/id ?baby)
                                       :citizen-name (:citizen/name ?baby)}]
                    " was born"]}))

(defn immigrates? [_island]
  (< (rand) constants/citizen-immigration-chance))

(defn immigrant [_island]
  (citizen/random ::schema/generator-immigrant))

(tr/defrule immigration
  "Occasionally, a citizen immigrates to the island"
  :what
  [?island :island/id _]
  [(immigrates? ?island)]
  [(immigrant ?island) ?immigrant]
  :then
  {:db/id ?island
   :island/citizens [?immigrant]}
  (arrival-txs ?island ?immigrant :flow/immigration)
  (events/event
    {:event/type :event.type/citizen-immigrated
     :event/render [[::render/citizen {:citizen-id (:citizen/id ?immigrant)
                                       :citizen-name (:citizen/name ?immigrant)}]
                    " immigrated"]}))
