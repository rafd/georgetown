(ns georgetown.sim.rules
  (:require
    [georgetown.sim.rules.actors.government :as rules.actors.government]
    [georgetown.sim.rules.actors.homesteaders :as rules.actors.homesteaders]
    [georgetown.sim.rules.actors.oligarch :as rules.actors.oligarch]
    [georgetown.sim.rules.allocation :as rules.allocation]
    [georgetown.sim.rules.citizens :as rules.citizens]
    [georgetown.sim.rules.food-market :as rules.food-market]
    [georgetown.sim.rules.money :as rules.money]
    [georgetown.sim.rules.shelter-market :as rules.shelter-market]
    [georgetown.sim.rules.stats :as rules.stats]))

;; declaration order breaks ties

(def all-rules
  (vec
   (concat
    rules.food-market/rules
    rules.shelter-market/rules
    rules.citizens/eating-rules
    rules.allocation/rules
    rules.citizens/rules
    rules.actors.homesteaders/rules
    rules.actors.oligarch/rules
    rules.money/charge-rules
    rules.actors.government/rules
    rules.money/settlement-rules
    rules.stats/rules
    rules.citizens/population-rules)))

#_(georgetown.sim.engine/plan all-rules)
