(ns georgetown.sim.rules.game.eating
  (:require
    [georgetown.sim.constants :as constants]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.util.math :as math]))

(tr/defrule clear-hunger
  "Hunger is reassessed each tick"
  :what
  [?citizen :citizen/tags :citizen.tag/hungry]
  :then
  [:db/retract ?citizen :citizen/tags :citizen.tag/hungry])

(tr/defrule add-hunger
  "Citizens with less than one food become hungry"
  :what
  [?citizen :citizen/id _]
  (not-join [?citizen]
    [?citizen :citizen/stocks ?stock]
    [?stock :stock/resource :resource/food]
    [?stock :stock/amount ?amount]
    [(<= 1 ?amount)])
  :then
  [:db/add ?citizen :citizen/tags :citizen.tag/hungry])

(tr/defrule eat-food
  "Citizens with food eat one"
  :what
  [?citizen :citizen/stocks ?stock]
  [?stock :stock/resource :resource/food]
  [?stock :stock/amount ?amount]
  [(<= 1 ?amount)]
  :then
  [:db/add ?stock :stock/amount (- ?amount 1)])

(tr/defrule hungry->stress
  "Hungry citizens become stressed"
  :what
  [?citizen :citizen/tags :citizen.tag/hungry]
  [?citizen :citizen/physical-stress ?physical-stress]
  [?citizen :citizen/mental-stress ?mental-stress]
  :then
  {:db/id ?citizen
   :citizen/physical-stress (math/clamp01 (+ ?physical-stress constants/hungry-stress-increase))
   :citizen/mental-stress (math/clamp01 (+ ?mental-stress constants/hungry-stress-increase))})
