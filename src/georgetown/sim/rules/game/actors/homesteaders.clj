(ns georgetown.sim.rules.game.actors.homesteaders
  (:require
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.game.allocation :as allocation]
    [georgetown.sim.rules.util.view :as view]))

(defn vacant-homestead-shelter
  [{:world/keys [offers utilizations]}]
  (->> offers
       (filter (fn [offer]
                 (= :offer/homestead.shelter (:offer/type offer))))
       (map (fn [offer]
              (* (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                 (- 1 (get utilizations (:offer/id offer) 0.0)))))
       (reduce + 0.0)))

(defn homestead-lot-ids
  [db]
  (let [{:world/keys [citizens free-lots] :as world}
        (view/world db #{:world/citizens :world/offers :world/utilizations :world/free-lots :world/actors})
        capacity (:offerable/capacity (blueprints/offerables :offer/homestead.shelter))
        homestead-count (if (seq (view/actor-ids-of-type world :actor.type/homesteader))
                          (-> (- (count (allocation/unhoused-tagged-citizen-ids citizens))
                                 (vacant-homestead-shelter world))
                              (/ capacity)
                              Math/ceil
                              long
                              (max 0))
                          0)]
    (->> free-lots
         (filter (fn [[_lot-id lot]]
                   (blueprints/placeable? :improvement.type/homestead lot)))
         keys
         shuffle
         (take homestead-count))))

(tr/defrule homesteading
  "At night, the homesteader builds free homesteads for unhoused citizens"
  :what
  [?island :island/epoch ?epoch]
  [(constants/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [(homestead-lot-ids $) [?lot-id ...]]
  [?lot :lot/id ?lot-id]
  [?lot :lot/x ?x]
  [?lot :lot/y ?y]
  [?homesteader :actor/type :actor.type/homesteader]
  [?homesteader :actor/id ?homesteader-id]
  [?state :actor/type :actor.type/state]
  [?state :actor/id ?state-id]
  :then
  (actions/claim-and-build-txs {:actor-id ?homesteader-id
                                :state-actor-id ?state-id
                                :lot-id ?lot-id
                                :lot {:lot/x ?x
                                      :lot/y ?y}
                                :epoch ?epoch
                                :improvement-type :improvement.type/homestead}))
