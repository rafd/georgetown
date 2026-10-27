(ns georgetown.sim.rules.actors.homesteaders
  (:require
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.world :as world]))

(defn vacant-homestead-shelter
  [{:world/keys [offers utilizations]}]
  (->> offers
       (filter (fn [offer]
                 (= :offer/homestead.shelter (:offer/type offer))))
       (map (fn [offer]
              (* (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                 (- 1 (get utilizations (:offer/id offer) 0.0)))))
       (reduce + 0.0)))

(defn homesteading
  {:rule/description "At night, the homesteader builds free homesteads for unhoused citizens"
   :rule/inputs #{:world/shift :world/unhoused-citizen-ids :world/free-lots :world/actors
                  :world/offers :world/utilizations :world/epoch}
   :rule/outputs #{:world/free-lots :world/actors :world/txs :world/events}}
  [{:world/keys [shift unhoused-citizen-ids free-lots] :as world}]
  (let [homesteader-id (first (world/actor-ids-of-type world :actor.type/homesteader))
        capacity (:offerable/capacity (blueprints/offerables :offer/homestead.shelter))
        homestead-count (if (and homesteader-id
                                 (= :time-shift/night shift))
                          (-> (- (count unhoused-citizen-ids)
                                 (vacant-homestead-shelter world))
                              (/ capacity)
                              Math/ceil
                              long
                              (max 0))
                          0)]
    (-> (reduce (fn [memo lot-id]
                  (actions/claim-and-build memo {:actor-id homesteader-id
                                                 :lot-id lot-id
                                                 :improvement-type :improvement.type/homestead}))
                world
                (->> (keys free-lots)
                     shuffle
                     (take homestead-count)))
        (select-keys [:world/free-lots :world/actors :world/txs :world/events])
        (as-> outputs
          (merge {:world/txs []
                  :world/events []}
                 outputs)))))

(def rules
  [#'homesteading])
