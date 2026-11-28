(ns georgetown.sim.rules.game.actors.homesteaders
  (:require
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.game.allocation :as allocation]
    [georgetown.sim.rules.util.island :as island]
    [georgetown.sim.rules.util.view :as view]
    [georgetown.sim.time :as time]
    [georgetown.sim.util.math :as math]))

(defn vacant-homestead-shelter
  [{:world/keys [offers utilizations]}]
  (->> offers
       (filter (fn [offer]
                 (= :offer/homestead.shelter (:offer/type offer))))
       (map (fn [offer]
              (* (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                 (- 1 (get utilizations (:offer/id offer) 0.0)))))
       (reduce + 0.0)))

(defn homestead-lot-score [site]
  (environment/annual-mean-factor
    (:offerable/environment (blueprints/offerables :offer/wilderness.foraging))
    site))

;; lower = stronger preference for good lots
(def homestead-lot-choice-temperature 0.15)

(defn homestead-sites
  "[lot-id wilderness-improvement-id] per homestead to build"
  [island-db]
  (let [{:world/keys [citizens wild-lots] :as world}
        (view/world island-db #{:world/citizens :world/offers :world/utilizations :world/wild-lots :world/actors})
        capacity (:offerable/capacity (blueprints/offerables :offer/homestead.shelter))
        homestead-count (if (seq (view/actor-ids-of-type world :actor.type/homesteader))
                          (-> (- (count (allocation/unhoused-tagged-citizen-ids citizens))
                                 (vacant-homestead-shelter world))
                              (/ capacity)
                              Math/ceil
                              long
                              (max 0))
                          0)]
    (if (zero? homestead-count)
      []
      (let [sites (island/sites island-db)]
        (->> (math/softmax-sample
               {:softmax/scores (->> wild-lots
                                     (filter (fn [[_lot-id lot]]
                                               (= :improvement.type/wilderness (:wild-lot/improvement-type lot))))
                                     (map (fn [[lot-id _lot]]
                                            [lot-id (homestead-lot-score (sites lot-id))]))
                                     (filter (fn [[_lot-id score]]
                                               (pos? score))))
                :softmax/temperature homestead-lot-choice-temperature
                :softmax/count homestead-count})
             (map (fn [lot-id]
                    [lot-id (get-in wild-lots [lot-id :wild-lot/improvement-id])])))))))

(tr/defrule homesteading
  "At night, the homesteader turns wilderness into free homesteads for unhoused citizens"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [(homestead-sites $) [[?lot-id ?wilderness-id] ...]]
  [?lot :lot/id ?lot-id]
  [?lot :lot/x ?x]
  [?lot :lot/y ?y]
  [?homesteader :actor/type :actor.type/homesteader]
  [?homesteader :actor/id ?homesteader-id]
  [?state :actor/type :actor.type/state]
  [?state :actor/id ?state-id]
  :then
  (concat
    (actions/clear-wild-txs ?wilderness-id)
    (actions/build-txs {:actor-id ?homesteader-id
                        :state-actor-id ?state-id
                        :lot-id ?lot-id
                        :lot {:lot/x ?x
                              :lot/y ?y}
                        :improvement-type :improvement.type/homestead})))
