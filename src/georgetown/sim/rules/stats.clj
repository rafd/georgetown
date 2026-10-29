(ns georgetown.sim.rules.stats
  (:require
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.world :as world]))

(defn citizen-food [citizen]
  (get-in citizen [:citizen/stocks :resource/food :stock/amount] 0.0))

(defn public-stats
  {:rule/description "Joy and the end-of-tick citizen stats"
   :rule/inputs #{:world/epoch :world/shift :world/citizens}
   :rule/outputs #{:world/public-stats :world/joy}}
  [{:world/keys [epoch shift citizens]}]
  (let [population (count citizens)
        joy (->> citizens
                 vals
                 (map (fn [citizen]
                        (- 1 (citizen/mean-stress citizen))))
                 (reduce + 0.0))]
    {:world/joy joy
     :world/public-stats
     {:sim.out/epoch epoch
      :sim.out/shift shift
      :sim.out/population population
      :sim.out/total-citizen-food (->> citizens
                                       vals
                                       (map citizen-food)
                                       (reduce + 0.0))
      :sim.out/mean-physical-stress (if (pos? population)
                                      (/ (->> citizens
                                              vals
                                              (map :citizen/physical-stress)
                                              (reduce + 0.0))
                                         population)
                                      0)
      :sim.out/mean-mental-stress (if (pos? population)
                                    (/ (->> citizens
                                            vals
                                            (map :citizen/mental-stress)
                                            (reduce + 0.0))
                                       population)
                                    0)
      :sim.out/citizen-states (->> citizens
                                   (map (fn [[citizen-id citizen]]
                                          [citizen-id
                                           {:citizen-state/savings (world/citizen-money citizen)
                                            :citizen-state/food (citizen-food citizen)
                                            :citizen-state/physical-stress (:citizen/physical-stress citizen)
                                            :citizen-state/mental-stress (:citizen/mental-stress citizen)}]))
                                   (into {}))
      :sim.out/joy joy}}))

(def rules
  [#'public-stats])
