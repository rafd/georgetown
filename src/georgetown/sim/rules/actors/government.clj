(ns georgetown.sim.rules.actors.government
  (:require
    [georgetown.sim.constants :as constants]
    [georgetown.sim.world :as world]))

(defn deed-taxes
  {:rule/description "Oligarchs pay taxes on their deeds"
   :rule/inputs #{:world/deed-rates}
   :rule/mutates #{:world/actors}
   :rule/outputs #{:world/actor-tax-deltas}}
  [{:world/keys [deed-rates] :as world}]
  (let [oligarchs (world/oligarchs world)
        actor-tax-deltas (->> deed-rates
                              (filter (fn [[owner-id _rate _deed-id]]
                                        (contains? oligarchs owner-id)))
                              (reduce (fn [memo [owner-id rate _deed-id]]
                                        (update memo owner-id (fnil + 0) (- rate)))
                                      {}))]
    {:world/actors (->> actor-tax-deltas
                        (reduce (fn [memo [actor-id amount]]
                                  (world/update-actor-money memo actor-id amount))
                                world)
                        :world/actors)
     :world/actor-tax-deltas actor-tax-deltas}))

(defn citizens-dividend
  {:rule/description "Tax revenue and helicopter money go to citizens per capita"
   :rule/inputs #{:world/actor-tax-deltas}
   :rule/mutates #{:world/citizens :world/actors}
   :rule/outputs #{:world/public-stats}}
  ;; taxes come in, a fraction of the state balance goes out
  ;; as a citizens dividend, plus helicopter money, to keep the money supply
  ;; proportional to population
  [{:world/keys [actor-tax-deltas citizens] :as world}]
  (let [state-actor-id (world/state-actor-id world)
        population (count citizens)
        revenues (->> actor-tax-deltas
                      vals
                      (reduce + 0)
                      -)
        state-balance (+ (world/state-money-balance world) revenues)
        dividend (* constants/citizens-dividend-rate state-balance)
        total-citizen-savings (->> citizens
                                   vals
                                   (map :citizen/savings)
                                   (reduce + 0.0))
        oligarch-balance (->> (world/oligarchs world)
                              vals
                              (map :actor/money-balance)
                              (reduce + 0))
        net-money-balance (+ state-balance
                             total-citizen-savings
                             oligarch-balance)
        helicopter-money (max 0
                              (- (* constants/money-supply-target-per-citizen population)
                                 net-money-balance))
        per-citizen-dividend (if (pos? population)
                               (/ (+ dividend helicopter-money)
                                  population)
                               0)]
    (-> (->> (keys citizens)
             (reduce (fn [memo citizen-id]
                       (world/update-citizen-savings memo citizen-id per-citizen-dividend))
                     world))
        (world/update-actor-money state-actor-id (- revenues dividend))
        (assoc :world/public-stats {:sim.out/helicopter-money helicopter-money})
        (select-keys [:world/citizens
                      :world/actors
                      :world/public-stats]))))

(def rules
  [#'deed-taxes
   #'citizens-dividend])
