(ns georgetown.client.productivity
  (:require
    [georgetown.sim.production :as production]))

(defn mean [values]
  (when (seq values)
    (/ (reduce + values)
       (count values))))

(defn workers-skill
  "mean skill productivity of this shift's workers; nil when nobody works"
  [offer offerable]
  (->> (:citizen/_offer offer)
       (map (fn [citizen]
              (production/skill-productivity citizen (:offerable/skill-productivity-weights offerable))))
       mean))

(defn job-offerable? [offerable]
  (contains? offerable :offerable/skill-productivity-weights))

(defn offer-production-params
  [{:keys [island lot offer offerable]}]
  (cond->
    {:production/offer offer
     :production/offerable offerable
     :production/skill (workers-skill offer offerable)}
    (:offerable/environment offerable)
    (assoc :production/site (production/island-lot-site island lot)
           :production/day (production/current-day island))))

(defn net-productivity
  "yield / max possible yield (all capacity filled at 100% productivity)"
  [{:keys [factor worker-count capacity]}]
  (/ (* worker-count factor)
     (or capacity 1)))

(defn offer-yields
  "resource -> yield of the current workers"
  [{:keys [offer] :as params}]
  (->> (:production/outputs (production/output-breakdown (offer-production-params params)))
       (map (fn [{:output/keys [resource amount]}]
              [resource (* (count (:citizen/_offer offer)) amount)]))
       (into {})))
