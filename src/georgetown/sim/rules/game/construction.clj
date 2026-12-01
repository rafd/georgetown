(ns georgetown.sim.rules.game.construction
  (:require
    [datascript.core :as d]
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.types :as types]))

;; float sums can end a hair below the target
(def target-tolerance 1e-6)

(def empty-salvage-amount 1e-3)

(defn sites
  "{:improvement :improvement-type :status :progress :on-hand} per construction or demolition site"
  [island-db status]
  (->> (d/q '[:find ?improvement ?improvement-type ?progress
              :in $ ?status
              :where
              [?improvement :improvement/status ?status]
              [?improvement :improvement/type ?improvement-type]
              [?improvement :improvement/progress ?progress]]
            island-db
            status)
       (map (fn [[improvement improvement-type progress]]
              (let [improvement-entity (d/entity island-db improvement)]
                {:improvement improvement
                 :improvement-type improvement-type
                 :status status
                 :progress progress
                 :target (construction/improvement-work-target improvement-entity)
                 :on-hand (actions/site-on-hand improvement-entity)})))))

(defn site-step
  [{:keys [improvement-type status progress target on-hand]}]
  (let [work (get on-hand :resource/work 0.0)]
    (case status
      :improvement.status/construction
      (construction/construction-step {:improvement-type improvement-type
                                       :progress progress
                                       :work work
                                       :on-hand on-hand})
      :improvement.status/demolition
      (min work (construction/remaining-work target progress)))))

(defn site-steps
  "[improvement improvement-type status step] per site that has work to use"
  [island-db]
  (->> [:improvement.status/construction
        :improvement.status/demolition]
       (mapcat (fn [status]
                 (sites island-db status)))
       (keep (fn [{:keys [improvement improvement-type status] :as site}]
               (let [step (site-step site)]
                 (when (pos? step)
                   [improvement improvement-type status step]))))))

(defn step-consumption
  "{resource amount} that a step uses"
  [improvement-type status step]
  (cond-> {:resource/work step}
    (= :improvement.status/construction status)
    (merge (construction/step-materials improvement-type step))))

(defn consumption-txs
  [improvement improvement-type status step]
  (->> (step-consumption improvement-type status step)
       (map (fn [[resource amount]]
              (stocks/add improvement :improvement/stocks resource (- amount) :flow/construction)))))

(defn done?
  [{:keys [progress target]}]
  (<= (- target progress)
      target-tolerance))

(defn finished-sites
  [island-db status]
  (->> (sites island-db status)
       (filter done?)))

(defn salvage-empty?
  [island-db improvement]
  (let [improvement-entity (d/entity island-db improvement)]
    (and (empty? (:improvement/salvage improvement-entity))
         (->> (:improvement/stocks improvement-entity)
              (filter (fn [stock]
                        (contains? types/material-resources (:stock/resource stock))))
              (every? (fn [stock]
                        (< (:stock/amount stock) empty-salvage-amount)))))))

(defn completed-constructions
  [island-db]
  (->> (finished-sites island-db :improvement.status/construction)
       (map :improvement)))

(defn releasable-salvage
  [island-db]
  (->> (finished-sites island-db :improvement.status/demolition)
       (map :improvement)
       (filter (fn [improvement]
                 (seq (:improvement/salvage (d/entity island-db improvement)))))))

(defn completed-demolitions
  [island-db]
  (->> (finished-sites island-db :improvement.status/demolition)
       (map :improvement)
       (filter (fn [improvement]
                 (salvage-empty? island-db improvement)))))

(tr/defrule site-work
  "Construction sites turn work and materials into progress; demolition sites turn work into progress"
  :what
  [?island :island/id _]
  [(site-steps $) [[?improvement ?improvement-type ?status ?step] ...]]
  :then
  [:tr/update ?improvement :improvement/progress + ?step]
  (consumption-txs ?improvement ?improvement-type ?status ?step))

(tr/defrule construction-completion
  "Finished construction sites become active improvements"
  :what
  [?island :island/id _]
  [(completed-constructions $) [?improvement ...]]
  :then
  (actions/complete-construction ?improvement))

(tr/defrule salvage-release
  "Finished demolition sites hand back their salvage, which logistics then moves out"
  :what
  [?island :island/id _]
  [(releasable-salvage $) [?improvement ...]]
  :then
  (actions/release-salvage ?improvement))

(tr/defrule demolition-completion
  "Finished demolition sites with no salvage left free their lot"
  :what
  [?island :island/id _]
  [(completed-demolitions $) [?improvement ...]]
  :then
  (actions/finish-demolition ?improvement))
