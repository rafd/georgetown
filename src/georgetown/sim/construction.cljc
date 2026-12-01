(ns georgetown.sim.construction
  (:require
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.blueprints :as blueprints]))

(def demolition-work-share 0.5)

(def salvage-share 0.5)

;; work done ahead of materials waits on site
(def site-work-decay 0.002)

(defn improvement-status
  [improvement]
  (or (:improvement/status improvement)
      :improvement.status/active))

(defn construction
  [improvement-type]
  (:blueprint/construction (blueprints/blueprints improvement-type)))

(defn instant?
  [improvement-type]
  (nil? (construction improvement-type)))

(defn site-status?
  [status]
  (contains? #{:improvement.status/construction
               :improvement.status/demolition}
             status))

(defn work-target
  "the target for a status, before anything is built"
  [improvement-type status]
  (when-let [work (:construction/work (construction improvement-type))]
    (case status
      :improvement.status/construction (double work)
      :improvement.status/demolition (* demolition-work-share work)
      nil)))

(defn demolition-work
  "demolition takes a share of the work that was done"
  [{:keys [improvement-type status progress]}]
  (case status
    :improvement.status/construction (* demolition-work-share (or progress 0.0))
    (work-target improvement-type :improvement.status/demolition)))

(defn improvement-work-target
  "the target for the improvement's current status; demolition sets its own at the start"
  [improvement]
  (let [status (improvement-status improvement)]
    (if (= :improvement.status/demolition status)
      (or (:improvement/demolition-work improvement)
          (work-target (:improvement/type improvement) status))
      (work-target (:improvement/type improvement) status))))

(defn progress-fraction
  [improvement]
  (let [target (improvement-work-target improvement)]
    (if (pos? (or target 0))
      (/ (or (:improvement/progress improvement) 0) target)
      1.0)))

(defn remaining-work
  [target progress]
  (max 0.0 (- (or target 0.0)
              (or progress 0.0))))

(defn remaining-construction-work
  [improvement-type progress]
  (remaining-work (work-target improvement-type :improvement.status/construction) progress))

(defn materials
  [improvement-type]
  (or (:construction/materials (construction improvement-type))
      {}))

(defn material-per-work
  [improvement-type]
  (let [work (:construction/work (construction improvement-type))]
    (->> (materials improvement-type)
         (map (fn [[resource amount]]
                [resource (/ (double amount) work)]))
         (into {}))))

(defn materials-still-needed
  "materials that the site has yet to consume"
  [improvement-type progress]
  (let [remaining (remaining-construction-work improvement-type progress)]
    (->> (material-per-work improvement-type)
         (map (fn [[resource per-work]]
                [resource (* per-work remaining)]))
         (into {}))))

(defn material-space
  "how much more of the resource the site can take"
  [{:keys [improvement-type progress resource on-hand]}]
  (max 0.0 (- (get (materials-still-needed improvement-type progress) resource 0.0)
              on-hand)))

(defn material-supported-work
  "work that the materials on hand allow (##Inf when the site needs none)"
  [improvement-type on-hand]
  (->> (material-per-work improvement-type)
       (map (fn [[resource per-work]]
              (/ (get on-hand resource 0.0) per-work)))
       (reduce min ##Inf)))

(defn construction-step
  "work that the site turns into progress this tick"
  [{:keys [improvement-type progress work on-hand]}]
  (min work
       (remaining-construction-work improvement-type progress)
       (material-supported-work improvement-type on-hand)))

(defn step-materials
  "materials that a construction step consumes"
  [improvement-type step]
  (->> (material-per-work improvement-type)
       (map (fn [[resource per-work]]
              [resource (* per-work step)]))
       (into {})))

(defn work-limit
  "the most work the site can use before more materials arrive"
  [{:keys [improvement-type status progress target on-hand]}]
  (let [remaining (remaining-work target progress)]
    (case status
      :improvement.status/construction (min remaining (material-supported-work improvement-type on-hand))
      :improvement.status/demolition remaining
      0.0)))

(defn salvage
  "{resource amount} that demolition gives back:
   a share of what the improvement consumed, plus all unused materials on site"
  [{:keys [improvement-type status progress on-hand]}]
  (let [consumed (case status
                   :improvement.status/construction (step-materials improvement-type (or progress 0.0))
                   :improvement.status/active (->> (materials improvement-type)
                                                   (map (fn [[resource amount]]
                                                          [resource (double amount)]))
                                                   (into {}))
                   {})]
    (->> (merge-with +
                     (->> consumed
                          (map (fn [[resource amount]]
                                 [resource (* salvage-share amount)]))
                          (into {}))
                     (if (= :improvement.status/construction status)
                       (select-keys on-hand (keys (materials improvement-type)))
                       {}))
         (remove (fn [[_resource amount]]
                   (zero? amount)))
         (into {}))))

(defn holding-role
  "logistics role of an improvement's stock of resource, by status"
  [improvement-type status resource]
  (case status
    :improvement.status/construction (when (contains? (materials improvement-type) resource)
                                       :stock.role/construction)
    :improvement.status/demolition :stock.role/salvage
    (blueprints/stock-role improvement-type resource)))

#_(rcf/enable!)

(rcf/tests
  "house: 40 work, 400 stone, 600 wood"
  (material-per-work :improvement.type/house)
  := {:resource/stone 10.0
      :resource/wood 15.0}

  "steps are limited by work, then by the scarcest material"
  (construction-step {:improvement-type :improvement.type/house
                      :progress 0.0
                      :work 5.0
                      :on-hand {:resource/stone 400.0
                                :resource/wood 600.0}})
  := 5.0
  (construction-step {:improvement-type :improvement.type/house
                      :progress 0.0
                      :work 5.0
                      :on-hand {:resource/stone 400.0
                                :resource/wood 30.0}})
  := 2.0
  (construction-step {:improvement-type :improvement.type/house
                      :progress 39.0
                      :work 5.0
                      :on-hand {:resource/stone 400.0
                                :resource/wood 600.0}})
  := 1.0

  "producers need only work"
  (construction-step {:improvement-type :improvement.type/quarry
                      :progress 0.0
                      :work 5.0
                      :on-hand {}})
  := 5.0

  "material space shrinks as the site consumes"
  (material-space {:improvement-type :improvement.type/house
                   :progress 20.0
                   :resource :resource/stone
                   :on-hand 50.0})
  := 150.0

  "salvage: half of what was consumed, plus what is unused"
  (salvage {:improvement-type :improvement.type/house
            :status :improvement.status/active})
  := {:resource/stone 200.0
      :resource/wood 300.0}
  (salvage {:improvement-type :improvement.type/house
            :status :improvement.status/construction
            :progress 20.0
            :on-hand {:resource/stone 50.0
                      :resource/work 3.0}})
  := {:resource/stone 150.0
      :resource/wood 150.0}

  "demolition takes half the work that was done"
  (demolition-work {:improvement-type :improvement.type/house
                    :status :improvement.status/active})
  := 20.0
  (demolition-work {:improvement-type :improvement.type/house
                    :status :improvement.status/construction
                    :progress 10.0})
  := 5.0
  (improvement-work-target {:improvement/type :improvement.type/house
                            :improvement/status :improvement.status/demolition
                            :improvement/demolition-work 5.0})
  := 5.0)
