(ns georgetown.client.ui.pages.flows
  (:require
    [bloom.commons.pages :as pages]
    [clojure.string :as string]
    [georgetown.client.state :as state]
    [georgetown.client.ui.stock-flow :as stock-flow]))

;; flows come from :sim.out/flows, {resource {flow-key {sector amount}}}, since the previous report;
;; a flow whose sector amounts do not cancel out comes from, or goes to, outside the island

(def sector-order
  [:sector/government
   :sector/homesteaders
   :sector/oligarchs
   :sector/citizens
   :sector/improvements
   :sector/outside])

(def sector-labels
  {:sector/government "government"
   :sector/homesteaders "homesteaders"
   :sector/oligarchs "oligarchs"
   :sector/citizens "citizens"
   :sector/improvements "improvements"
   :sector/outside "outside"})

;; spaced for the tallest cards (the money diagram's, about 37px a row),
;; so that cards on neighbouring arrows do not overlap
(def sector-positions
  {:sector/government [380 50]
   :sector/homesteaders [690 50]
   :sector/oligarchs [70 530]
   :sector/citizens [690 530]
   :sector/improvements [70 970]
   :sector/outside [380 970]})

(def flow-labels
  {:flow/food-market "food market"
   :flow/food-selling "food selling"
   :flow/eating "eating"
   :flow/deed-taxes "deed taxes"
   :flow/dividend "dividend"
   :flow/demurrage "demurrage"
   :flow/citizens-demurrage "demurrage"
   :flow/bankruptcy "bankruptcy"
   :flow/building "building"
   :flow/demolition "demolition"
   :flow/lot-purchase "lot purchases"
   :flow/loan "new loans"
   :flow/loan-payment "loan payments"
   :flow/interest "interest"
   :flow/write-off "write-offs"
   :flow/birth "births"
   :flow/immigration "immigration"
   :flow/death "deaths"
   :flow/emigration "emigration"
   :flow/decay "decay"
   :flow/logistics "logistics"
   :flow/construction "construction"
   :flow/salvage "salvage"
   :flow/abandoned "abandoned"})

(def offer-group-labels
  {[:resource/money :flow/jobs] "wages"
   [:resource/food :flow/jobs] "farming"
   [:resource/work :flow/jobs] "work"
   [:resource/money :flow/rent] "rent"
   [:resource/money :flow/services] "services"
   [:resource/food :flow/services] "foraging & fishing"})

(defn flow-label [resource flow-key]
  (or (offer-group-labels [resource flow-key])
      (flow-labels flow-key)
      (if (keyword? flow-key)
        (string/replace (name flow-key) "." " ")
        "unknown")))

(defn offer-group
  "Offer flows (eg. :offer/farm.job) are many; they are shown by kind"
  [flow-key]
  (cond
    (not (keyword? flow-key)) :flow/unknown
    (not= "offer" (namespace flow-key)) flow-key
    (string/ends-with? (name flow-key) ".job") :flow/jobs
    (string/ends-with? (name flow-key) ".rental") :flow/rent
    :else :flow/services))

(defn grouped-flows
  [flows]
  (->> flows
       (reduce (fn [memo [flow-key sector-amounts]]
                 (update memo (offer-group flow-key) (fn [existing]
                                                       (merge-with + existing sector-amounts))))
               {})))

(def tolerance 1e-6)

(defn sector-rank [sector]
  (.indexOf sector-order sector))

(defn add-edge
  "Edges are keyed by sorted sector pair; a positive amount goes from the first to the second"
  [edges flow-key from to amount]
  (if (< (sector-rank from) (sector-rank to))
    (update-in edges [[from to] flow-key] (fnil + 0) amount)
    (update-in edges [[to from] flow-key] (fnil + 0) (- amount))))

(defn flow-edges
  [edges [flow-key sector-amounts]]
  (let [entries (->> sector-amounts
                     (remove (fn [[_ amount]]
                               (< (abs amount) tolerance))))
        [[from from-amount] [to to-amount]] (sort-by second entries)]
    (if (and (= 2 (count entries))
             (neg? from-amount)
             (pos? to-amount))
      (let [transfer (min (- from-amount) to-amount)
            residual (+ from-amount to-amount)]
        (cond-> (add-edge edges flow-key from to transfer)
          (< tolerance residual)
          (add-edge flow-key :sector/outside to residual)

          (< residual (- tolerance))
          (add-edge flow-key from :sector/outside (- residual))))
      (->> entries
           (reduce (fn [edges [sector amount]]
                     (add-edge edges flow-key :sector/outside sector amount))
                   edges)))))

(defn tick-edges
  "{[sector sector] {flow-key amount}}"
  [flows]
  (->> flows
       (reduce flow-edges {})))

(defn unaccounted
  "Per sector, the stock change that no flow explains; should be empty"
  [current previous]
  (let [flow-sums (->> (vals (:flows current))
                       (apply merge-with +))]
    (->> (concat (keys (:stocks current))
                 (keys (:stocks previous))
                 (keys flow-sums))
         set
         (map (fn [sector]
                [sector (- (get-in current [:stocks sector] 0)
                           (get-in previous [:stocks sector] 0)
                           (get flow-sums sector 0))]))
         (filter (fn [[_ residual]]
                   (< 0.01 (abs residual)))))))

(def canvas-margin-x 90)
(def canvas-margin-y 100)

(defn cropped
  "Shifts the nodes, and sizes the canvas, to fit the sectors in use"
  [{:keys [nodes] :as spec}]
  (if (empty? nodes)
    spec
    (let [min-x (- (apply min (map :x nodes)) canvas-margin-x)
          max-x (+ (apply max (map :x nodes)) canvas-margin-x)
          min-y (- (apply min (map :y nodes)) canvas-margin-y)
          max-y (+ (apply max (map :y nodes)) canvas-margin-y)]
      (assoc spec
        :width (max (- max-x min-x) 200)
        :height (- max-y min-y)
        :nodes (map (fn [node]
                      (-> node
                          (update :x - min-x)
                          (update :y - min-y)))
                    nodes)))))

(def expected-flows
  "Flows shown even when they have not happened yet; {resource [[sector sector flow-key]]}"
  {:resource/money [[:sector/oligarchs :sector/citizens :flow/jobs]
                    [:sector/oligarchs :sector/citizens :flow/rent]
                    [:sector/oligarchs :sector/citizens :flow/services]
                    [:sector/oligarchs :sector/citizens :flow/food-market]
                    [:sector/government :sector/oligarchs :flow/deed-taxes]
                    [:sector/government :sector/oligarchs :flow/demurrage]
                    [:sector/government :sector/oligarchs :flow/building]
                    [:sector/government :sector/oligarchs :flow/lot-purchase]
                    [:sector/government :sector/oligarchs :flow/bankruptcy]
                    [:sector/government :sector/citizens :flow/dividend]
                    [:sector/government :sector/citizens :flow/citizens-demurrage]
                    [:sector/oligarchs :sector/outside :flow/loan]
                    [:sector/oligarchs :sector/outside :flow/loan-payment]
                    [:sector/citizens :sector/outside :flow/immigration]
                    [:sector/citizens :sector/outside :flow/birth]
                    [:sector/citizens :sector/outside :flow/emigration]
                    [:sector/citizens :sector/outside :flow/death]]
   :resource/food [[:sector/oligarchs :sector/citizens :flow/food-market]
                   [:sector/oligarchs :sector/outside :flow/jobs]
                   [:sector/oligarchs :sector/outside :flow/decay]
                   [:sector/citizens :sector/outside :flow/services]
                   [:sector/citizens :sector/outside :flow/eating]
                   [:sector/citizens :sector/outside :flow/decay]
                   [:sector/citizens :sector/outside :flow/emigration]
                   [:sector/citizens :sector/outside :flow/death]]
   :resource/debt [[:sector/oligarchs :sector/outside :flow/loan]
                   [:sector/oligarchs :sector/outside :flow/interest]
                   [:sector/oligarchs :sector/outside :flow/loan-payment]
                   [:sector/oligarchs :sector/outside :flow/write-off]]
   :resource/work [[:sector/oligarchs :sector/outside :flow/jobs]
                   [:sector/oligarchs :sector/outside :flow/food-selling]
                   [:sector/oligarchs :sector/outside :flow/decay]]
   :resource/citizen [[:sector/citizens :sector/outside :flow/birth]
                      [:sector/citizens :sector/outside :flow/immigration]
                      [:sector/citizens :sector/outside :flow/death]
                      [:sector/citizens :sector/outside :flow/emigration]]})

(defn expected-edge-flows
  "{[sector sector] [flow-key]}, with edge keys sorted as in add-edge"
  [resource]
  (->> (expected-flows resource)
       (reduce (fn [memo [sector-a sector-b flow-key]]
                 (update memo
                         (vec (sort-by sector-rank [sector-a sector-b]))
                         (fnil conj [])
                         flow-key))
               {})))

(defn diagram-spec
  "history: newest first, each {:flows {flow-key {sector amount}} :stocks {sector amount}}"
  [resource history]
  (let [edges-history (map (fn [entry]
                             (some-> (:flows entry) tick-edges))
                           history)
        expected-edges (expected-edge-flows resource)
        edge-keys (->> (concat (keys expected-edges)
                               (mapcat keys edges-history))
                       distinct)
        sectors (->> (concat (mapcat (fn [entry]
                                       (keys (:stocks entry)))
                                     history)
                             (apply concat edge-keys))
                     set
                     (sort-by sector-rank))]
    (cropped
     {:resource resource
      :nodes (for [sector sectors
                   :let [[x y] (sector-positions sector)]]
               {:id sector
                :label (sector-labels sector)
                :x x
                :y y
                :current (get-in (first history) [:stocks sector])
                :history (when (not= :sector/outside sector)
                           (map (fn [entry]
                                  (get-in entry [:stocks sector]))
                                history))})
      :edges (for [[from to :as edge-key] edge-keys
                   :let [flow-keys (->> edges-history
                                        (mapcat (fn [edges]
                                                  (keys (get edges edge-key))))
                                        sort
                                        (concat (get expected-edges edge-key))
                                        distinct)
                         flows (for [flow-key flow-keys
                                     :let [values (map (fn [edges]
                                                         (when edges
                                                           (get-in edges [edge-key flow-key] 0)))
                                                       edges-history)]]
                                 {:id flow-key
                                  :label (flow-label resource flow-key)
                                  :current (first values)
                                  :history values})]]
               {:from from
                :to to
                :flows flows
                :net (->> flows
                          (map (fn [flow]
                                 (or (:current flow) 0)))
                          (reduce + 0))})})))

(defn resource-history
  [stats-history resource]
  (map (fn [stats]
         (when (:sim.out/flows stats)
           {:flows (grouped-flows (get-in stats [:sim.out/flows resource] {}))
            :stocks (get-in stats [:sim.out/stocks resource] {})}))
       stats-history))

(defn population-history
  [stats-history]
  (map (fn [stats]
         (when (:sim.out/flows stats)
           {:flows {:flow/birth {:sector/citizens (:sim.out/births stats)}
                    :flow/immigration {:sector/citizens (:sim.out/immigrations stats)}
                    :flow/death {:sector/citizens (- (:sim.out/deaths stats))}
                    :flow/emigration {:sector/citizens (- (:sim.out/emigrations stats))}}
            :stocks {:sector/citizens (:sim.out/population stats)}}))
       stats-history))

(defn unaccounted-view
  "Shown only when a stock changed without a recorded flow, ie. a stock write is missing its flow tag"
  [history]
  (let [[current previous] history]
    (when (and current previous)
      (when-let [residuals (seq (unaccounted current previous))]
        [:div {:tw "text-xs text-red-600"}
         "unaccounted: "
         (->> residuals
              (map (fn [[sector residual]]
                     (str (sector-labels sector) " " (.toFixed residual 2))))
              (string/join ", "))]))))

(defn diagram-section
  [{:keys [title resource history fraction-digits]}]
  (let [history (remove nil? history)]
    [:section {:tw "space-y-1"}
     [:h2 title]
     (let [spec (diagram-spec resource history)]
       (cond
         (empty? history)
         [:div {:tw "text-sm text-gray-500"} "waiting for the next tick"]

         (empty? (:nodes spec))
         [:div {:tw "text-sm text-gray-500"} "none yet"]

         :else
         [:<>
          [stock-flow/diagram (assoc spec :fraction-digits (or fraction-digits 0))]
          [unaccounted-view history]]))]))

(defn flows-view
  []
  (let [stats-history @state/public-stats-history]
    [:div {:tw "space-y-4"}
     [:h1 "Stocks and Flows"]
     [:p {:tw "text-xs text-gray-500"}
      "boxes are stocks; cards on arrows are flows since the last tick, positive in the arrow's direction"]
     (doall
       (for [{:keys [title resource fraction-digits]}
             [{:title "money"
               :resource :resource/money}
              {:title "food"
               :resource :resource/food}
              {:title "debt"
               :resource :resource/debt}
              {:title "work"
               :resource :resource/work
               ;; work flows are fractions
               :fraction-digits 2}]]
         ^{:key title}
         [diagram-section {:title title
                           :resource resource
                           :fraction-digits fraction-digits
                           :history (resource-history stats-history resource)}]))
     [diagram-section {:title "population"
                       :resource :resource/citizen
                       :history (population-history stats-history)}]]))

(defn page
  [_]
  [flows-view])

(pages/register-page!
  {:page/id :page/flows
   :page/view #'page
   :page/path "/island/:island-id/flows"
   :page/parameters {:island-id :uuid}
   :page/on-enter! (fn [[_ {:keys [island-id]}]]
                     (state/set-island-id! island-id))})
