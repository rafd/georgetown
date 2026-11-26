(ns georgetown.client.ui.stock-flow
  (:require
    [georgetown.client.ui.dataviz :as dataviz]
    [reagent.core :as r]))

;; a diagram is {:width :height :fraction-digits :nodes [node] :edges [edge]}
;;   node: {:id :label :x :y :current :history}, x y is the card center
;;   edge: {:from :to :net :flows [{:id :label :current :history}]}
;;   a positive flow value moves the resource from :from to :to
;; histories are newest first, as in state/public-stats-history

(def node-width 140)
(def flow-card-width 160)

(defn midpoint [from-node to-node]
  [(/ (+ (:x from-node) (:x to-node)) 2)
   (/ (+ (:y from-node) (:y to-node)) 2)])

(defn stroke-width [net max-net]
  (if (pos? max-net)
    (+ 1 (* 7 (/ (abs net) max-net)))
    1))

(def node-half-height 34)

(defn card-border-point
  "Where the line from `from` to the center of the `to` card crosses the card's border"
  [from to]
  (let [delta-x (- (:x from) (:x to))
        delta-y (- (:y from) (:y to))
        scale (min (if (zero? delta-x) ##Inf (/ (+ 4 (/ node-width 2)) (abs delta-x)))
                   (if (zero? delta-y) ##Inf (/ (+ 4 node-half-height) (abs delta-y))))]
    {:x (+ (:x to) (* delta-x scale))
     :y (+ (:y to) (* delta-y scale))}))

(defn arrow-line
  [{:keys [from-node to-node net max-net]}]
  ;; the arrowhead points the way the net flow goes
  (let [[start end] (if (neg? net)
                      [to-node from-node]
                      [from-node to-node])
        start-point (card-border-point end start)
        end-point (card-border-point start end)]
    [:line {:x1 (:x start-point)
            :y1 (:y start-point)
            :x2 (:x end-point)
            :y2 (:y end-point)
            :stroke (if (zero? net) "#ddd" "#9ca3af")
            :stroke-width (stroke-width net max-net)
            :marker-end (when-not (zero? net) "url(#stock-flow-arrowhead)")}]))

(defn flow-row
  "Two grid cells: label, sparkline"
  [{:keys [label history bold?]} fraction-digits]
  [:<>
   [:span {:tw (if bold?
                 "text-xs font-bold"
                 "text-xs")}
    label]
   ;; left aligned, so bars and values line up across rows
   [:div {:tw "justify-self-start"}
    [dataviz/sparkline {:bar-width 1
                        :y-line 0
                        :fraction-digits fraction-digits}
     history]]])

(defn row-divider []
  [:div {:tw "border-t border-gray-300"
         :style {:grid-column "1 / -1"}}])

(defn net-history
  "Sums the flows per tick; nil where no flows were reported"
  [flows]
  (->> (map :history flows)
       (apply map (fn [& values]
                    (when (some some? values)
                      (reduce + 0 (remove nil? values)))))))

(defn flow-card
  [{:keys [from-node to-node edge fraction-digits]}]
  (let [[x y] (midpoint from-node to-node)]
    [:div {:tw "absolute bg-white border border-gray-300 rounded p-1 flex flex-col gap-1"
           :style {:left (str x "px")
                   :top (str y "px")
                   :width (str flow-card-width "px")
                   :transform "translate(-50%, -50%)"}}
     [:div {:tw "text-xs text-gray-500"}
      (:label from-node) " → " (:label to-node)]
     [:div {:tw "grid items-center gap-x-1 gap-y-1"
            :style {:grid-template-columns "1fr auto"}}
      [flow-row {:label "net"
                 :bold? true
                 :history (net-history (:flows edge))}
       fraction-digits]
      (for [flow (:flows edge)]
        ^{:key (str (:id flow))}
        [:<>
         [row-divider]
         [flow-row flow fraction-digits]])]]))

(defn node-card
  [{:keys [label x y history]} fraction-digits]
  [:div {:tw "absolute bg-gray-100 border-2 border-gray-500 rounded p-1"
         :style {:left (str x "px")
                 :top (str y "px")
                 :width (str node-width "px")
                 :transform "translate(-50%, -50%)"}}
   [:div {:tw "text-sm font-bold"} label]
   (when history
     [dataviz/multi-sparkline {:baseline :dynamic
                               :fraction-digits fraction-digits}
      history])])

(defn canvas
  [{:keys [width height nodes edges fraction-digits]}]
  (let [nodes-by-id (->> nodes
                         (map (fn [node]
                                [(:id node) node]))
                         (into {}))
        max-net (->> edges
                     (map (fn [edge]
                            (abs (:net edge))))
                     (reduce max 0))]
    [:<>
     [:div {:tw "relative"
            :style {:width (str width "px")
                    :height (str height "px")}}
      [:svg {:tw "absolute inset-0"
             :width width
             :height height}
       [:defs
        [:marker {:id "stock-flow-arrowhead"
                  :viewBox "0 0 10 10"
                  :refX 10
                  :refY 5
                  :markerWidth 4
                  :markerHeight 4
                  :orient "auto-start-reverse"}
         [:path {:d "M 0 0 L 10 5 L 0 10 z"
                 :fill "#9ca3af"}]]]
       (for [edge edges]
         ^{:key (str (:from edge) (:to edge))}
         [arrow-line {:from-node (nodes-by-id (:from edge))
                      :to-node (nodes-by-id (:to edge))
                      :net (:net edge)
                      :max-net max-net}])]
      (for [edge edges]
        ^{:key (str (:from edge) (:to edge))}
        [flow-card {:fraction-digits fraction-digits
                    :from-node (nodes-by-id (:from edge))
                    :to-node (nodes-by-id (:to edge))
                    :edge edge}])
      (for [node nodes]
        ^{:key (str (:id node))}
        [node-card node fraction-digits])]]))

(defn diagram
  "The canvas, scaled down to fit its container's width"
  [{:keys [width height] :as spec}]
  (r/with-let [available-width (r/atom nil)
               observer (js/ResizeObserver.
                          (fn [entries]
                            (reset! available-width (.. (first entries) -contentRect -width))))
               ref-fn (fn [element]
                        (if element
                          (.observe observer element)
                          (.disconnect observer)))]
    (let [scale (if @available-width
                  (min 1 (/ @available-width width))
                  1)]
      [:div {:ref ref-fn
             :style {:height (str (* scale height) "px")}}
       [:div {:style {:transform (str "scale(" scale ")")
                      :transform-origin "top left"}}
        [canvas spec]]])
    (finally
      (.disconnect observer))))
