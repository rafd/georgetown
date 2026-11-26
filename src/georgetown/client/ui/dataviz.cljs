(ns georgetown.client.ui.dataviz
  (:require
    [georgetown.client.ui.common :as ui]))

(defn make-interpolator
  [[x0 x1] [y0 y1]]
  (let [m (/ (- y1 y0) (- x1 x0))
        b (- y0 (* m x0))]
    (fn [x]
      (+ (* m x) b))))

(defn sparkline
  "fraction-digits: rounds the labels; without it, they are as is"
  [{:keys [bar-width y-min y-max y-line fraction-digits]} values]
  (let [bar-width (or bar-width 2)
        indicator-height 2
        x-count (count values)
        #_#_values (take x-count (repeatedly (fn [] (rand-nth [-3 0 3]))))
        present-values (remove nil? values)
        ;; with a y-line, the range is symmetric around it
        spread (when y-line
                 (apply max 0 (map (fn [v] (abs (- v y-line))) present-values)))
        y-min (or y-min
                  (if y-line
                    (- y-line spread)
                    (if (seq present-values) (apply min present-values) 0)))
        y-max (or y-max
                  (if y-line
                    (+ y-line spread)
                    (apply max y-min present-values)))
        neg-color "#dc2626"
        zero-color "#333"
        pos-color "#2563eb"
        ->color (fn [value]
                  (case (compare value 0)
                    1 pos-color
                    0 zero-color
                    -1 neg-color))
        height 32
        width (* x-count bar-width)
        ->x (make-interpolator [0 x-count] [0 width])
        ;; flat data would divide by zero, so center it
        ->y (if (= y-min y-max)
              (constantly (/ height 2))
              (make-interpolator [y-min y-max] [height 0]))]
    [:div {:tw "flex"}
     [:svg {:tw "shrink-0"
            :style {:width (str width "px")
                    :height (str height "px")}}
      (when y-line
        [:rect {:fill "#ccc"
                :height indicator-height
                :width width
                :x 0
                :y (- (->y y-line)
                      (/ indicator-height 2))}])
      ;; nil values are gaps
      (for [[i value] (map-indexed vector (reverse values))
            :when (some? value)]
        ^{:key i}
        [:rect {:fill (->color value)
                :width bar-width
                :height indicator-height
                :x (->x i)
                :y (+ (->y value)
                      (case (compare value 0)
                        1 (/ indicator-height 2)
                        0 1
                        -1 (- (/ indicator-height 2))))}])]
     [:div {:tw "flex flex-col text-right tabular-nums -mt-2px justify-between"}
      (for [[label-index [value bound?]]
            (map-indexed vector
                         [[y-max true]
                          [(first values) false]
                          [y-min true]])]
        ^{:key label-index}
        [:div {:style {:font-size "0.5rem"
                       :line-height 1
                       :opacity (if bound? 0.5 1)
                       :font-weight (when-not bound? "bold")
                       :color (when value (->color value))}}
         (cond
           (nil? value) "–"
           fraction-digits (ui/format value fraction-digits)
           :else (.toLocaleString value))])]]))

(defn sparkbar
  [values]
  (let [width 60
        height 20
        y-range (apply max values)
        y-factor (/ height y-range)]
    [:svg {:style {:width (str width "px")
                   :height (str height "px")}}
     (for [[i value] (map-indexed vector values)]
       ^{:key i}
       [:rect {:fill (if (odd? i) "#9999ff" "#0000ff")
               :width 1
               :height (* y-factor value)
               :x i
               :y (- height (* y-factor value))}])]))

(defn plus-minus-sparkline
  [values]
  [sparkline {:y-line 0 :bar-width 1} values])

(defn multi-sparkline
  "Optional first arg: opts map.
   {:baseline :dynamic} sets the baseline to the min value (instead of 0).
   {:fraction-digits n} rounds the labels (by default, 0 when all current values are over 1, else 2)."
  [& args]
  (let [[opts datasets] (if (map? (first args))
                          [(first args) (rest args)]
                          [{} args])
        dynamic-baseline? (= :dynamic (:baseline opts))
        bar-width 2
        bar-height 32
        x-range (count (first datasets))
        right-pad 0
        width (+ (* x-range bar-width) right-pad)
        height bar-height
        colors ["#0000ff" "#9999ff"]
        present-values (remove nil? (flatten datasets))
        y-min (if (and dynamic-baseline? (seq present-values))
                (apply min present-values)
                0)
        ;; all-equal (or empty) data would divide by zero
        y-max (apply max y-min present-values)
        y-range (let [value-range (- y-max y-min)]
                  (if (pos? value-range)
                    value-range
                    1))
        ;; with a dynamic baseline, keep min bars visible
        min-bar-height (if dynamic-baseline? 1 0)
        y-factor (/ (- height min-bar-height) y-range)
        ->bar-height (fn [value]
                       (max 0 (+ min-bar-height (* y-factor (- value y-min)))))]
    [:div {:tw "flex gap-2px"}
     [:svg {:style {:width (str width "px")
                    :height (str height "px")}}
      (for [[dataset-index values] (map-indexed vector (reverse datasets))]
        ^{:key dataset-index}
        [:g
         ;; reverse values so the latest is on the right
         (for [[i value] (map-indexed vector (reverse values))
               ;; sometimes get nils (ex. no clearing price)
               :let [value (or value 0)]]
           ^{:key i}
           [:rect {:fill (get colors (dec (- (count datasets) dataset-index)))
                   :width bar-width
                   :height (->bar-height value)
                   :x (* i bar-width)
                   :y (- height (->bar-height value))}])])
      ;; placing labels at position in graph
      ;; overlapping, so for now, disable
      #_[:g
         (for [[dataset-index values] (map-indexed vector datasets)
               :let [value (first values)]]
           ^{:key dataset-index}
           [:text {:fill "black"
                   :font-size "10px"
                   :font-variant "tabular-nums"
                   :alignment-baseline "hanging"
                   :x (+ 2 (* bar-width x-range))
                   :y (- bar-height (* y-factor value))}
            (ui/format value 0)])]]
     (let [sig-figs (or (:fraction-digits opts)
                        (if (->> datasets
                                 (map first)
                                 (every? (fn [x] (< 1 x))))
                          0
                          2))]
       [:div {:tw "flex flex-col text-right tabular-nums -mt-2px justify-between"}
        (for [[label-index [value bound?]]
              (let [current-labels (->> datasets
                                        (map first)
                                        (map (fn [value] (or value 0)))
                                        (sort >)
                                        (map (fn [value] [value false])))
                    bound-labels [[y-max true]
                                  [y-min true]]]
                (map-indexed vector
                             (concat [(first bound-labels)]
                                     current-labels
                                     [(second bound-labels)])))]
          ^{:key label-index}
          [:div {:style {:font-size "0.5rem"
                         :line-height 1
                         :opacity (if bound? 0.5 1)
                         :font-weight (when-not bound? "bold")}}
           (ui/format value sig-figs)])])]))

(defn bar-graph-view [& values]
  [:div {:tw "w-150px bg-white"}
   [:div.numbers {:tw "flex justify-between"}
    (for [[i value] (map-indexed vector values)]
      ^{:key i}
      [:div {:tw "text-blue"
             :style {:font-size "0.7em"}}
       (ui/format value 0)])]
   [:div.bars {:tw "relative h-1.5em"}
    (for [[i value] (map-indexed vector values)]
      ^{:key i}
      [:div {:style {:width (str (* 100 (/ value (last values))) "%")}
             :tw "absolute top-0 h-1em left-0 bottom-0 bg-#0000ff55"}])]])

(defn market-graph-view
  [demand tenders]
  (let [width 100
        height 20
        tenders (->> tenders
                     (map (fn [tender]
                            (-> tender
                                (assoc :tender/price
                                  (/ (get-in tender [:tender/demand 1])
                                     (get-in tender [:tender/supply 1]))))))
                     (sort-by :tender/price)
                     (sort-by (complement :tender/active?)))
        x-range (->> tenders
                     (map (fn [tender] (get-in tender [:tender/supply 1])))
                     (apply +))
        y-range (->> tenders
                     (map :tender/price)
                     (apply max))
        x-factor (/ width x-range)
        y-factor (/ height y-range)]
    [:div {:tw "flex relative items-end"
           :style {:width (str width "px")
                   :height (str height "px")}}
     (into [:<>]
           (for [tender tenders
                 :let [height (* y-factor (:tender/price tender))
                       width (* x-factor (get-in tender [:tender/supply 1]))]]
             [:div {:tw "shrink-0 grow-0 bg-gray-300 odd:bg-gray-400"
                    :style {:width (str width "px")
                            :height (str height "px")}}
              [:div {:tw "bg-#00ff0077"
                     :style {:margin-top (str (* height (- 1 (:tender/fill-ratio tender))) "px")
                             :height (str (* height (:tender/fill-ratio tender)) "px")
                             :width (str width "px")}}]]))
     [:div.line
      {:tw "absolute grow-0 shrink-0"
       :style {:width (str (* x-factor demand) "px")
               :left 0
               :height height
               :border-right "1px solid red"}}]]))
