(ns georgetown.client.ui.map
  (:require
    [reagent.core :as r]
    [bloom.commons.pages :as pages]
    [georgetown.client.state :as state]
    [georgetown.client.ui.common :as ui]
    [georgetown.sim.biome :as biome]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.time :as time]
    [georgetown.sim.types :as types]))

(def tile-size 4)

;; must be less than georgetown.server.scheduler/tick-period;
;; the rest of the tick is time spent at a lot
(def citizen-move-seconds 4)

(defn ->color [x]
  (str "oklch(50% 70% " (hash x) ")"))

(defn version-view []
  (r/with-let [v (state/exec-atom! :query/version {})]
    [:a {:href "https://github.com/rafd/georgetown"}
     "v." (or (:version @v) "???")]))

(defn citizen-positions
  [island]
  (->> (:island/citizens island)
       (map (fn [citizen]
              {:citizen/id (:citizen/id citizen)
               :citizen/name (:citizen/name citizen)
               :citizen/idle? (nil? (:citizen/offer citizen))
               :lot/id (get-in citizen [:citizen/lot :lot/id])
               :lot/x (get-in citizen [:citizen/lot :lot/x])
               :lot/y (get-in citizen [:citizen/lot :lot/y])}))))

(defn jitter
  "Stable offset within a tile, 0.15..0.85 on each axis"
  [{:keys [citizen-id lot-id visit-start-epoch]}]
  (let [seed (hash [citizen-id lot-id visit-start-epoch])]
    [(+ 0.15 (* 0.7 (/ (mod seed 997) 997)))
     (+ 0.15 (* 0.7 (/ (mod (quot seed 997) 991) 991)))]))

(defn citizen-visits
  "Newest first; consecutive ticks at the same lot are one visit"
  [citizen-id]
  (->> @state/public-stats-history
       ;; newest first in the cache
       (keep (fn [stats]
               (when-let [lot-id (get-in stats [:sim.out/citizen-states citizen-id :citizen-state/lot-id])]
                 {:lot-id lot-id
                  :epoch (:sim.out/epoch stats)})))
       (partition-by :lot-id)
       (map (fn [ticks]
              {:visit/lot-id (:lot-id (first ticks))
               :visit/start-epoch (:epoch (last ticks))}))))

(defn citizen-dot
  [position]
  (let [{:lot/keys [id x y]} position
        current-visit (first (citizen-visits (:citizen/id position)))
        [dx dy] (jitter {:citizen-id (:citizen/id position)
                         :lot-id id
                         :visit-start-epoch (when (= id (:visit/lot-id current-visit))
                                              (:visit/start-epoch current-visit))})]
    [:div.citizen
     {:title (ui/citizen-display-name position)
      :style {:position "absolute"
              :top 0
              :left 0
              :width "0.4em"
              :height "0.4em"
              :margin "-0.2em 0 0 -0.2em"
              :border-radius "50%"
              :background "white"
              :border "1px solid #333"
              :pointer-events "none"
              ;; citizens without a lot have not been assigned yet
              :opacity (cond
                         (nil? x) 0
                         (:citizen/idle? position) 0.4
                         :else 1)
              :transform (str "translate("
                              (* tile-size (+ (or x 0) dx)) "em, "
                              (* tile-size (+ (or y 0) dy)) "em)")
              :transition (str "transform " citizen-move-seconds "s ease-in-out, opacity 0.5s")}}]))

(defn citizens-layer
  [island]
  [:div.citizens {:tw "absolute inset-0 pointer-events-none z-10"}
   (for [position (citizen-positions island)]
     ^{:key (:citizen/id position)}
     [citizen-dot position])])

(def citizen-path-length 10)

(defn citizen-path-points
  "Newest last; consecutive repeats collapsed"
  [island citizen-id]
  (let [lot-id->lot (->> (:island/lots island)
                         (map (fn [lot]
                                [(:lot/id lot) lot]))
                         (into {}))]
    (->> (citizen-visits citizen-id)
         (take citizen-path-length)
         reverse
         (keep (fn [visit]
                 (when-let [{:lot/keys [x y]} (lot-id->lot (:visit/lot-id visit))]
                   (let [[dx dy] (jitter {:citizen-id citizen-id
                                          :lot-id (:visit/lot-id visit)
                                          :visit-start-epoch (:visit/start-epoch visit)})]
                     [(+ x dx)
                      (+ y dy)])))))))

(defn citizen-path-layer
  [{:keys [island citizen-id lot-count-width lot-count-height]}]
  (let [points (citizen-path-points island citizen-id)
        point-count (count points)]
    (when (seq points)
      [:svg {:tw "absolute inset-0 pointer-events-none z-10"
             :width "100%"
             :height "100%"
             :viewBox (str "0 0 " lot-count-width " " lot-count-height)}
       (doall
         (for [[index [[x1 y1] [x2 y2]]] (->> points
                                              (partition 2 1)
                                              (map-indexed vector))]
           ^{:key (str "segment-" index)}
           [:line {:x1 x1
                   :y1 y1
                   :x2 x2
                   :y2 y2
                   :stroke "white"
                   :stroke-width 2
                   :stroke-dasharray "4 3"
                   :stroke-linecap "round"
                   :vector-effect "non-scaling-stroke"
                   ;; point-count - 1 segments; newest is fully opaque
                   :opacity (/ (inc index) (dec point-count))}]))])))

(defn stock-badge
  [{:keys [resource amount capacity]}]
  [:div.stock
   {:tw "bg-black px-0.75 py-0.5 gap-0.5 flex items-center"
    :style {:font-size "0.5em"}}
   [:div (:resource/icon (types/resources resource))]
   [:div {:title (str (Math/round amount) " / " capacity
                      " (" (Math/round (* 100 (/ amount capacity))) "%)")}
    [ui/pie {:tw "w-0.6rem h-0.6rem"
             :bg-color "#333"
             :fg-color "orange"}
     (min 1 (/ amount capacity))]]])

(defn site-progress-bar
  [improvement]
  (let [status (construction/improvement-status improvement)]
    (when (construction/site-status? status)
      [:div {:tw "absolute left-1 right-1"
             :style {:top "62%"
                     :pointer-events "none"}}
       [ui/progress-bar {:fraction (construction/progress-fraction improvement)
                         :color (if (= :improvement.status/demolition status)
                                  "#b91c1c"
                                  "#d97706")}]])))

(defn storage-stocks
  "Stocks of the improvement that its blueprint marks as storage"
  [improvement-type stocks]
  (for [blueprint-stock (:blueprint/stocks (blueprints/blueprints improvement-type))
        :when (and (= :stock.role/storage (:stock/role blueprint-stock))
                   (:stock/capacity blueprint-stock))
        :let [resource (:stock/resource blueprint-stock)]]
    {:resource resource
     :capacity (:stock/capacity blueprint-stock)
     :amount (or (->> stocks
                      (some (fn [stock]
                              (when (= resource (:stock/resource stock))
                                (:stock/amount stock)))))
                 0)}))

(defn map-view []
  [:div.wrapper {:tw "relative w-60% h-screen bg-blue-500"}
   (when-let [island @state/island]
     (let [lots (:island/lots island)
           x-range (:lot/x (apply max-key :lot/x lots))
           y-range (:lot/y (apply max-key :lot/y lots))
           lot-count-width (inc x-range)
           lot-count-height (inc y-range)
           improvement-id->offers (->> @state/offers
                                       (group-by (fn [offer]
                                                   (:improvement/id (:improvement/_offers offer)))))
           ;; only the actor's own improvements carry stocks
           improvement-id->stocks (->> @state/improvements
                                       (map (fn [improvement]
                                              [(:improvement/id improvement) (:improvement/stocks improvement)]))
                                       (into {}))]
       [:<>
        [:div.menu {:tw "absolute top-0 left-0 right-0 z-20 px-1 flex justify-between"}
         [:div {:tw "space-x-1"}
          [:a {:href (pages/path-for [:page/home {}])
               :title "home"}
           "🌎"]
          [:a {:href (pages/path-for [:page/island {:island-id (:island/id island)}])
               :title "island"}
           "🏝️"]
          [:a {:href (pages/path-for [:page/gazette {:island-id (:island/id island)}])
               :title "gazette"}
           "📈"]
          [:a {:href (pages/path-for [:page/flows {:island-id (:island/id island)}])
               :title "stocks and flows"}
           "🔀"]
          [:a {:href (pages/path-for [:page/feed {:island-id (:island/id island)}])
               :title "feed"}
           "📰"]
          [:a {:href (pages/path-for [:page/citizens {:island-id (:island/id island)}])
               :title "citizens"}
           "👤"]]
         [:div.epoch {:tw "bg-white px-1"}
          [ui/value-with-icon
           (time/format-date (:island/epoch island))
           [ui/shift-indicator #{(time/epoch->shift (:island/epoch island))}]]]
         (let [tag-count (fn [tag]
                           (->> (:island/citizens island)
                                (filter (fn [citizen]
                                          (some #{tag} (:citizen/tags citizen))))
                                count))
               hungry-count (tag-count :citizen.tag/hungry)
               unhoused-count (tag-count :citizen.tag/unhoused)]
           [:div.citizen-status {:tw "flex gap-1"}
            [:div.population {:tw "bg-white px-1"}
             [ui/resource-amount (:sim.out/population (:island/public-stats island)) 0 :resource/citizen]]
            [:div.joy {:tw "bg-white px-1"}
             [ui/resource-amount (:island/joy island) 0 :resource/joy]]
            (when (pos? hungry-count)
              [:div.hungry {:tw "bg-white px-1"
                            :title (str hungry-count " hungry")}
               "🍽️"])
            (when (pos? unhoused-count)
              [:div.unhoused {:tw "bg-white px-1"
                              :title (str unhoused-count " unhoused")}
               "⛺"])])
         (if @state/actor
           [:div {:tw "flex gap-1"}
            (doall
              (for [stock @state/stocks]
                ^{:key (:stock/id stock)}
                [:div {:tw "bg-white px-1"}
                 [ui/resource-amount (:stock/amount stock) 1 (:stock/resource stock)]]))
            [:div {:tw "bg-white px-1"}
             [ui/resource-amount @state/money-balance 0 :resource/money]]
            [:a {:href (pages/path-for [:page/finances {:island-id (:island/id island)}])
                 :title "financial report"}
             "💰"]
            [:a {:href (pages/path-for [:page/bank {:island-id (:island/id island)}])
                 :title "bank"}
             "🏦"]]
           [:div
            (if @state/user
              [ui/join-island-button @state/island-id]
              [ui/login-button])])]

        [:div.scrollable-map {:tw "overflow-auto h-full w-full z-10"}
         [:div.lots {:tw "relative"
                     :style {:width (str (* lot-count-width tile-size) "em")
                             :height (str (* lot-count-height tile-size) "em")}}
          [:div.title {:tw "absolute bottom-0 left-0 text-blue-800 px-1"}
           [version-view]]
          (doall
            (for [[y row-lots] (->> lots
                                    (sort-by (juxt :lot/x :lot/y))
                                    (group-by :lot/y)
                                    (sort-by key))]
              ^{:key y}
              [:div.row {:tw "flex"}
               (doall
                 (for [lot row-lots
                       :let [deed (:lot/deed lot)
                             improvement (:lot/improvement lot)
                             homesteader-lot? (= :actor.type/homesteader
                                                 (:actor/type (:actor/_deeds deed)))]]
                   ^{:key (:lot/x lot)}
                   [:a.lot
                    {:tw "group shrink-0 relative"
                     :href (pages/path-for [:page/lot {:island-id (:island/id island)
                                                       :lot-id (:lot/id lot)}])
                     :style {:width (str tile-size "em")
                             :height (str tile-size "em")
                             :background (biome/color (:island/latitude island) lot)
                             :color "white"}}
                    (when (pages/active?
                           [:page/lot {:island-id (:island/id island)
                                       :lot-id (:lot/id lot)}])
                      [:div.active-indicator
                       {:tw "absolute inset-0 border-4 border-white-400 pointer-events-none opacity-50"}])
                    (when deed
                      [:div.deed
                       {:tw "h-full block relative"}
                       (when-not homesteader-lot?
                         [:div.rate
                          {:tw "absolute top-0 left-0 py-0.5 px-1 text-white tabular-nums"
                           :style {:font-size "0.5em"
                                   :background-color (->color (:actor/id (:actor/_deeds deed)))}}
                          (:deed/rate deed)])
                       (when improvement
                         [:div.improvement
                          [:div.icon {:style {:font-size (str (/ tile-size 2) "em")
                                              :text-align "center"
                                              :pointer-events "none"
                                              :line-height (str (/ tile-size 2) "em")
                                              :opacity (when (construction/site-status? (construction/improvement-status improvement))
                                                         0.45)}}
                           (let [blueprint (blueprints/blueprints (:improvement/type improvement))]
                             (when-not (contains? #{:improvement.type/wilderness
                                                    :improvement.type/shore}
                                                  (:improvement/type improvement))
                               (:blueprint/icon blueprint)))]
                          [site-progress-bar improvement]
                          (when-not homesteader-lot?
                            [:div.offers
                             {:tw "absolute bottom-0 left-0 right-0 flex justify-between"
                              :style {:font-size "0.3em"}}
                             (for [stock (storage-stocks (:improvement/type improvement)
                                                         (improvement-id->stocks (:improvement/id improvement)))]
                               ^{:key (:resource stock)}
                               [stock-badge stock])
                             (for [offer (->> improvement
                                              :improvement/id
                                              improvement-id->offers
                                              (filter blueprints/offer-active?)
                                              (sort-by (fn [offer]
                                                         (blueprints/offerable-id->order (:offer/type offer)))))
                                   :let [offerable (blueprints/offerables (:offer/type offer))]]
                               ^{:key (:offer/id offer)}
                               [:div.offer
                                {:tw "bg-black px-0.75 py-0.5 gap-0.5 flex items-center"
                                 :style {:font-size "0.5em"}}
                                [:div (:offerable/icon offerable)]
                                [:div {:title (let [percent (str (Math/round (* 100 (:offer/utilization offer))) "%")]
                                                (if-let [capacity (:offerable/capacity offerable)]
                                                  (str (Math/round (* (:offer/utilization offer) capacity)) " / " capacity
                                                       " (" percent ")")
                                                  percent))}
                                 [ui/pie {:tw "w-0.6rem h-0.6rem"
                                          :bg-color "#333"
                                          :fg-color "green"}
                                  (:offer/utilization offer)]]])])])])]))]))
          (let [[page-id {:keys [citizen-id]}] (pages/->args @pages/current-page)]
            (when (= :page/citizen page-id)
              [citizen-path-layer {:island island
                                   :citizen-id citizen-id
                                   :lot-count-width lot-count-width
                                   :lot-count-height lot-count-height}]))
          [citizens-layer island]]]]))])

(defn page-wrapper
  [sidebar]
  [:div {:tw "flex w-screen h-screen"}
   [map-view]
   [:div {:tw "p-2 overflow-auto"}
    sidebar]])
