(ns georgetown.client.ui.map
  (:require
    [reagent.core :as r]
    [bloom.commons.pages :as pages]
    [georgetown.client.state :as state]
    [georgetown.client.ui.common :as ui]
    [georgetown.sim.biome :as biome]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.time :as time]))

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
  (let [improvement-id->lot (->> (:island/lots island)
                                 (filter :lot/improvement)
                                 (map (fn [lot]
                                        [(:improvement/id (:lot/improvement lot)) lot]))
                                 (into {}))]
    (->> (:island/citizens island)
         (map (fn [citizen]
                (let [lot (-> citizen
                              (get-in [:citizen/offer :improvement/_offers :improvement/id])
                              improvement-id->lot)]
                  {:citizen/id (:citizen/id citizen)
                   :citizen/name (:citizen/name citizen)
                   :lot/x (:lot/x lot)
                   :lot/y (:lot/y lot)}))))))

(defn jitter
  "Stable offset within a tile, 0.15..0.85 on each axis"
  [citizen-id]
  (let [seed (hash citizen-id)]
    [(+ 0.15 (* 0.7 (/ (mod seed 997) 997)))
     (+ 0.15 (* 0.7 (/ (mod (quot seed 997) 991) 991)))]))

(defn citizen-dot
  [position]
  ;; idle citizens fade out where they last were, rather than jumping to 0,0
  (r/with-let [last-lot (atom nil)]
    (let [{:lot/keys [x y]} position
          [lot-x lot-y] (if x
                          (reset! last-lot [x y])
                          (or @last-lot [0 0]))
          [dx dy] (jitter (:citizen/id position))]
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
                :opacity (if x 1 0)
                :transform (str "translate("
                                (* tile-size (+ 1 lot-x dx)) "em, "
                                (* tile-size (+ 1 lot-y dy)) "em)")
                :transition (str "transform " citizen-move-seconds "s ease-in-out, opacity 0.5s")}}])))

(defn citizens-layer
  [island]
  [:div.citizens {:tw "absolute inset-0 pointer-events-none z-10"}
   (for [position (citizen-positions island)]
     ^{:key (:citizen/id position)}
     [citizen-dot position])])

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
                                                   (:improvement/id (:improvement/_offers offer)))))]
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
         [:div.joy {:tw "bg-white px-1"}
          [ui/resource-amount (:island/joy island) 0 :resource/joy]]
         [:div.population {:tw "bg-white px-1"}
          [ui/resource-amount (:sim.out/population (:island/public-stats island)) 0 :resource/citizen]]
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
                     :style {:padding (str tile-size "em")
                             :box-sizing "content-box"
                             :width (str (* lot-count-width tile-size) "em")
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
                             improvement (:lot/improvement lot)]]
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
                       {:tw "h-full block relative"
                        :style {:border-width "2px"
                                :border-style "solid"
                                :border-color (->color (:actor/id (:actor/_deeds deed)))}}
                       [:div.rate
                        {:tw "absolute top-0 left-0 py-0.5 px-1 text-white tabular-nums"
                         :style {:font-size "0.5em"
                                 :background-color (->color (:actor/id (:actor/_deeds deed)))}}
                        (:deed/rate deed)]
                       (when improvement
                         [:div.improvement
                          [:div.icon {:style {:font-size (str (/ tile-size 2) "em")
                                              :text-align "center"
                                              :pointer-events "none"
                                              :line-height (str (/ tile-size 2) "em")}}
                           (let [blueprint (blueprints/blueprints (:improvement/type improvement))]
                             (:blueprint/icon blueprint))]
                          [:div.offers
                           {:tw "absolute bottom-0 left-0 right-0 flex justify-between"
                            :style {:font-size "0.3em"}}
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
                                (:offer/utilization offer)]]])]])])]))]))
          [citizens-layer island]]]]))])

(defn page-wrapper
  [sidebar]
  [:div {:tw "flex w-screen h-screen"}
   [map-view]
   [:div {:tw "p-2 overflow-auto"}
    sidebar]])
