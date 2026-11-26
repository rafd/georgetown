(ns georgetown.client.ui.pages.gazette
  (:require
    [bloom.commons.pages :as pages]
    [com.rpl.specter :as x]
    [georgetown.client.state :as state]
    [georgetown.sim.types :as types]
    [georgetown.client.ui.dataviz :as dataviz]
    [georgetown.client.ui.map :as map]
    [georgetown.client.ui.common :as ui]
    [reagent.core :as r]))

(defn x-stats [path]
  (x/select path @state/public-stats-history))

(def kv-row-tw "flex justify-between items-center gap-2")

(defonce baseline (r/atom :dynamic))

(defn baseline-toggle []
  [:div {:tw "flex text-xs"}
   (doall
     (for [[value label] [[:zero "from zero"] [:dynamic "fit"]]]
       ^{:key value}
       [:button {:tw (if (= value @baseline)
                       "px-1 bg-gray-500 text-white"
                       "px-1 bg-gray-200")
                 :on-click (fn [] (reset! baseline value))}
        label]))])

(defn sparkline-label [text]
  [:span {:tw "text-xs"} text])

(defn food-row [stats]
  (let [{:keys [production demand available-supply clearing-price consumption]}
        (get-in stats [:sim.out/resources :resource/food])
        food-stats (fn [stat]
                     (x-stats [x/ALL :sim.out/resources :resource/food stat]))]
    [:tr
     [:td {:tw "align-top"} (:resource/label (types/resources :resource/food))]
     [:td {:tw "text-right tabular-nums align-top"}
      [:div {:tw kv-row-tw}
       [ui/label-with-info
        "production"
        "food produced this shift"]
       [ui/resource-amount production 0 :resource/food]]
      [:div {:tw kv-row-tw}
       [ui/label-with-info
        "oligarch stock"
        "total food held by oligarchs"]
       [ui/resource-amount (:sim.out/oligarch-food stats) 0 :resource/food]]
      [:div {:tw kv-row-tw}
       [ui/label-with-info
        "market demand"
        "food citizens want to buy"]
       [ui/resource-amount demand 0 :resource/food]]
      [:div {:tw kv-row-tw}
       [ui/label-with-info
        "market supply"
        "food offered for sale"]
       [ui/resource-amount available-supply 0 :resource/food]]
      [:div {:tw kv-row-tw}
       [:span "market price"]
       [ui/resource-amount clearing-price 2 :resource/money :resource/food]]
      [:div {:tw kv-row-tw}
       [ui/label-with-info
        "citizen stock"
        "total food held by citizens"]
       [ui/resource-amount (:sim.out/total-citizen-food stats) 0 :resource/food]]
      [:div {:tw kv-row-tw}
       [ui/label-with-info
        "consumption"
        "food eaten this shift"]
       [ui/resource-amount consumption 0 :resource/food]]
      [:div {:tw kv-row-tw}
       [:span "hungry"]
       [ui/resource-amount (:sim.out/hungry-count stats) 0 :resource/citizen]]
      [:div {:tw kv-row-tw}
       [ui/label-with-info
        "total stock"
        "total food held by actors and citizens"]
       [ui/resource-amount (:sim.out/total-food stats) 0 :resource/food]]]
     [:td
      [sparkline-label "production"]
      [dataviz/multi-sparkline {:baseline @baseline} (food-stats :production)]
      [sparkline-label "oligarch stock"]
      [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/oligarch-food])]
      [sparkline-label "market demand, supply"]
      [dataviz/multi-sparkline
       {:baseline @baseline}
       (food-stats :available-supply)
       (food-stats :demand)]
      [sparkline-label "market price"]
      [dataviz/multi-sparkline {:baseline @baseline} (food-stats :clearing-price)]
      [sparkline-label "citizen stock"]
      [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/total-citizen-food])]
      [sparkline-label "consumption"]
      [dataviz/multi-sparkline {:baseline @baseline} (food-stats :consumption)]
      [sparkline-label "hungry"]
      [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/hungry-count])]
      [sparkline-label "total stock"]
      [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/total-food])]]]))

(defn shelter-row [stats]
  (let [{:keys [demand available-supply supply clearing-price cost]}
        (get-in stats [:sim.out/resources :resource/shelter])]
    [:tr
     [:td {:tw "align-top"} (:resource/label (types/resources :resource/shelter))]
     [:td {:tw "text-right tabular-nums align-top"}
      [:div {:tw kv-row-tw}
       [:span "unhoused"]
       [ui/resource-amount (:sim.out/unhoused-count stats) 0 :resource/citizen]]
      [:div {:tw kv-row-tw}
       [:span "available"]
       [ui/resource-amount available-supply 0 :resource/shelter]]
      [:div {:tw kv-row-tw}
       [:span "demand"]
       [ui/resource-amount demand 0 :resource/shelter]]
      [:div {:tw kv-row-tw}
       [:span "supplied"]
       [ui/resource-amount supply 0 :resource/shelter]]
      [:div {:tw kv-row-tw}
       [:span "price"]
       [ui/resource-amount clearing-price 2 :resource/money :resource/shelter]]
      [:div {:tw kv-row-tw}
       [:span "cost"]
       [ui/resource-amount cost 0 :resource/money]]]
     [:td
      [sparkline-label "unhoused"]
      [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/unhoused-count])]
      [sparkline-label "supply, demand"]
      [dataviz/multi-sparkline
       {:baseline @baseline}
       (x-stats [x/ALL :sim.out/resources :resource/shelter :supply])
       (x-stats [x/ALL :sim.out/resources :resource/shelter :available-supply])]
      [sparkline-label "price"]
      [dataviz/multi-sparkline
       {:baseline @baseline}
       (x-stats [x/ALL :sim.out/resources :resource/shelter :clearing-price])]]]))

(defn stats-view
  [island]
  [:section
   [:div {:tw "flex justify-between items-center gap-2"}
    [:h1 "Census and Market Report"]
    [baseline-toggle]]
   (when-let [stats (:island/public-stats island)]
     [:table {:tw "text-sm"
              :style {:border-collapse "separate"
                      :border-spacing "0.5em"}}
      [:tbody
       [:tr
        [:td {:tw "align-top"} "money"]
        [:td {:tw "text-right align-top"}
         [:div {:tw kv-row-tw}
          [:span "total"]
          [ui/resource-amount (:sim.out/net-money-balance stats) 0 :resource/money]]
         [:div {:tw kv-row-tw}
          [:span "oligarchs"]
          [ui/resource-amount (:sim.out/oligarch-money-balance stats) 0 :resource/money]]
         [:div {:tw kv-row-tw}
          [:span "citizen"]
          [ui/resource-amount (:sim.out/total-citizen-savings stats) 0 :resource/money]]
         [:div {:tw kv-row-tw}
          [:span "government"]
          [ui/resource-amount (:sim.out/government-money-balance stats) 0 :resource/money]]
         [:div {:tw kv-row-tw}
          [ui/label-with-info
           "ratio"
           "oligarch cash as a share of total cash"]
          [ui/value (ui/format (:sim.out/cash-ratio-after stats) 3)]]
         [:div {:tw kv-row-tw}
          [ui/label-with-info
           "demurrage"
           "to stabilize the economy and discourage cash hoarding, the government may charge a demurrage fee on cash balances, or provide interest"]
          [ui/value (ui/format (:sim.out/stabilization-rate stats) 4)]]]
        [:td
         [:span {:tw "text-xs"} "total"]
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/net-money-balance])]
         [:span {:tw "text-xs"} "oligarchs"]
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/oligarch-money-balance])]
         [:span {:tw "text-xs"} "citizens"]
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/total-citizen-savings])]
         [:span {:tw "text-xs"} "government"]
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/government-money-balance])]
         [:span {:tw "text-xs"} "ratio"]
         [dataviz/sparkline
          {:y-min 0 :y-max 1 :y-line 0.5 :bar-width 2}
          (x-stats [x/ALL :sim.out/cash-ratio-after])]
         [:span {:tw "text-xs"} "demurrage"]
         [dataviz/sparkline
          {:y-min 0.8 :y-max 1.2 :y-line 1.0 :bar-width 2}
          (x-stats [x/ALL :sim.out/stabilization-rate])]]]]
      [:tbody
       [:tr
        [:td "population"]
        [:td {:tw "text-right"}
         [ui/resource-amount (:sim.out/population stats) 0 :resource/citizen]]
        [:td
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/population])]]]
       [:tr
        [:td {:tw "align-top"} "stress"]
        [:td {:tw "text-right align-top"}
         [:div {:tw kv-row-tw}
          [:span "physical"]
          [ui/value (ui/format (:sim.out/mean-physical-stress stats) 2)]]
         [:div {:tw kv-row-tw}
          [:span "mental"]
          [ui/value (ui/format (:sim.out/mean-mental-stress stats) 2)]]]
        [:td
         [sparkline-label "physical"]
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/mean-physical-stress])]
         [sparkline-label "mental"]
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/mean-mental-stress])]]]
       [:tr
        [:td "joy"]
        [:td {:tw "text-right"}
         [ui/resource-amount (:sim.out/joy stats) 0 :resource/joy]]
        [:td
         [dataviz/multi-sparkline {:baseline @baseline} (x-stats [x/ALL :sim.out/joy])]]]
       [:tr
        [:td {:tw "align-top"} "work"]
        [:td {:tw "text-right align-top"}
         [:div {:tw kv-row-tw}
          [ui/label-with-info
           "seeking"
           "citizens whose savings cover fewer than 30 days of food and shelter"]
          [ui/resource-amount (:sim.out/job-seeker-count stats) 0 :resource/citizen]]
         [:div {:tw kv-row-tw}
          [ui/label-with-info
           "seekers hired"
           "job seekers who got a paid job this shift"]
          [ui/resource-amount (:sim.out/job-seekers-employed-count stats) 0 :resource/citizen]]
         [:div {:tw kv-row-tw}
          [ui/label-with-info
           "openings"
           "paid job slots this shift, limited by employer cash"]
          [ui/resource-amount (:sim.out/job-openings stats) 0 :resource/citizen]]
         [:div {:tw kv-row-tw}
          [:span "filled"]
          [ui/resource-amount (:sim.out/employed-count stats) 0 :resource/citizen]]]
        [:td
         [:span {:tw "text-xs"} "seeking, seekers hired"]
         [dataviz/multi-sparkline
          {:baseline @baseline}
          (x-stats [x/ALL :sim.out/job-seekers-employed-count])
          (x-stats [x/ALL :sim.out/job-seeker-count])]
         [:span {:tw "text-xs"} "openings, filled"]
         [dataviz/multi-sparkline
          {:baseline @baseline}
          (x-stats [x/ALL :sim.out/employed-count])
          (x-stats [x/ALL :sim.out/job-openings])]]]
       [food-row stats]
       [shelter-row stats]]])])

(defn page
  [_]
  [map/page-wrapper
   [stats-view @state/island]])

(pages/register-page!
  {:page/id :page/gazette
   :page/view #'page
   :page/path "/island/:island-id/gazette"
   :page/parameters {:island-id :uuid}
   :page/on-enter! (fn [[_ {:keys [island-id]}]]
                     (state/set-island-id! island-id))})
