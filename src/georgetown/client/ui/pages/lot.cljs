(ns georgetown.client.ui.pages.lot
  (:require
    [reagent.core :as r]
    [bloom.commons.debounce :as debounce]
    [bloom.commons.pages :as pages]
    [georgetown.client.productivity :as productivity]
    [georgetown.client.state :as state]
    [georgetown.client.ui.cashflow :as cashflow]
    [georgetown.client.ui.common :as ui]
    [georgetown.client.ui.dataviz :as dataviz]
    [georgetown.client.ui.events :as events]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.production :as production]
    [georgetown.sim.time :as time]
    [georgetown.sim.types :as types]))

(defn block [{:keys [label]} & content]
  [:div {:tw "border-1 relative"}
   [:h1 {:tw "bg-black text-white px-1"} label]
   (into [:div {:tw "p-1"}]
         content)])

(def direction-labels
  {:effect.direction/from-citizen "citizen−"
   :effect.direction/to-citizen "citizen+"
   :effect.direction/from-actor "you−"
   :effect.direction/to-actor "you+"
   :effect.direction/from-self "stock−"
   :effect.direction/to-self "stock+"})

(defn effect-view
  [offer [direction target _ :as effect]]
  (let [amount (blueprints/resolve-effect-amount offer effect)]
    [:div {:tw "flex items-center gap-0.5 bg-gray-100 rounded px-1 text-xs whitespace-nowrap"}
     [:span {:tw "text-gray-500"} (direction-labels direction)]
     [:span (or amount "?")]
     (if (contains? types/resources target)
       [ui/resource-icon target]
       [:span {:title (:citizen-attribute/label (blueprints/citizen-attributes target))}
        (:citizen-attribute/icon (blueprints/citizen-attributes target))])]))

(defn offerable-effects-view
  [offer offerable]
  [:div {:tw "flex gap-1 flex-wrap"}
   (for [effect (:offerable/effects offerable)]
     ^{:key (hash effect)}
     [effect-view offer effect])])

(defn percent [value]
  (str (Math/round (* 100 value)) "%"))

(defn breakdown-row
  [{:keys [label value times? total?]}]
  [:tr {:tw (when total? "font-bold border-t-1")}
   [:td {:tw "pr-2"} label]
   [:td {:tw "text-right tabular-nums"} value]
   [:td {:tw "pl-1 text-gray-500"} (when times? "×")]])

(defn output-breakdown-popup-view
  [{:keys [worker-count skill factor factors outputs net-productivity]}]
  [:div {:tw "hidden group-hover:block absolute pointer-events-none z-10 top-full right-0 w-16rem bg-white border-1 p-1 shadow-md text-xs"}
   [:table {:tw "w-full"}
    [:tbody
     [breakdown-row {:label "Avg Worker Productivity"
                     :value (if skill
                              (percent skill)
                              "–")
                     :times? true}]
     (for [[factor-id value] factors
           :when (not= :factor/skill factor-id)]
       ^{:key factor-id}
       [breakdown-row {:label (production/factor-labels factor-id)
                       :value (percent value)
                       :times? true}])
     [breakdown-row {:label "Productivity"
                     :value (percent factor)
                     :times? true
                     :total? true}]
     [breakdown-row {:label "Worker Count"
                     :value worker-count
                     :times? true}]
     (for [{:output/keys [resource base-amount amount]} outputs]
       ^{:key resource}
       [:<>
        [breakdown-row {:label "Max Yield per Worker"
                        :value [ui/resource-amount base-amount 0 resource]}]
        [breakdown-row {:label "Yield"
                        :value [ui/resource-amount (* worker-count amount) 1 resource]
                        :total? true}]])
     [breakdown-row {:label "Net Productivity (Yield / Max)"
                     :value (percent net-productivity)
                     :total? true}]]]])

(defn productivity-view
  [{:keys [lot offer offerable]}]
  (let [params (productivity/offer-production-params {:island @state/island
                                                       :lot lot
                                                       :offer offer
                                                       :offerable offerable})
        {:production/keys [factor factors outputs]} (production/output-breakdown params)
        worker-count (count (:citizen/_offer offer))
        capacity (or (:offerable/capacity offerable) 1)
        net-productivity (productivity/net-productivity {:factor factor
                                                         :worker-count worker-count
                                                         :capacity capacity})]
    (when (seq outputs)
      [:div.productivity {:tw "group relative flex items-center gap-1"}
       (for [{:output/keys [resource base-amount amount]} outputs]
         ^{:key resource}
         [:div {:tw "flex items-center gap-1"}
          [:span {:tw "tabular-nums"}
           (ui/format (* worker-count amount) 1)
           " / "]
          [ui/resource-amount (* capacity base-amount) 0 resource]
          [ui/pie {:tw "w-0.6rem h-0.6rem"
                   :bg-color "#ddd"
                   :fg-color "green"}
           (min net-productivity 1.0)]
          (when offer
            [dataviz/multi-sparkline (cashflow/offer-active-tick-yields offer resource)])])
       [output-breakdown-popup-view {:worker-count worker-count
                                     :skill (:production/skill params)
                                     :factor factor
                                     :factors factors
                                     :outputs outputs
                                     :net-productivity net-productivity}]])))

(defn monthly-sparkline-view
  [monthly]
  ;; multi-sparkline draws the first value on the right
  [dataviz/multi-sparkline (reverse monthly)])

(defn environment-potential-rows [{:keys [lot label offerable-id]}]
  (let [island @state/island
        offerable (blueprints/offerables offerable-id)
        site (production/island-lot-site island lot)
        params {:production/offerable offerable
                :production/site site
                :production/day (production/current-day island)}
        monthly (production/monthly-environment-factors offerable site)]
    (when (blueprints/placeable? (:blueprint/id (blueprints/offerable-id->blueprint offerable-id))
                                 lot)
      [:<>
       [:tr
        [:td (str label " now")]
        [:td (percent (production/output-factor params))]]
       [:tr
        [:td (str label " (year)")]
        [:td (percent (productivity/mean monthly))]]
       [:tr
        [:td (str label " Jan–Dec")]
        [:td [monthly-sparkline-view monthly]]]])))

(defn citizens-view
  [citizens]
  (when (seq citizens)
    [:div.citizens {:tw "flex flex-wrap gap-x-1 text-xs"}
     (for [citizen (sort-by ui/citizen-display-name citizens)]
       ^{:key (:citizen/id citizen)}
       [events/citizen-view {:citizen-id (:citizen/id citizen)
                             :citizen-name (:citizen/name citizen)}])]))

(defn offer-citizens-view
  [offer]
  [citizens-view (:citizen/_offer offer)])

(defn offerable-label-view
  [offerable]
  [:div.offer-type {:tw "grow flex items-center gap-1"}
   [:span
    (:offerable/icon offerable) " "
    (:offerable/label offerable)]
   [ui/shift-indicator (:offerable/time-shifts offerable)]])

(defn improvement-offer-citizens
  [improvement-id offer-type]
  (->> @state/island
       :island/citizens
       (filter (fn [citizen]
                 (let [offer (:citizen/offer citizen)]
                   (and (= offer-type (:offer/type offer))
                        (= improvement-id
                           (:improvement/id (:improvement/_offers offer)))))))))

(defn wild-stock-view
  [{:keys [lot improvement]}]
  (let [island @state/island
        improvement-type (:improvement/type improvement)
        environment-type (blueprints/improvement-environment improvement-type)
        site (production/island-lot-site island lot)
        capacity (environment/seasonal-wild-stock-capacity environment-type site (production/current-day island))]
    [:div.stocks {:tw "flex gap-1 items-center"}
     [:span {:tw "text-xs text-gray-500"} "Stock:"]
     (for [resource (blueprints/regrowing-stock-resources improvement-type)
           :let [amount (->> (:improvement/stocks improvement)
                             (some (fn [stock]
                                     (when (= resource (:stock/resource stock))
                                       (:stock/amount stock)))))]]
       ^{:key resource}
       [:div {:tw "flex items-center gap-1 bg-gray-100 rounded px-1"}
        [ui/resource-amount (or amount 0) 1 resource]
        ;; the stock moves toward today's seasonal capacity
        [:span {:tw "text-xs text-gray-500"
                :title "today's seasonal capacity"}
         "→ " (ui/format capacity 0)]
        [:span {:tw "text-xs text-gray-500"
                :title "seasonal capacity at the best time of year"}
         "(peak " (ui/format (environment/wild-stock-capacity environment-type site) 0) ")"]
        [dataviz/multi-sparkline (cashflow/improvement-tick-stock-amounts (:improvement/id improvement) resource)]])]))

(def site-status-labels
  {:improvement.status/construction "Under construction"
   :improvement.status/demolition "Being demolished"})

(defn site-progress-view
  [improvement]
  (let [status (construction/improvement-status improvement)]
    (when (construction/site-status? status)
      (let [target (construction/improvement-work-target improvement)
            progress (or (:improvement/progress improvement) 0)]
        [:div {:tw "space-y-1"}
         [:div {:tw "flex justify-between gap-2 text-sm"}
          [:span (site-status-labels status)]
          [:span {:tw "tabular-nums"}
           (ui/format progress 0) " / " (ui/format target 0) " "
           [ui/resource-icon :resource/work]]]
         [ui/progress-bar {:fraction (construction/progress-fraction improvement)
                           :color (if (= :improvement.status/demolition status)
                                    "#b91c1c"
                                    "#d97706")}]]))))

(defn stock-amount
  [improvement resource]
  (or (->> (:improvement/stocks improvement)
           (some (fn [stock]
                   (when (= resource (:stock/resource stock))
                     (:stock/amount stock)))))
      0))

(defn construction-stocks-view
  [improvement]
  (let [improvement-type (:improvement/type improvement)
        still-needed (construction/materials-still-needed improvement-type (or (:improvement/progress improvement) 0))]
    [:div.stocks {:tw "flex gap-1 items-center flex-wrap"}
     [:span {:tw "text-xs text-gray-500"
             :title "on site / still to use"}
      "Materials:"]
     (for [[resource needed] (sort still-needed)]
       ^{:key resource}
       [:div {:tw "flex items-center gap-1 bg-gray-100 rounded px-1"}
        [ui/resource-amount-of-max (stock-amount improvement resource) needed 0 resource]])
     [:div {:tw "flex items-center gap-1 bg-gray-100 rounded px-1"
            :title "work done, waiting for materials"}
      [ui/resource-amount (stock-amount improvement :resource/work) 1 :resource/work]]]))

(defn demolition-stocks-view
  [improvement]
  (let [pending (:improvement/salvage improvement)
        waiting (->> (:improvement/stocks improvement)
                     (filter (fn [stock]
                               (and (contains? types/material-resources (:stock/resource stock))
                                    (pos? (:stock/amount stock))))))]
    [:div {:tw "space-y-1"}
     (when (seq pending)
       [:div.stocks {:tw "flex gap-1 items-center flex-wrap"}
        [:span {:tw "text-xs text-gray-500"} "Salvage when done:"]
        (for [[resource amount] (sort pending)]
          ^{:key resource}
          [:div {:tw "bg-gray-100 rounded px-1"}
           [ui/resource-amount amount 0 resource]])])
     (when (seq waiting)
       [:div.stocks {:tw "flex gap-1 items-center flex-wrap"}
        [:span {:tw "text-xs text-gray-500"
                :title "moved out to your storage and construction sites"}
         "Salvage waiting:"]
        (for [stock (sort-by :stock/resource waiting)]
          ^{:key (:stock/resource stock)}
          [:div {:tw "bg-gray-100 rounded px-1"}
           [ui/resource-amount (:stock/amount stock) 0 (:stock/resource stock)]])])
     (when (or (seq pending)
               (seq waiting))
       [ui/button {:title "Discard the salvage, eg. when you have nowhere to store it"
                   :on-click (fn []
                               (state/exec!
                                 :command/abandon-salvage!
                                 {:improvement-id (:improvement/id improvement)}))}
        "Abandon resources"])]))

(defn public-improvement-view
  [{:keys [lot improvement]}]
  (let [blueprint (blueprints/blueprints (:improvement/type improvement))]
    [block {:label "Improvement"}
     [:div
      (:blueprint/icon blueprint) " " (:blueprint/label blueprint)]
     [site-progress-view improvement]
     (when (contains? blueprints/regrowing-improvement-types (:improvement/type improvement))
       [wild-stock-view {:lot lot
                         :improvement improvement}])
     (for [offerable (blueprints/status-offerables (:improvement/type improvement)
                                                   (construction/improvement-status improvement))]
       ^{:key (:offerable/id offerable)}
       [:div {:tw "border-1 p-1 space-y-1"}
        [offerable-label-view offerable]
        [citizens-view (improvement-offer-citizens (:improvement/id improvement)
                                                   (:offerable/id offerable))]])]))

(defn offer-amount-view
  [{:keys [offer-amount improvement-id offerable-id]}]
  [:div.offer-amount
   [:input {:type "number"
            :tw "border p-1 w-18 -m-1 bg-yellow-100 rounded text-right tabular-nums"
            :name "offer-amount"
            :min 0
            :default-value offer-amount
            :step 1
            :on-change (debounce/debounce
                         (fn [e]
                           (state/exec!
                             :command/set-offer!
                             {:improvement-id improvement-id
                              :offer-type offerable-id
                              :offer-amount (js/parseInt (.. e -target -value))}))
                         250)}]])

(defn deed-rate-view
  [{:keys [deed locked?]}]
  (r/with-let [on-change (debounce/debounce
                           (fn [e]
                             (state/exec!
                               :command/change-rate!
                               {:deed-id (:deed/id deed)
                                :rate (js/parseInt (.. e -target -value))}))
                           250)]
    [:div {:tw "border-1 p-1"}
     [ui/label-with-info
      "Land Tax Rate"
      "Self assessed land tax rate, paid per day. Another actor may acquire your lot by paying a higher rate. Rate can only be decreased after 1 year."]
     [:div {:tw "flex items-center gap-1 bg-gray-200 rounded p-2"}
      [:input {:type "number"
               :tw "border p-1 bg-yellow-100 rounded text-right max-w-5em"
               :name "rate"
               :min (if locked? (:deed/rate deed) 0)
               :default-value (:deed/rate deed)
               :on-change on-change
               :step 1}]
      [ui/resource-icons [:resource/money :resource/time]]]]))

(defn abandon-button-view
  [{:keys [deed locked?]}]
  [ui/button {:disabled locked?
              :on-click (fn []
                          (state/exec!
                            :command/abandon!
                            {:deed-id (:deed/id deed)}))}
   "Abandon"])

(defn deed-actions-view
  [{:keys [deed has-improvement?]}]
  (r/with-let [now (state/subscribe [:PUBLIC :island/epoch])
               changed-at (state/subscribe [:PRIVATE :actor/deeds
                                            :ALL
                                            (fn [{:deed/keys [id]}]
                                              (= id (:deed/id deed)))
                                            :deed/rate-changed-at])]
    (let [{:keys [locked? days-remaining]} (time/deed-rate-lock @changed-at @now)]
      [:div
       (when locked?
         [:div {:tw "text-xs"}
          (str "Cannot abandon or set rate below " (:deed/rate deed) " for "
               days-remaining " more days")])
       [deed-rate-view {:deed deed
                        :locked? locked?}]
       (when (not has-improvement?)
         [abandon-button-view {:deed deed
                               :locked? locked?}])])))

(defn blueprint-info-view
  [blueprint]
  [:div {:tw "hidden group-hover:block absolute pointer-events-none z-10 top-full left-0 w-14rem bg-white border-1 p-1 space-y-1 shadow-md"}
   [:div {:tw "text-xs"} (:blueprint/description blueprint)]
   (for [offerable (:blueprint/offerables blueprint)]
     ^{:key (:offerable/id offerable)}
     [:div {:tw "flex gap-1 items-center flex-wrap"}
      [:span {:tw "text-xs"}
       (:offerable/icon offerable) " "
       (:offerable/label offerable)]
      [offerable-effects-view nil offerable]])])

(defn construction-cost-view
  [blueprint]
  (let [price (:blueprint/price blueprint)
        {:construction/keys [work materials]} (:blueprint/construction blueprint)]
    [:div {:tw "flex flex-wrap justify-center gap-x-1 text-xs"}
     (when (and price (pos? price))
       [ui/resource-amount price 0 :resource/money])
     (for [[resource amount] (sort materials)]
       ^{:key resource}
       [ui/resource-amount amount 0 resource])
     (when work
       [ui/resource-amount work 0 :resource/work])]))

(defn build-option-view
  [{:keys [lot blueprint]}]
  [:div {:tw "group relative bg-gray-200 rounded p-1 flex flex-col items-center gap-1"}
   [:div {:tw "flex items-center gap-1 whitespace-nowrap"}
    [:span {:tw "text-xl"} (:blueprint/icon blueprint)]
    [:span {:tw "text-sm"} (:blueprint/label blueprint)]]
   [construction-cost-view blueprint]
   [ui/button {:disabled (< @state/money-balance (or (:blueprint/price blueprint) 0))
               :on-click (fn []
                           (state/exec!
                             :command/build!
                             {:lot-id (:lot/id lot)
                              :improvement-type (:blueprint/id blueprint)}))}
    "Build"]
   [blueprint-info-view blueprint]])

(defn build-options-view
  [lot]
  (let [category->blueprints (->> blueprints/blueprints
                                  vals
                                  (filter :blueprint/user-buildable?)
                                  (filter (fn [blueprint]
                                            (blueprints/placeable? (:blueprint/id blueprint) lot)))
                                  (group-by :blueprint/category))]
    (if (seq category->blueprints)
      [:div {:tw "space-y-2"}
       (for [{:category/keys [id label]} blueprints/categories
             :let [category-blueprints (category->blueprints id)]
             :when (seq category-blueprints)]
         ^{:key id}
         [:div {:tw "space-y-1"}
          [:h2 {:tw "text-xs uppercase text-gray-500"} label]
          [:div {:tw "flex flex-wrap gap-1 items-start"}
           (for [blueprint (sort-by :blueprint/label category-blueprints)]
             ^{:key (:blueprint/id blueprint)}
             [build-option-view {:lot lot
                                 :blueprint blueprint}])]])]
      [:div {:tw "text-sm text-gray-500"}
       "Nothing can be built here"])))

(defn lot-income-view
  [lot]
  (let [line (cashflow/lot-cashflow-line lot (cashflow/improvement-id->offers))]
    [:table {:tw "text-sm"}
     [:caption {:tw "text-xs text-gray-500 text-left"} "per day"]
     [:tbody
      (doall
        (for [[label value] [["Taxes" (:deed-rate line)]
                             ["Expenses" (- (or (:offer/net-amount (:expense-offer line)) 0))]
                             ["Revenues" (or (:offer/net-amount (:revenue-offer line)) 0)]]]
          ^{:key label}
          [:tr
           [:td {:tw "pr-2"} label]
           [:td {:tw "text-right tabular-nums"}
            (ui/format value 2)]]))
      [:tr {:tw "font-bold"}
       [:td {:tw "pr-2"} "Income"]
       [:td {:tw "text-right tabular-nums"}
        [cashflow/amount (:total line)]]]]]))

(defn sidebar
  [lot-id]
  (let [lot (->> @state/island
                 :island/lots
                 (filter (fn [lot]
                           (= lot-id (:lot/id lot))))
                 first)]
    (when lot
      (let [deed (:lot/deed lot)
            improvement (:lot/improvement lot)
            logged-in? @state/user
            actor? @state/actor
            owner? (and
                     logged-in?
                     actor?
                     (= (:actor/id (:actor/_deeds deed))
                        (:actor/id @state/actor)))]
        ^{:key lot-id}
        [:div
         [:div "Lot " (:lot/x lot) "," (:lot/y lot)
          [:table
           [:tbody
            [:tr
             [:td "Elevation"]
             [:td (ui/format (:lot/elevation lot) 2)]]
            [:tr
             [:td "Moisture"]
             [:td (ui/format (:lot/moisture lot) 2)]]
            [environment-potential-rows {:lot lot
                                         :label "Crops"
                                         :offerable-id :offer/farm.job}]
            [environment-potential-rows {:lot lot
                                         :label "Fishing"
                                         :offerable-id :offer/fishing-boats.job}]
            [environment-potential-rows {:lot lot
                                         :label "Stone"
                                         :offerable-id :offer/quarry.job}]
            [environment-potential-rows {:lot lot
                                         :label "Wood"
                                         :offerable-id :offer/lumber-camp.job}]
            [environment-potential-rows {:lot lot
                                         :label "Ore"
                                         :offerable-id :offer/mine.job}]]]]
         [block {:label "Deed"}
          (if deed
            [:div {:tw "bg-#c4ad97 text-#592510"}
             [:div.owner
              "Owned by: "
              [events/actor-view {:actor-id (:actor/id (:actor/_deeds deed))}]]
             [:div.rate
              "Rate:" (:deed/rate deed)]]
            [:div "Unowned"])
          [block {:label "Actions"}
           (cond
             owner?
             [deed-actions-view {:deed deed
                                 :has-improvement? (boolean improvement)}]
             actor?
             [:div {:tw "border-1 p-1"}
              [ui/button {:on-click
                          (fn []
                            (state/exec!
                              :command/buy-lot!
                              {:lot-id (:lot/id lot)}))}
               "Purchase"
               "("
               [ui/resource-amount
                (or (some-> (:deed/rate deed) inc)
                    0)
                0
                (list
                  :resource/money
                  :resource/time)]
               ")"]]
             logged-in?
             [ui/join-island-button @state/island-id]
             :else
             [ui/login-button])]]
         (cond
           (and (not owner?) improvement)
           [public-improvement-view {:lot lot
                                     :improvement improvement}]
           owner?
           [block {:label "Improvement"}
            (if (nil? improvement)
              [block {:label "Build..."}
               [build-options-view lot]]
              (let [blueprint (blueprints/blueprints (:improvement/type improvement))
                    owned-improvement (or (->> @state/improvements
                                               (filter (fn [other-improvement]
                                                         (= (:improvement/id other-improvement)
                                                            (:improvement/id improvement))))
                                               first)
                                          improvement)
                    owned-improvement (assoc owned-improvement :improvement/type (:improvement/type improvement))
                    status (construction/improvement-status owned-improvement)]
                [:div
                 [:div
                  (:blueprint/icon blueprint) " " (:blueprint/label blueprint)]
                 [site-progress-view owned-improvement]
                 (case status
                   :improvement.status/construction
                   [construction-stocks-view owned-improvement]

                   :improvement.status/demolition
                   [demolition-stocks-view owned-improvement]

                   (when (seq (:blueprint/stocks blueprint))
                     [:div.stocks {:tw "flex gap-1 items-center"}
                      [:span {:tw "text-xs text-gray-500"} "Stock:"]
                      (for [blueprint-stock (:blueprint/stocks blueprint)
                            :let [resource (:stock/resource blueprint-stock)
                                  amount (stock-amount owned-improvement resource)]]
                        ^{:key resource}
                        [:div {:tw "flex items-center gap-1 bg-gray-100 rounded px-1"}
                         (if-let [capacity (:stock/capacity blueprint-stock)]
                           [ui/resource-amount-of-max amount capacity 1 resource]
                           [ui/resource-amount amount 1 resource])
                         [dataviz/multi-sparkline (cashflow/improvement-tick-stock-amounts (:improvement/id improvement) resource)]])]))

                 [:div.action
                  (doall
                    (for [offerable (blueprints/status-offerables (:improvement/type improvement) status)
                          :let [offer (->> @state/offers
                                           (filter
                                             (fn [offer]
                                               (and
                                                 (= (:improvement/id (:improvement/_offers offer))
                                                    (:improvement/id improvement))
                                                 (= (:offer/type offer)
                                                    (:offerable/id offerable)))))
                                           first)]]
                      ^{:key (:offerable/id offerable)}
                      [:div {:tw "border-1 p-1 space-y-1"}
                       [:div.header {:tw "flex items-center"}
                        [offerable-label-view offerable]
                        (let [utilization (or (:offer/utilization offer) 0)]
                          [:div.utilization {:tw "flex items-center gap-1"
                                             :title (str (Math/round (* utilization 100)) "%")}
                           (when (productivity/job-offerable? offerable)
                             [:span {:title "workers"} "👷"])
                           (when-let [capacity (:offerable/capacity offerable)]
                             [:span (Math/round (* utilization capacity)) " / " capacity])
                           [ui/pie {:tw "w-0.6rem h-0.6rem"
                                    :bg-color "#ddd"
                                    :fg-color "green"}
                            utilization]
                           (when offer
                             [dataviz/multi-sparkline
                              (let [utilizations (cashflow/offer-active-tick-utilizations offer)]
                                (if-let [capacity (:offerable/capacity offerable)]
                                  (map (fn [u] (* u capacity)) utilizations)
                                  utilizations))])])
                        (when (productivity/job-offerable? offerable)
                          [:div {:tw "ml-2 flex items-center gap-2"}
                           [:span {:tw "text-gray-500"} "→"]
                           [productivity-view {:lot lot
                                               :offer offer
                                               :offerable offerable}]])]
                       (doall
                         (for [offerable-var (:offerable/var offerable)]
                           ^{:key (:var/id offerable-var)}
                           [:div {:tw "flex items-center gap-1 bg-gray-200 rounded p-2"}
                            [:span (:var/label offerable-var)]
                            [offer-amount-view
                             {:offer-amount (:offer/amount offer)
                              :offerable-id (:offerable/id offerable)
                              :improvement-id (:improvement/id improvement)}]
                            (let [[_ money-resource per-resource] (:var/unit offerable-var)]
                              [ui/resource-icons [money-resource per-resource]])]))
                       [offerable-effects-view offer offerable]
                       [offer-citizens-view offer]]))

                  [lot-income-view lot]

                  (when (not= :improvement.status/demolition status)
                    [ui/button {:title (if (construction/instant? (:improvement/type improvement))
                                         "Removes it at once"
                                         "Needs demolition work; gives back half the materials used, and all unused materials")
                                :on-click
                                (fn []
                                  (state/exec!
                                    :command/demolish!
                                    {:improvement-id (:improvement/id improvement)}))}
                     "Demolish"])]]))])]))))

(defn page
  [[_ {:keys [lot-id]}]]
  [sidebar lot-id])

(pages/register-page!
  {:page/id :page/lot
   :page/view #'page
   :page/path "/island/:island-id/lot/:lot-id"
   :page/parameters {:island-id :uuid
                     :lot-id :uuid}
   :page/on-enter! (fn [[_ {:keys [island-id]}]]
                     (state/set-island-id! island-id))})

