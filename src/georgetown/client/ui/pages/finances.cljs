(ns georgetown.client.ui.pages.finances
  (:require
    [bloom.commons.pages :as pages]
    [com.rpl.specter :as x]
    [georgetown.client.state :as state]
    [georgetown.client.ui.cashflow :as cashflow]
    [georgetown.client.ui.common :as ui]
    [georgetown.client.ui.dataviz :as dataviz]
    [georgetown.client.ui.map :as map]
    [georgetown.client.ui.table :as table]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.time :as time]))

(defn cashflow-graph []
  [:div {:tw "flex justify-end p-4"}
   [dataviz/plus-minus-sparkline
    ;; per-tick cashflows, summed into per-day bars
    (->> @state/private-stats-history
         (x/select [x/ALL :stats.private/net-cashflow])
         (partition time/ticks-per-day)
         (map (fn [day-values]
                (->> day-values
                     (reduce +)))))]])

(defn offer-cell
  [offer]
  (when offer
    [:div {:tw "flex items-center gap-1 justify-end"}
     (:offerable/icon (blueprints/offerables (:offer/type offer)))
     ;; one pie per tick, oldest first
     (doall
       (for [[tick-index utilization] (->> (:offer/tick-utilizations offer)
                                           reverse
                                           (map-indexed vector))]
         ^{:key tick-index}
         [ui/pie {:tw "w-1em h-1em"
                  :bg-color "#ddd"
                  :fg-color "green"}
          utilization]))
     [:span {:tw "grow"}
      (ui/format (:offer/net-amount offer) 2)]]))

(defn lot-link
  [lot content]
  [:a {:href (pages/path-for [:page/lot {:island-id @state/island-id
                                         :lot-id (:lot/id lot)}])}
   content])

(defn cashflow-lines []
  (let [actor-id (:actor/id @state/actor)
        improvement-id->offers (cashflow/improvement-id->offers)
        lot-lines (for [lot (->> @state/island
                                 :island/lots)
                        :let [deed (:lot/deed lot)]
                        :when (= (:actor/id (:actor/_deeds deed))
                                 actor-id)]
                    (merge {:type ::lot
                            :id (:lot/id lot)
                            :label (str (:lot/x lot) "," (:lot/y lot))}
                           (cashflow/lot-cashflow-line lot improvement-id->offers)))
        debt-lines (->> @state/actor
                        :actor/loans
                        (map (fn [loan]
                               {:type ::loan
                                :id (:loan/id loan)
                                :label "loan"
                                ;; already per-day (charged once, on the night tick)
                                :total (- (:loan/daily-payment-amount loan))})))]
    (concat lot-lines
            debt-lines)))

(defn equalization-total []
  ;; stabilization payment is per-tick; show per-day
  (cashflow/per-day-total
    (->> @state/private-stats-history
         (take time/ticks-per-day)
         (map :stats.private/stabilization-payment))))

(defn pre-equalization-total
  [lines]
  (->> lines
       (map :total)
       (reduce +)))

(defn cashflow-table []
  [table/sortable-table
   {:table/caption "amounts per day"
    :table/rows (cashflow-lines)
    :table/row-key :id
    :table/footer-row-attributes (fn [footer-index]
                                   ;; eq row is the middle footer row
                                   (if (= 1 footer-index)
                                     {}
                                     {:tw "font-bold"}))
    :table/columns
    [{:column/key :column/lot
      :column/label "Lot"
      :column/value :label
      :column/render (fn [{:keys [type lot label]}]
                       (case type
                         ::lot
                         [lot-link lot label]
                         ::loan
                         [:a {:href (pages/path-for [:page/bank {:island-id @state/island-id}])}
                          label]))
      :column/footers [(fn [_]
                         "Totals")
                       (fn [_]
                         [ui/label-with-info
                          "eq"
                          "to stabilize the economy and discourage cash hoarding, the government may charge a demurrage fee on cash balances, or provide interest"])
                       (fn [_]
                         "Net Income")]}
     {:column/key :column/improvement
      :column/value (fn [line]
                      (str (:improvement/type (:improvement line))))
      :column/render (fn [{:keys [type lot improvement]}]
                       (when (= ::lot type)
                         [lot-link lot (:blueprint/icon (blueprints/blueprints (:improvement/type improvement)))]))}
     {:column/key :column/taxes
      :column/label "Taxes"
      :column/alignment :alignment/right
      :column/value :deed-rate
      :column/render (fn [line]
                       (ui/format (:deed-rate line) 2))
      :column/footers [(fn [lines]
                         (ui/format (->> lines
                                         (map :deed-rate)
                                         (reduce +))
                                    2))]}
     {:column/key :column/expenses
      :column/label "Expenses"
      :column/alignment :alignment/right
      :column/value (fn [line]
                      (:offer/net-amount (:expense-offer line)))
      :column/render (fn [line]
                       [offer-cell (:expense-offer line)])
      :column/footers [(fn [lines]
                         (ui/format (->> lines
                                         (map :expense-offer)
                                         (map :offer/net-amount)
                                         (reduce +))
                                    2))]}
     {:column/key :column/revenues
      :column/label "Revenues"
      :column/alignment :alignment/right
      :column/value (fn [line]
                      (:offer/net-amount (:revenue-offer line)))
      :column/render (fn [line]
                       [offer-cell (:revenue-offer line)])
      :column/footers [(fn [lines]
                         (ui/format (->> lines
                                         (map :revenue-offer)
                                         (map :offer/net-amount)
                                         (reduce +))
                                    2))]}
     {:column/key :column/income
      :column/label "Income"
      :column/alignment :alignment/right
      :column/value :total
      :column/render (fn [line]
                       [cashflow/amount (:total line)])
      :column/footers [(fn [lines]
                         [cashflow/amount (pre-equalization-total lines)])
                       (fn [_]
                         [cashflow/amount (equalization-total)])
                       (fn [lines]
                         [cashflow/amount (+ (pre-equalization-total lines)
                                             (equalization-total))])]}]}])

(defn financial-report-view []
  [:section
   [:h1 "Financial Report"]
   (if (nil? @state/user)
     [ui/login-button]
     [:div
      [cashflow-graph]
      [cashflow-table]])])

(defn page []
  [map/page-wrapper
   [financial-report-view]])

(pages/register-page!
  {:page/id :page/finances
   :page/view #'page
   :page/path "/island/:island-id/finances"
   :page/parameters {:island-id :uuid}
   :page/on-enter! (fn [[_ {:keys [island-id]}]]
                     (state/set-island-id! island-id))})
