(ns georgetown.sim.rules.game.stats
  (:require
    [com.rpl.specter :as x]
    [datascript.core :as d]
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.game.money :as money]
    [georgetown.sim.rules.util.island :as island]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.rules.util.view :as view]))

;; everything the frontend shows per tick, computed from the end-of-tick db;
;; rules with numbers that do not outlive their run store them
;; (:market/stats, :island/stabilization-rate, events)

(defn joy [citizens]
  (->> citizens
       (map (fn [citizen]
              (- 1 (citizen/mean-stress citizen))))
       (reduce + 0.0)))

(defn mean [values]
  (if (seq values)
    (/ (reduce + 0.0 values)
       (count values))
    0))

(defn tagged-count [citizens tag]
  (->> citizens
       (filter (fn [citizen]
                 (contains? (:citizen/tags citizen) tag)))
       count))

(defn event-count [island-db epoch event-type]
  (or (d/q '[:find (count ?event) .
             :in $ ?epoch ?event-type
             :where
             [?event :event/epoch ?epoch]
             [?event :event/type ?event-type]]
           island-db
           epoch
           event-type)
      0))

(defn improvement-food-total [island-db]
  (or (d/q '[:find (sum ?amount) .
             :with ?stock
             :where
             [_ :improvement/stocks ?stock]
             [?stock :stock/resource :resource/food]
             [?stock :stock/amount ?amount]]
           island-db)
      0.0))

(defn actor-type-improvement-food-total
  "Food held by the improvements of actors of this type"
  [island-db actor-type]
  (or (d/q '[:find (sum ?amount) .
             :with ?stock
             :in $ ?actor-type
             :where
             [?actor :actor/type ?actor-type]
             [?actor :actor/deeds ?deed]
             [?lot :lot/deed ?deed]
             [?lot :lot/improvement ?improvement]
             [?improvement :improvement/stocks ?stock]
             [?stock :stock/resource :resource/food]
             [?stock :stock/amount ?amount]]
           island-db
           actor-type)
      0.0))

(defn holder-stock-rows
  [island-db stocks-attr]
  (d/q '[:find ?holder ?resource ?amount
         :with ?stock
         :in $ ?stocks-attr
         :where
         [?holder ?stocks-attr ?stock]
         [?stock :stock/resource ?resource]
         [?stock :stock/amount ?amount]]
       island-db
       stocks-attr))

(defn debt-rows
  [island-db]
  (d/q '[:find ?actor ?amount
         :with ?loan
         :where
         [?actor :actor/loans ?loan]
         [?loan :loan/amount ?amount]]
       island-db))

(defn sector-stocks
  "{resource {sector amount}}, the stocks that :island/flows changes"
  [island-db]
  (->> (concat
         (->> [:citizen/stocks :actor/stocks :improvement/stocks]
              (mapcat (fn [stocks-attr]
                        (->> (holder-stock-rows island-db stocks-attr)
                             (map (fn [[holder resource amount]]
                                    (stocks/flow resource :stock (stocks/sector (d/entity island-db holder) stocks-attr) amount)))))))
         (->> (debt-rows island-db)
              (map (fn [[actor amount]]
                     (stocks/flow :resource/debt :stock (stocks/sector (d/entity island-db actor) :actor/stocks) amount)))))
       (apply stocks/merge-flows {})
       (x/transform [x/MAP-VALS] :stock)))

(defn citizen-stats
  [citizens-by-id]
  (let [citizens (vals citizens-by-id)]
    {:sim.out/population (count citizens)
     :sim.out/hungry-count (tagged-count citizens :citizen.tag/hungry)
     :sim.out/unhoused-count (tagged-count citizens :citizen.tag/unhoused)
     :sim.out/total-citizen-food (->> citizens
                                      (map citizen/food)
                                      (reduce + 0.0))
     :sim.out/mean-physical-stress (mean (map :citizen/physical-stress citizens))
     :sim.out/mean-mental-stress (mean (map :citizen/mental-stress citizens))
     :sim.out/joy (joy citizens)
     :sim.out/citizen-states (->> citizens-by-id
                                  (map (fn [[citizen-id citizen]]
                                         [citizen-id
                                          {:citizen-state/savings (citizen/money citizen)
                                           :citizen-state/food (citizen/food citizen)
                                           :citizen-state/physical-stress (:citizen/physical-stress citizen)
                                           :citizen-state/mental-stress (:citizen/mental-stress citizen)
                                           :citizen-state/tags (:citizen/tags citizen)
                                           :citizen-state/last-activity (get-in citizen [:citizen/offer :offer/type]
                                                                                :activity/idle)
                                           ;; idle citizens keep their lot, but did nothing there
                                           :citizen-state/lot-id (when (:citizen/offer citizen)
                                                                   (get-in citizen [:citizen/lot :lot/id]))}]))
                                  (into {}))}))

(defn money-stats
  [island-db]
  (let [state-balance (money/actor-type-money-total island-db :actor.type/state)
        oligarch-balance (money/actor-type-money-total island-db :actor.type/oligarch)
        citizen-savings (money/citizen-money-total island-db)]
    {:sim.out/total-citizen-savings citizen-savings
     :sim.out/net-money-balance (+ state-balance oligarch-balance citizen-savings)
     :sim.out/oligarch-money-balance oligarch-balance
     :sim.out/government-money-balance state-balance
     :sim.out/cash-ratio-after (money/cash-ratio island-db)
     :sim.out/stabilization-rate (:island/stabilization-rate (d/entity island-db (island/island-eid island-db)))}))

(defn labour-stats
  [island-db]
  (let [{:keys [employed-count idle-count job-seeker-count job-seekers-employed-count job-openings]}
        (island/market-stats island-db :resource/labour)]
    {:sim.out/employed-count employed-count
     :sim.out/idle-count idle-count
     :sim.out/job-seeker-count job-seeker-count
     :sim.out/job-seekers-employed-count job-seekers-employed-count
     :sim.out/job-openings job-openings}))

(defn island-public-stats
  [island-db]
  (let [epoch (island/epoch island-db)
        citizen-out (citizen-stats (view/citizens island-db (concat view/citizen-pattern view/citizen-stress-attributes)))]
    (->> (merge
           {:sim.out/epoch epoch
            :sim.out/shift (island/shift island-db)
            ;; this tick's events carry the next epoch
            :sim.out/deaths (event-count island-db (inc epoch) :event.type/citizen-died)
            :sim.out/emigrations (event-count island-db (inc epoch) :event.type/citizen-emigrated)
            ;; births and immigration run after the report, so these are last tick's
            :sim.out/births (event-count island-db epoch :event.type/citizen-born)
            :sim.out/immigrations (event-count island-db epoch :event.type/citizen-immigrated)
            :sim.out/stocks (sector-stocks island-db)
            :sim.out/flows (or (:island/flows (d/entity island-db (island/island-eid island-db))) {})
            :sim.out/resources {:resource/food (island/market-stats island-db :resource/food)
                                :resource/shelter (island/market-stats island-db :resource/shelter)}}
           {:sim.out/total-food (+ (improvement-food-total island-db)
                                   (:sim.out/total-citizen-food citizen-out))
            :sim.out/oligarch-food (actor-type-improvement-food-total island-db :actor.type/oligarch)}
           citizen-out
           (money-stats island-db)
           (labour-stats island-db))
         ;; transit is struggling with bignums(?)
         ;; for now, just cast all to double
         (x/transform (x/walker number?) double))))

(tr/defrule public-stats
  "The stats the frontend shows"
  :what
  [?island :island/id _]
  [(island-public-stats $) ?stats]
  :then
  [:db/add ?island :island/public-stats ?stats])

(tr/defrule reset-flows
  "Flows count from report to report; after the report, so newcomers and actions between ticks count in the next"
  :what
  [?island :island/flows _]
  :then
  [:db/add ?island :island/flows {}])

(tr/defrule island-joy
  "Joy is the citizens' total lack of stress"
  :what
  [?island :island/public-stats ?stats]
  [(get ?stats :sim.out/joy) ?joy]
  :then
  [:db/add ?island :island/joy (long ?joy)])
