(ns georgetown.sim.rules.money
  (:require
    [event.render :as-alias render]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.world :as world]))

(defn loan-payments
  {:rule/description "Nightly, actors make payments on their loans"
   :rule/inputs #{:world/shift :world/loans}
   :rule/outputs #{:world/txs :world/events :world/actor-debt-deltas}}
  [{:world/keys [shift loans]}]
  (let [payments (when (= :time-shift/night shift)
                   ;; loan payments are daily, so only charge on the night tick
                   (->> loans
                        (map (fn [loan]
                               {:loan loan
                                :payment-amount (min (Math/ceil (:loan/amount loan))
                                                     (:loan/daily-payment-amount loan))}))))
        paid-off? (fn [{:keys [loan payment-amount]}]
                    (<= (- (:loan/amount loan)
                           payment-amount)
                        0))]
    {:world/txs (->> payments
                     (mapv (fn [{:keys [loan] :as payment}]
                             (if (paid-off? payment)
                               [:db/retractEntity [:loan/id (:loan/id loan)]]
                               [:db/add [:loan/id (:loan/id loan)]
                                :loan/amount (debt/new-amount loan)]))))
     :world/events (->> payments
                        (filter paid-off?)
                        (mapv (fn [{:keys [loan]}]
                                {:event/type :event.type/loan-paid-off
                                 :event/source :source/simulation
                                 :event/visibility :visibility/limited
                                 :event/visibility-actor-ids #{(:loan/owner-id loan)}
                                 :event/render ["You paid off a loan"]})))
     :world/actor-debt-deltas (->> payments
                                   (reduce (fn [memo {:keys [loan payment-amount]}]
                                             (update memo (:loan/owner-id loan)
                                                     (fnil + 0) (- payment-amount)))
                                           {}))}))

(defn deed-taxes
  {:rule/description "Oligarchs pay taxes on their deeds"
   :rule/inputs #{:world/deed-rates :world/actors}
   :rule/outputs #{:world/actor-tax-deltas}}
  [{:world/keys [deed-rates] :as world}]
  (let [oligarchs (world/oligarchs world)]
    {:world/actor-tax-deltas (->> deed-rates
                                  (filter (fn [[owner-id _rate _deed-id]]
                                            (contains? oligarchs owner-id)))
                                  (reduce (fn [memo [owner-id rate _deed-id]]
                                            (update memo owner-id (fnil + 0) (- rate)))
                                          {}))}))

(defn apply-actor-charges
  {:rule/description "Loan payments and taxes come out of actor balances"
   :rule/inputs #{:world/actors :world/actor-debt-deltas :world/actor-tax-deltas}
   :rule/outputs #{:world/actors}}
  [{:world/keys [actor-debt-deltas actor-tax-deltas] :as world}]
  (-> (reduce (fn [memo [actor-id amount]]
                (world/update-actor-money memo actor-id amount))
              world
              (merge-with + actor-debt-deltas actor-tax-deltas))
      (select-keys [:world/actors])))

(defn interest-demurrage-rate [ratio]
  ;; to prevent hoarding / incentive cash spending, money loses value over time
  ;; bad things happen when actors lose all their money, and when citizens lose all their money
  ;; target a 50:50 split, with larger % the further away from 50:50
  ;; which should act as a regulator
  ;; y = 0.005 * ln( x / ( 1 - x ) )
  (cond
    (<= ratio 0)
    10
    (<= 1 ratio)
    0.01
    :else
    (- 1 (* 0.005 (Math/log (/ ratio
                               (- 1 ratio)))))))

(defn demurrage
  {:rule/description "Oligarch cash gains or loses value to regulate the oligarch:citizen money split"
   :rule/inputs #{:world/actors :world/citizens}
   :rule/outputs #{:world/actors :world/citizens :world/actor-interest-deltas
                   :world/cash-ratio-before :world/interest-rate}}
  [{:world/keys [citizens] :as world}]
  (let [oligarchs (world/oligarchs world)
        population (count citizens)
        total-citizen-savings (->> citizens
                                   vals
                                   (map :citizen/savings)
                                   (reduce + 0.0))
        oligarch-balance (->> oligarchs
                              vals
                              (map :actor/money-balance)
                              (reduce + 0))
        net-money-balance (+ (world/state-money-balance world)
                             total-citizen-savings
                             oligarch-balance)
        cash-ratio-before (if (zero? net-money-balance)
                            0
                            (/ oligarch-balance net-money-balance))
        interest-rate (interest-demurrage-rate cash-ratio-before)
        actor-interest-deltas (->> oligarchs
                                   (map (fn [[actor-id actor]]
                                          [actor-id
                                           (let [balance (:actor/money-balance actor)]
                                             (if (pos? balance)
                                               (- (* balance interest-rate) balance)
                                               0))]))
                                   (into {}))
        interest-delta-total (->> actor-interest-deltas
                                  vals
                                  (reduce + 0))
        world (reduce (fn [memo [actor-id delta]]
                        (world/update-actor-money memo actor-id delta))
                      world
                      actor-interest-deltas)
        ;; actors' interest is paid by (or paid to) the citizens, per capita
        world (if (pos? population)
                (reduce (fn [memo citizen-id]
                          (world/update-citizen-savings memo citizen-id
                                                        (/ (- interest-delta-total) population)))
                        world
                        (keys citizens))
                world)]
    (-> world
        (assoc :world/actor-interest-deltas actor-interest-deltas
               :world/cash-ratio-before cash-ratio-before
               :world/interest-rate interest-rate)
        (select-keys [:world/actors
                      :world/citizens
                      :world/actor-interest-deltas
                      :world/cash-ratio-before
                      :world/interest-rate]))))

(defn final-balances
  {:rule/description "Post-money-flow balance totals and cash ratio"
   :rule/inputs #{:world/actors :world/citizens}
   :rule/outputs #{:world/final-oligarch-balances :world/final-oligarch-balance-total :world/final-state-balance
                   :world/final-citizen-savings :world/final-net-money-balance
                   :world/cash-ratio-after}}
  [{:world/keys [citizens] :as world}]
  (let [final-state-balance (world/state-money-balance world)
        final-oligarch-balances (->> (world/oligarchs world)
                                     (map (fn [[actor-id actor]]
                                            [actor-id (:actor/money-balance actor)]))
                                     (into {}))
        final-oligarch-balance-total (->> final-oligarch-balances
                                          vals
                                          (reduce + 0))
        final-citizen-savings (->> citizens
                                   vals
                                   (map :citizen/savings)
                                   (reduce + 0.0))
        final-net-money-balance (+ final-state-balance
                                   final-citizen-savings
                                   final-oligarch-balance-total)]
    {:world/final-oligarch-balances final-oligarch-balances
     :world/final-oligarch-balance-total final-oligarch-balance-total
     :world/final-state-balance final-state-balance
     :world/final-citizen-savings final-citizen-savings
     :world/final-net-money-balance final-net-money-balance
     :world/cash-ratio-after (if (zero? final-net-money-balance)
                               0
                               (/ final-oligarch-balance-total final-net-money-balance))}))

(defn bankruptcies
  {:rule/description "Actors with a negative balance are removed from the island"
   :rule/inputs #{:world/final-oligarch-balances :world/improvements}
   :rule/outputs #{:world/txs :world/events}}
  ;; docs.bankruptcy - if an actor's money balance ever falls below 0,
  ;; they are bankrupt, and removed from the island
  [{:world/keys [final-oligarch-balances improvements]}]
  (let [bankrupt-actor-ids (->> final-oligarch-balances
                                (keep (fn [[actor-id balance]]
                                        (when (neg? balance)
                                          actor-id)))
                                set)]
    {:world/txs (->> bankrupt-actor-ids
                     (mapcat (fn [actor-id]
                               (conj
                                 ;; retract improvements
                                 (->> improvements
                                      (keep (fn [[improvement-id improvement]]
                                              (when (= actor-id (:improvement/owner-id improvement))
                                                [:db/retractEntity [:improvement/id improvement-id]])))
                                      vec)
                                 ;; and the actor (and nested entities)
                                 [:db/retractEntity [:actor/id actor-id]])))
                     vec)
     :world/events (->> bankrupt-actor-ids
                        (mapv (fn [actor-id]
                                {:event/type :event.type/actor-bankrupt
                                 :event/source :source/simulation
                                 :event/render [[::render/actor {:actor-id actor-id}]
                                                " went bankrupt"]})))}))

(def charge-rules
  [#'loan-payments
   #'deed-taxes
   #'apply-actor-charges])

(def settlement-rules
  [#'demurrage
   #'final-balances
   #'bankruptcies])
