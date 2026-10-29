(ns georgetown.sim.engine
  (:require
    [clojure.set :as set]))

;; a rule is a var whose function carries rule metadata:
;; (defn demurrage
;;   {:rule/description "..."
;;    :rule/inputs #{:world/shift ...}
;;    :rule/mutates #{:world/actors ...}
;;    :rule/outputs #{:world/txs ...}}
;;   [inputs-map]
;;   outputs-map)
;; passed as #'demurrage (fn values lose defn metadata);
;;
;; inputs are only read,
;; mutates are read and written (read-modify-write),
;; outputs are only written;
;; the three sets must be disjoint; missing sets default to #{}
;;
;; a map {:rule/id ... :rule/inputs ... :rule/mutates ... :rule/outputs ... :rule/fn ...}
;; is also accepted
;;
;; execution order derives from data dependencies (topological sort);
;;
;; when two rules read the same key and at least one mutates it,
;; declaration order breaks the tie (such pairs are reported in the plan)
;;
;; a key output by 2+ rules and read by none is an "accumulator":
;; contributions are merged in any order;
;; maps are deep-merged (eg. :world/public-stats),
;; other collections use `into` (eg. :world/txs)

(def rule-set-keys
  [:rule/inputs :rule/mutates :rule/outputs])

(defn normalize-rule
  [rule]
  (let [rule (if (map? rule)
               rule
               (let [{rule-ns :ns
                      rule-name :name
                      :rule/keys [inputs mutates outputs description]} (meta rule)]
                 (when (and (nil? inputs)
                            (nil? mutates)
                            (nil? outputs))
                   (throw (ex-info "Rule is missing :rule/inputs, :rule/mutates and :rule/outputs metadata (pass a var, eg. #'my-rule)"
                                   {:rule rule
                                    :meta (meta rule)})))
                 {:rule/id (keyword (str rule-ns) (str rule-name))
                  :rule/description description
                  :rule/inputs inputs
                  :rule/mutates mutates
                  :rule/outputs outputs
                  :rule/fn rule}))]
    (->> rule-set-keys
         (reduce (fn [rule set-key]
                   (update rule set-key (fnil set #{})))
                 rule))))

(defn rule-reads
  [{:rule/keys [inputs mutates]}]
  (into inputs mutates))

(defn rule-writes
  [{:rule/keys [mutates outputs]}]
  (into mutates outputs))

(defn key-roles
  [rules]
  (->> (map-indexed vector rules)
       (reduce (fn [memo [rule-index rule]]
                 (->> {:rule/inputs :readers
                       :rule/mutates :mutators
                       :rule/outputs :producers}
                      (reduce (fn [memo [set-key role]]
                                (->> (get rule set-key)
                                     (reduce (fn [memo state-key]
                                               (update-in memo [state-key role] (fnil conj []) rule-index))
                                             memo)))
                              memo)))
               {})))

(defn accumulator-keys
  [roles]
  (->> roles
       (keep (fn [[state-key {:keys [producers mutators readers]}]]
               (when (and (<= 2 (count producers))
                          (empty? mutators)
                          (empty? readers))
                 state-key)))
       set))

(defn validate-rules!
  [rules roles]
  (let [rule-ids (->> rules
                      (map :rule/id))]
    (when (not= (count rule-ids) (count (set rule-ids)))
      (throw (ex-info "Duplicate rule ids"
                      {:rule-ids rule-ids}))))
  (doseq [{:rule/keys [id inputs mutates outputs]} rules]
    (let [overlap (set/union (set/intersection inputs mutates)
                             (set/intersection inputs outputs)
                             (set/intersection mutates outputs))]
      (when (seq overlap)
        (throw (ex-info "Key is in more than one of :rule/inputs, :rule/mutates, :rule/outputs (use :rule/mutates for read-modify-write)"
                        {:rule/id id
                         :keys overlap})))))
  (doseq [[state-key {:keys [producers mutators readers]}] roles]
    (when (and (<= 2 (count producers))
               (or (seq mutators)
                   (seq readers)))
      (throw (ex-info "State key has multiple producers but is also read; accumulator keys must not be read"
                      {:state-key state-key
                       :producers producers
                       :mutators mutators
                       :readers readers})))))

(defn key-edges
  "For one non-accumulator key: the sole producer (if any) runs first,
   then mutators and readers serialize in declaration order
   (only reader-reader pairs stay unordered)."
  [{:keys [producers mutators readers]}]
  (let [writers (set (concat producers mutators))
        ordered (concat producers
                        (sort (concat mutators readers)))]
    (for [[position-a rule-a] (map-indexed vector ordered)
          [position-b rule-b] (map-indexed vector ordered)
          :when (and (< position-a position-b)
                     (or (contains? writers rule-a)
                         (contains? writers rule-b)))]
      [rule-a rule-b])))

(defn declaration-ordered-pairs
  "Pairs whose relative order comes from declaration order, not dataflow:
   write-after-write and write-after-read on a shared key."
  [roles accumulators]
  (->> roles
       (remove (fn [[state-key _]]
                 (contains? accumulators state-key)))
       (mapcat (fn [[state-key {:keys [producers mutators readers]}]]
                 (let [writers (set (concat producers mutators))
                       ordered (sort (concat mutators readers))]
                   (for [[position-a rule-a] (map-indexed vector ordered)
                         [position-b rule-b] (map-indexed vector ordered)
                         :when (and (< position-a position-b)
                                    (contains? writers rule-b))]
                     {:state-key state-key
                      :before rule-a
                      :after rule-b}))))))

(defn topological-order
  [rule-count edges]
  (loop [remaining (set (range rule-count))
         order []]
    (if (empty? remaining)
      order
      (let [ready (->> remaining
                       (filter (fn [rule-index]
                                 (not-any? (fn [[from-index to-index]]
                                             (and (= to-index rule-index)
                                                  (contains? remaining from-index)))
                                           edges)))
                       sort)]
        (when (empty? ready)
          (throw (ex-info "Cycle between rules"
                          {:remaining-rule-indices remaining})))
        (recur (disj remaining (first ready))
               (conj order (first ready)))))))

(defn plan
  [rules]
  (let [rules (mapv normalize-rule rules)
        roles (key-roles rules)
        accumulators (accumulator-keys roles)
        _ (validate-rules! rules roles)
        edges (->> roles
                   (remove (fn [[state-key _]]
                             (contains? accumulators state-key)))
                   (mapcat (fn [[_state-key key-role]]
                             (key-edges key-role)))
                   set)
        order (topological-order (count rules) edges)
        rule-id-at (fn [rule-index]
                     (:rule/id (nth rules rule-index)))]
    {:engine/order-indices order
     :engine/order (mapv rule-id-at order)
     :engine/accumulator-keys accumulators
     :engine/external-input-keys (->> roles
                                      (keep (fn [[state-key {:keys [producers]}]]
                                              (when (empty? producers)
                                                state-key)))
                                      set)
     :engine/declaration-ordered-pairs (->> (declaration-ordered-pairs roles accumulators)
                                            (map (fn [pair]
                                                   (-> pair
                                                       (update :before rule-id-at)
                                                       (update :after rule-id-at))))
                                            set)}))

(defn deep-merge
  [a b]
  (merge-with (fn [a-value b-value]
                (if (and (map? a-value)
                         (map? b-value))
                  (deep-merge a-value b-value)
                  b-value))
              a
              b))

(defn accumulate
  [accumulated contribution]
  (if (map? contribution)
    (deep-merge accumulated contribution)
    ((fnil into []) accumulated contribution)))

(defn run-rule
  [state accumulators {:rule/keys [id] :as rule}]
  (let [outputs (rule-writes rule)
        result ((:rule/fn rule) (select-keys state (rule-reads rule)))]
    (when (not= (set (keys result)) outputs)
      (throw (ex-info "Rule returned keys that do not match its declared outputs"
                      {:rule/id id
                       :missing (remove (set (keys result)) outputs)
                       :extra (remove outputs (keys result))})))
    (->> result
         (reduce (fn [memo [state-key value]]
                   (if (contains? accumulators state-key)
                     (update memo state-key accumulate value)
                     (assoc memo state-key value)))
                 state))))

(defn run-debug
  [rules state]
  (let [rules (mapv normalize-rule rules)
        {:engine/keys [order-indices accumulator-keys external-input-keys]
         :as engine-plan} (plan rules)
        missing-keys (remove (fn [state-key]
                               (contains? state state-key))
                             external-input-keys)]
    (when (seq missing-keys)
      (throw (ex-info "Initial state is missing keys that no rule produces"
                      {:missing-keys missing-keys})))
    (->> order-indices
         (reduce (fn [memo rule-index]
                   (let [rule (nth rules rule-index)
                         state-before (:engine/state memo)
                         state-after (run-rule state-before accumulator-keys rule)]
                     (-> memo
                         (assoc :engine/state state-after)
                         (update :engine/steps conj
                                 {:rule/id (:rule/id rule)
                                  :engine/inputs (select-keys state-before (rule-reads rule))
                                  :engine/changed-keys (->> (rule-writes rule)
                                                            (filter (fn [state-key]
                                                                      (not= (get state-before state-key)
                                                                            (get state-after state-key))))
                                                            set)}))))
                 {:engine/plan engine-plan
                  :engine/state state
                  :engine/steps []}))))

(defn run
  [rules state]
  (:engine/state (run-debug rules state)))
