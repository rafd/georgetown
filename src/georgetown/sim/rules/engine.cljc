(ns georgetown.sim.rules.engine
  (:require
    [clojure.set :as set]
    [clojure.walk :as walk]
    [datascript.core :as d]
    [taoensso.telemere :as t]))

;; a rule matches :what (datascript :where clauses) once per tick, against
;; the island's datoms as left by the rules run before it
;;
;;   :then      tx statements, once per binding; values are exprs over ?vars
;;              a list form is an expr that returns one statement or a sequence of statements
;;              [:tr/update ?e :attr f & args] applies f to the in-transaction value,
;;              so updates from many bindings compose (f should commute, e.g. + -)
;;
;; rules run in the order given to `run`

;; ---- compile time ----

(defn logic-var? [x]
  (and (symbol? x)
       (= \? (first (name x)))))

(defn pattern-clause? [clause]
  (and (vector? clause)
       (not (seq? (first clause)))))

(defn fn-clause? [clause]
  (and (vector? clause)
       (seq? (first clause))))

(defn collect-logic-vars [form]
  (->> (tree-seq coll? seq form)
       (filter logic-var?)))

(defn what-vars
  "Vars bound at the top level (patterns, fn bindings); not those only inside not/or."
  [what]
  (->> what
       (mapcat (fn [clause]
                 (cond
                   (pattern-clause? clause)
                   (collect-logic-vars clause)

                   (and (fn-clause? clause)
                        (<= 2 (count clause)))
                   (collect-logic-vars (second clause))

                   :else
                   [])))
       distinct
       sort
       vec))

(defn qualify-fn-symbol [sym]
  #?(:clj (let [resolved (when (symbol? sym)
                            (resolve sym))]
            (if (and (var? resolved)
                     (not= "clojure.core" (str (:ns (meta resolved)))))
              (symbol (str (:ns (meta resolved))) (str (:name (meta resolved))))
              sym))
     :cljs sym))

(defn qualify-what
  "Query fns are resolved at query time in another ns, so alias-qualified and local symbols are fully qualified."
  [what]
  (walk/postwalk (fn [form]
                   (if (and (seq? form)
                            (symbol? (first form)))
                     (cons (qualify-fn-symbol (first form)) (rest form))
                     form))
                 what))

(def sections
  #{:what :then})

(defn parse-rule-forms [forms]
  (->> forms
       (reduce (fn [{::keys [section] :as memo} form]
                 (cond
                   (and (= section ::start)
                        (string? form))
                   (assoc memo :description form)

                   (contains? sections form)
                   (assoc memo ::section form)

                   (contains? sections section)
                   (update memo section (fnil conj []) form)

                   :else
                   (throw (ex-info "Unexpected form in rule"
                                   {:form form}))))
               {::section ::start})
       (into {}
             (remove (fn [[k _]]
                       (= ::section k))))))

(defn update-attr-tx [db eid attr f & args]
  [[:db/add eid attr (apply f (get (d/entity db eid) attr) args)]])

(defn expand-statement [statement]
  (if (and (vector? statement)
           (= :tr/update (first statement)))
    (into [:db.fn/call `update-attr-tx] (rest statement))
    statement))

(defn as-statements
  "A :then expression returns one statement, or a sequence of statements"
  [result]
  (if (or (map? result)
          (and (vector? result)
               (keyword? (first result))))
    [result]
    result))

(defn statements-form [form]
  (if (seq? form)
    `(as-statements ~form)
    [(expand-statement form)]))

(defn binding-fn-form [vars then]
  `(fn [{:syms ~vars}]
     (concat ~@(map statements-form then))))

(defn check-bound! [rule-id vars section form]
  (let [unbound (set/difference (set (collect-logic-vars form))
                                (set vars))]
    (when (seq unbound)
      (throw (ex-info "Rule uses vars not bound in :what"
                      {:rule/id rule-id
                       :section section
                       :unbound unbound})))))

(defn compile-rule-form [rule-id forms]
  (let [{:keys [description what then]} (parse-rule-forms forms)
        what (qualify-what what)
        vars (what-vars what)]
    (when (empty? what)
      (throw (ex-info "Rule requires :what"
                      {:rule/id rule-id})))
    (when (empty? vars)
      (throw (ex-info "Rule :what binds no vars"
                      {:rule/id rule-id})))
    (when (empty? then)
      (throw (ex-info "Rule requires :then"
                      {:rule/id rule-id})))
    (doseq [statement then]
      (when (and (vector? statement)
                 (logic-var? (nth statement 2 nil)))
        (throw (ex-info "Rule :then uses a var in attribute position"
                        {:rule/id rule-id
                         :statement statement}))))
    (check-bound! rule-id vars :then then)
    {:rule/id (list 'quote rule-id)
     :rule/description description
     :rule/what (list 'quote what)
     :rule/vars (list 'quote vars)
     :rule/then (binding-fn-form vars then)}))

(defmacro defrule
  [rule-name & forms]
  `(def ~rule-name
     ~(compile-rule-form (symbol (str *ns*) (str rule-name)) forms)))

;; ---- run ----

(defn ref-attrs [db]
  (get (:rschema db) :db.type/ref #{}))

(defn island-eids
  "Entities reachable from the island via forward refs."
  [db island-eid]
  (let [refs (ref-attrs db)]
    (loop [frontier [island-eid]
           seen #{island-eid}]
      (if (empty? frontier)
        seen
        (let [next-eids (->> frontier
                             (mapcat (fn [eid]
                                       (d/datoms db :eavt eid)))
                             (filter (fn [datom]
                                       (contains? refs (:a datom))))
                             (map :v)
                             (remove seen)
                             distinct)]
          (recur next-eids (into seen next-eids)))))))

;; a d/filter view is much slower to query, so rules run on a copy of the island's datoms;
;; eids are kept, and max-eid continues from the full db, so the datoms replay onto it
(defn ->island-db
  [db island-eid]
  (-> (d/init-db (->> (island-eids db island-eid)
                      (mapcat (fn [eid]
                                (d/datoms db :eavt eid))))
                 (d/schema db))
      (assoc :max-eid (:max-eid db)
             :max-tx (:max-tx db))))

(defn normalize-rules [rules]
  (->> rules
       (map (fn [rule]
              (if (var? rule)
                @rule
                rule)))
       vec))

(defn rule-matches
  [island-db {:rule/keys [what vars]}]
  (->> (d/q {:find vars
             :where what}
            island-db)
       (map (fn [tuple]
              (zipmap vars tuple)))))

(defn rule-tx-data
  [{:rule/keys [then]} matches]
  (vec (mapcat then matches)))

(defn run-debug
  "Returns the island db after all rules, its datoms (to replay on the full db), and a step per rule."
  [rules db island-eid]
  (->> (normalize-rules rules)
       (reduce (fn [{island-db :engine/db :as memo} {rule-id :rule/id :as rule}]
                 (let [{:keys [matches report]}
                       (t/trace! {:id :tick/rule
                                  :data {:rule/id rule-id}}
                         (let [matches (rule-matches island-db rule)]
                           {:matches matches
                            :report (d/with island-db (rule-tx-data rule matches))}))]
                   (-> memo
                       (assoc :engine/db (:db-after report))
                       (update :engine/datoms into (:tx-data report))
                       (update :engine/steps conj {:rule/id rule-id
                                                   :engine/match-count (count matches)
                                                   :engine/touched-attrs (->> (:tx-data report)
                                                                              (map :a)
                                                                              set)}))))
               {:engine/db (->island-db db island-eid)
                :engine/datoms []
                :engine/steps []})))

(defn datom->op [datom]
  [(if (:added datom)
     :db/add
     :db/retract)
   (:e datom)
   (:a datom)
   (:v datom)])

(defn run
  [rules db island-eid]
  (let [result (run-debug rules db island-eid)]
    {:engine/db (:engine/db result)
     :engine/tx-data (mapv datom->op (:engine/datoms result))}))
