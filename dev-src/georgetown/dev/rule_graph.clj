(ns georgetown.dev.rule-graph
  (:require
    [clojure.java.io :as io]
    [clojure.java.shell :as shell]
    [clojure.string :as string]
    [georgetown.sim.engine :as engine]))

;; key nodes are versioned: each producer or mutator writes a new version,
;; and readers link to the latest version at their point in the plan;
;; accumulator keys are not nodes, but tags under each contributing rule

(defn quoted
  [value]
  (str "\"" (string/replace (str value) "\"" "\\\"") "\""))

(defn rule-node-id
  [rule-id]
  (quoted (str "rule " rule-id)))

(defn key-node-id
  [{:key/keys [state-key version]}]
  (quoted (str "key " state-key " " version)))

(defn add-key-version
  [memo state-key]
  (update-in memo [:graph/key-versions state-key]
             (fnil conj [])
             {:key/state-key state-key
              :key/version (count (get-in memo [:graph/key-versions state-key]))}))

(defn latest-key-version
  [memo state-key]
  (peek (get-in memo [:graph/key-versions state-key])))

(defn ensure-key-version
  [memo state-key]
  (if (latest-key-version memo state-key)
    memo
    (add-key-version memo state-key)))

(defn add-edge
  [memo edge]
  (update memo :graph/edges conj edge))

(defn add-rule
  [memo {:rule/keys [id inputs mutates outputs]} {:keys [accumulator-keys mutated-keys]}]
  (let [input-kind (fn [state-key]
                     (if (contains? mutated-keys state-key)
                       :edge.kind/mutable-input
                       :edge.kind/input))
        output-kind (fn [state-key]
                      (if (contains? mutated-keys state-key)
                        :edge.kind/mutable-output
                        :edge.kind/output))
        add-input (fn [memo state-key]
                    (let [memo (ensure-key-version memo state-key)]
                      (add-edge memo {:edge/from (key-node-id (latest-key-version memo state-key))
                                      :edge/to (rule-node-id id)
                                      :edge/kind (input-kind state-key)})))
        add-output (fn [memo state-key]
                     (let [memo (add-key-version memo state-key)]
                       (add-edge memo {:edge/from (rule-node-id id)
                                       :edge/to (key-node-id (latest-key-version memo state-key))
                                       :edge/kind (output-kind state-key)})))]
    (as-> memo memo
      (reduce add-input memo (sort inputs))
      (reduce
        (fn [memo state-key]
          (-> memo
              (add-input state-key)
              (add-output state-key)))
        memo
        (sort mutates))
      (reduce
        add-output
        memo
        (->> outputs
             (remove accumulator-keys)
             sort)))))

(defn html-escape
  [value]
  (string/escape (str value)
                 {\& "&amp;"
                  \< "&lt;"
                  \> "&gt;"
                  \" "&quot;"}))

(defn rule-node-line
  [{:rule/keys [id outputs]} position accumulator-keys]
  (let [accumulators (->> outputs
                          (filter accumulator-keys)
                          sort)]
    (str (rule-node-id id)
         " [shape=plain, label=<"
         "<TABLE BORDER=\"1\" CELLBORDER=\"0\" CELLSPACING=\"2\" CELLPADDING=\"3\" STYLE=\"ROUNDED\" BGCOLOR=\"#dbe8f7\">"
         "<TR><TD COLSPAN=\"" (max 1 (count accumulators)) "\">"
         (html-escape (str (inc position) ". " (name id)))
         "</TD></TR>"
         (when (seq accumulators)
           (str "<TR>"
                (->> accumulators
                     (map (fn [state-key]
                            (str "<TD BGCOLOR=\"#fff2b3\" BORDER=\"1\" COLOR=\"#c9b458\">"
                                 "<FONT POINT-SIZE=\"8\">" (html-escape (name state-key)) "</FONT>"
                                 "</TD>")))
                     string/join)
                "</TR>"))
         "</TABLE>>];")))

(defn key-node-line
  [{:key/keys [state-key version version-count mutated? external-input?]}]
  (str (key-node-id {:key/state-key state-key
                     :key/version version})
       " [shape=ellipse, style=filled, fillcolor="
       (quoted (cond
                 mutated? "#f8d7d3"
                 (and external-input?
                      (= 0 version)) "#dddddd"
                 :else "#ffffff"))
       ", label="
       (quoted (if (< 1 version-count)
                 (str state-key "\nv" version)
                 state-key))
       "];"))

(def edge-attributes
  {:edge.kind/input ""
   :edge.kind/output ""
   :edge.kind/mutable-input " [color=\"#c0392b\", style=dashed]"
   :edge.kind/mutable-output " [color=\"#c0392b\", penwidth=1.5]"})

(defn edge-line
  [{:edge/keys [from to kind]}]
  (str from " -> " to (edge-attributes kind) ";"))

(defn rules->dot
  [rules]
  (let [rules (mapv engine/normalize-rule rules)
        {:engine/keys [order-indices accumulator-keys external-input-keys]} (engine/plan rules)
        ordered-rules (->> order-indices
                           (mapv (fn [rule-index]
                                   (nth rules rule-index))))
        mutated-keys (->> rules
                          (mapcat :rule/mutates)
                          set)
        {:graph/keys [key-versions edges]} (reduce
                                             (fn [memo rule]
                                               (add-rule memo rule {:accumulator-keys accumulator-keys
                                                                    :mutated-keys mutated-keys}))
                                             {:graph/key-versions {}
                                              :graph/edges []}
                                             ordered-rules)]
    (->> (concat
           ["digraph rules {"
            "rankdir=LR;"
            "graph [fontname=\"Helvetica\", fontsize=11];"
            "node [fontname=\"Helvetica\", fontsize=11];"
            "edge [color=\"#555555\"];"]
           (->> ordered-rules
                (map-indexed (fn [position rule]
                               (rule-node-line rule position accumulator-keys))))
           (->> key-versions
                (sort-by key)
                (mapcat (fn [[state-key versions]]
                          (->> versions
                               (map (fn [key-version]
                                      (key-node-line
                                        (assoc key-version
                                               :key/version-count (count versions)
                                               :key/mutated? (contains? mutated-keys state-key)
                                               :key/external-input? (contains? external-input-keys state-key)))))))))
           (map edge-line edges)
           ["}"])
         (string/join "\n"))))

(defn render!
  [{:keys [rules path format]
    :or {path "target/rule-graph.svg"
         format "svg"}}]
  (io/make-parents path)
  (let [{:keys [exit err]} (shell/sh "dot" (str "-T" format) "-o" path
                                     :in (rules->dot rules))]
    (when (not= 0 exit)
      (throw (ex-info "dot failed"
                      {:exit exit
                       :err err})))
    path))

(defn open!
  [path]
  (shell/sh "open" path)
  path)

(comment
  (require '[georgetown.sim.rules :as rules])
  (println (rules->dot rules/all-rules))
  (-> {:rules rules/all-rules}
      render!
      open!))
