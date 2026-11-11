(ns georgetown.sim.rules.engine-test
  (:require
    [datascript.core :as d]
    [georgetown.sim.rules.engine :as tr]
    [hyperfiddle.rcf :as rcf]))

#_(rcf/enable!)

(defn test-db []
  (d/db-with (d/empty-db {:island/id {:db/unique :db.unique/identity}
                          :island/citizens {:db/valueType :db.type/ref
                                            :db/cardinality :db.cardinality/many
                                            :db/isComponent true}
                          :citizen/tags {:db/cardinality :db.cardinality/many}})
             [{:island/id :island-a
               :island/citizens [{:citizen/name "a1"
                                  :citizen/stress 1.0}
                                 {:citizen/name "a2"
                                  :citizen/stress 5.0}]}
              {:island/id :island-b
               :island/citizens [{:citizen/name "b1"
                                  :citizen/stress 1.0}]}]))

(tr/defrule test-tag-calm
  :what
  [?citizen :citizen/stress ?stress]
  [(< ?stress 3)]
  :then
  [:db/add ?citizen :citizen/tags :tag/calm])

(defn relaxed-note [citizen-name]
  [:db/add [:island/id :island-a] :island/note (str citizen-name " relaxed")])

(tr/defrule test-calm-relax
  :what
  [?citizen :citizen/tags :tag/calm]
  [?citizen :citizen/stress ?stress]
  [?citizen :citizen/name ?name]
  :then
  [:db/add ?citizen :citizen/stress (* 0.5 ?stress)]
  (relaxed-note ?name))

(defn calm-island-txs [citizen-name]
  [[:db/add [:island/id :island-a] :island/calm-name citizen-name]
   [:db/add [:island/id :island-a] :island/calm? true]])

(tr/defrule test-calm-island
  :what
  [?citizen :citizen/tags :tag/calm]
  [?citizen :citizen/name ?name]
  :then
  (calm-island-txs ?name))

(defn newborn-txs []
  [{:db/id "newborn"
    :citizen/name "newborn"}
   [:db/add [:island/id :island-a] :island/citizens "newborn"]])

(tr/defrule test-birth
  :what
  [?citizen :citizen/name "a1"]
  :then
  (newborn-txs))

(tr/defrule test-newborn-stress
  :what
  [?citizen :citizen/name ?name]
  [(missing? $ ?citizen :citizen/stress)]
  :then
  [:db/add ?citizen :citizen/stress 0.0])

(tr/defrule test-no-match
  :what
  [?citizen :citizen/stress ?stress]
  [(< 100 ?stress)]
  :then
  [:db/add ?citizen :citizen/stress 0.0])

(tr/defrule test-total-stress
  :what
  [?island :island/citizens ?citizen]
  [?citizen :citizen/stress ?stress]
  :then
  [:tr/update ?island :island/total-stress (fnil + 0.0) ?stress])

(rcf/tests
  "compile"
  (:rule/vars test-calm-relax)
  := '[?citizen ?name ?stress]

  "unbound var in :then"
  (try
    (tr/compile-rule-form 'x [:what '[?a :b/c ?d] :then '[:db/add ?a :b/c ?e]])
    (catch Exception error
      (:unbound (ex-data error))))
  := '#{?e}

  "unknown section"
  (try
    (tr/compile-rule-form 'x [:after 'y :what '[?a :b/c ?d]])
    (catch Exception error
      (ex-message error)))
  := "Unexpected form in rule"

  "run: island-scoped, in the given order; later rules see earlier writes and new entities"
  (let [db (test-db)
        island-eid (:db/id (d/entity db [:island/id :island-a]))
        {:engine/keys [tx-data]}
        (tr/run [#'test-tag-calm test-calm-relax test-birth test-newborn-stress test-no-match] db island-eid)
        db-after (d/db-with db tx-data)]
    (->> (d/q '[:find ?name ?stress
                :where
                [?citizen :citizen/name ?name]
                [?citizen :citizen/stress ?stress]]
              db-after)
         sort)
    := [["a1" 0.5] ["a2" 5.0] ["b1" 1.0] ["newborn" 0.0]]
    (:island/note (d/entity db-after island-eid)) := "a1 relaxed")

  "a :then expression may return a sequence of statements"
  (let [db (test-db)
        island-eid (:db/id (d/entity db [:island/id :island-a]))
        {:engine/keys [tx-data]} (tr/run [test-tag-calm test-calm-island] db island-eid)]
    (-> (d/entity (d/db-with db tx-data) island-eid)
        (select-keys [:island/calm-name :island/calm?])))
  := {:island/calm-name "a1"
      :island/calm? true}

  ":tr/update composes across bindings"
  (let [db (test-db)
        island-eid (:db/id (d/entity db [:island/id :island-a]))
        {:engine/keys [tx-data]} (tr/run [test-total-stress] db island-eid)]
    (:island/total-stress (d/entity (d/db-with db tx-data) island-eid)) := 6.0)

  "run-debug: a step per rule"
  (let [db (test-db)
        island-eid (:db/id (d/entity db [:island/id :island-a]))]
    (:engine/steps (tr/run-debug [test-tag-calm test-no-match] db island-eid)))
  := [{:rule/id `test-tag-calm
       :engine/match-count 1
       :engine/touched-attrs #{:citizen/tags}}
      {:rule/id `test-no-match
       :engine/match-count 0
       :engine/touched-attrs #{}}])
