(ns georgetown.sim.rules.util.island
  (:require
    [datascript.core :as d]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.time :as time]))

;; queries on a rule's island db

(defn island-eid [island-db]
  (d/q '[:find ?island .
         :where
         [?island :island/id _]]
       island-db))

(defn epoch [island-db]
  (d/q '[:find ?epoch .
         :where
         [_ :island/epoch ?epoch]]
       island-db))

(defn latitude [island-db]
  (d/q '[:find ?latitude .
         :where
         [_ :island/latitude ?latitude]]
       island-db))

(defn shift [island-db]
  (time/epoch->shift (epoch island-db)))

(defn market-stats [island-db resource]
  (d/q '[:find ?stats .
         :in $ ?resource
         :where
         [?market :market/resource ?resource]
         [?market :market/stats ?stats]]
       island-db
       resource))

(defn sites
  "lot id -> site"
  [island-db]
  (environment/island-sites
    {:island/latitude (latitude island-db)}
    (->> (d/q '[:find ?lot-id ?x ?y ?elevation ?moisture ?seed
                :where
                [?lot :lot/id ?lot-id]
                [?lot :lot/x ?x]
                [?lot :lot/y ?y]
                [?lot :lot/elevation ?elevation]
                [?lot :lot/moisture ?moisture]
                [?lot :lot/seed ?seed]]
              island-db)
         (map (fn [[lot-id x y elevation moisture seed]]
                {:lot/id lot-id
                 :lot/x x
                 :lot/y y
                 :lot/elevation elevation
                 :lot/moisture moisture
                 :lot/seed seed})))))
