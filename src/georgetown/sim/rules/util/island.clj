(ns georgetown.sim.rules.util.island
  (:require
    [datascript.core :as d]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.environment :as environment]))

;; queries on a rule's island db

(defn island-eid [db]
  (d/q '[:find ?island .
         :where
         [?island :island/id _]]
       db))

(defn epoch [db]
  (d/q '[:find ?epoch .
         :where
         [_ :island/epoch ?epoch]]
       db))

(defn latitude [db]
  (d/q '[:find ?latitude .
         :where
         [_ :island/latitude ?latitude]]
       db))

(defn shift [db]
  (constants/epoch->shift (epoch db)))

(defn market-stats [db resource]
  (d/q '[:find ?stats .
         :in $ ?resource
         :where
         [?market :market/resource ?resource]
         [?market :market/stats ?stats]]
       db
       resource))

(defn sites
  "lot id -> site"
  [db]
  (environment/island-sites
    {:island/latitude (latitude db)}
    (->> (d/q '[:find ?lot-id ?x ?y ?elevation ?moisture
                :where
                [?lot :lot/id ?lot-id]
                [?lot :lot/x ?x]
                [?lot :lot/y ?y]
                [?lot :lot/elevation ?elevation]
                [?lot :lot/moisture ?moisture]]
              db)
         (map (fn [[lot-id x y elevation moisture]]
                {:lot/id lot-id
                 :lot/x x
                 :lot/y y
                 :lot/elevation elevation
                 :lot/moisture moisture})))))
