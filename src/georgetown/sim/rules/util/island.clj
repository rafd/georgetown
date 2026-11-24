(ns georgetown.sim.rules.util.island
  (:require
    [datascript.core :as d]
    [georgetown.sim.constants :as constants]))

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
