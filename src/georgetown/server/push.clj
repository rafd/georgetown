(ns georgetown.server.push
  (:require
    [bloom.commons.uuid :as uuid]
    [bloom.commons.muuntaja :as mj]
    [org.httpkit.server :as http]
    [muuntaja.core :as m]
    [taoensso.telemere :as t]
    [georgetown.server.state :as s]
    [georgetown.server.db :as db-api]
    [georgetown.server.events :as events]
    [georgetown.sim.blueprints :as blueprints]))

(defn public-lot-stocks
  "Only wild stocks are public"
  [lot]
  (if (contains? blueprints/regrowing-improvement-types (get-in lot [:lot/improvement :improvement/type]))
    lot
    (update lot :lot/improvement (fn [improvement]
                                   (some-> improvement
                                           (dissoc :improvement/stocks))))))

(defn island-state
  [db island-id]
  ;; events are queried separately, to keep limited/system events out of the public pull
  (some->
    (db-api/q db '[:find
          (pull ?island
                ;; don't use [*] here, to avoid leaking private information
                [:island/id
                 :island/epoch
                 :island/latitude
                 :island/public-stats
                 :island/joy
                 {:island/actors
                          [:actor/id
                           :actor/type
                           :actor/bankrupt?
                           {:user/_actors [:user/id]}]}
                 {:island/citizens [*
                                    {:citizen/offer [:offer/id
                                                     :offer/type
                                                     {:improvement/_offers [:improvement/id]}]}
                                    {:citizen/lot [:lot/id :lot/x :lot/y]}]}
                 {:island/lots
                  [:lot/id
                   :lot/x
                   :lot/y
                   :lot/elevation
                   :lot/moisture
                   :lot/seed
                   {:lot/deed
                    [:deed/id
                     :deed/rate
                     {:actor/_deeds
                      [:actor/id
                               :actor/type
                       {:user/_actors
                        [:user/id]}]}]}
                   {:lot/improvement
                    [:improvement/id
                     :improvement/type
                     :improvement/status
                     :improvement/progress
                     :improvement/demolition-work
                     {:improvement/stocks
                      [:stock/resource
                       :stock/amount]}]}]}]) .
          :in $ ?island-id
          :where
          [?island :island/id ?island-id]]
          island-id)
    (update :island/lots (fn [lots]
                           (mapv public-lot-stocks lots)))
    (assoc :island/events (events/recent-public-events db island-id))))

(defn user-state
  [db user-id]
  (when user-id
    (db-api/q db '[:find (pull ?user [:user/id]) .
            :in $ ?user-id
            :where
            [?user :user/id ?user-id]]
          user-id)))

(defn actor-state
  [db user-id island-id]
  (when user-id
    (some->
      (db-api/q db '[:find (pull ?actor
                        [:actor/id
                         :actor/private-stats
                         {:actor/stocks
                          [:stock/id
                           :stock/resource
                           :stock/amount]}
                         {:actor/loans
                          [:loan/id
                           :loan/amount
                           :loan/daily-payment-amount
                           :loan/minimum-daily-payment-amount
                           :loan/annual-interest-rate]}
                         {:actor/deeds
                          [:deed/id
                           :deed/rate-changed-at
                           {:lot/_deed
                            [:lot/id
                             {:lot/improvement
                              [:improvement/id
                               :improvement/status
                               :improvement/progress
                               :improvement/demolition-work
                               :improvement/salvage
                               {:improvement/stocks
                                [:stock/id
                                 :stock/resource
                                 :stock/amount]}
                               {:improvement/offers
                                [:offer/id
                                 :offer/type
                                 :offer/amount
                                 :offer/utilization
                                 ;; this shift's workers
                                 {:citizen/_offer [:citizen/id
                                                   :citizen/name
                                                   :citizen/skill.intellect
                                                   :citizen/skill.fitness
                                                   :citizen/skill.social]}
                                 {:improvement/_offers [:improvement/id]}]}]}]}]}]) .
            :in $ ?user-id ?island-id
            :where
            [?user :user/id ?user-id]
            [?island :island/id ?island-id]
            [?island :island/actors ?actor]
            [?user :user/actors ?actor]
            (not [?actor :actor/bankrupt? true])]
            user-id
            island-id)
      (as-> actor
        (assoc actor :actor/events
               (events/recent-limited-events db island-id (:actor/id actor)))))))

;; map of session-id -> {:sub/channel ... :sub/user-id ... :sub/island-id ...}
(defonce subscriptions (atom {}))
#_(reset! subscriptions {})
#_(deref subscriptions)

(defn handler
  [request]
  ;; when force, then immediate reply
  (let [user-id (get-in request [:session :user-id])
        session-id (get-in request [:params :session-id])
        island-id (uuid/from-string (get-in request [:params :island-id]))
        db (db-api/db)]
    (if (get-in request [:params :force])
      (if (and island-id (s/exists? db :island/id island-id))
        {:status 200
         :body
         {:client-state/island (island-state db island-id)
          :client-state/user (user-state db user-id)
          :client-state/actor (actor-state db user-id island-id)}}
        {:status 400})
      (http/as-channel request
        {:on-open (fn [ch]
                    (swap! subscriptions assoc session-id {:sub/user-id user-id
                                                           :sub/channel ch
                                                           :sub/island-id island-id}))
         :on-close (fn [_ _]
                     (swap! subscriptions dissoc session-id))}))))

(def encoder
  ;; bytes (not muuntaja's default one-shot input stream), so one encoding can be sent to several channels
  (m/create (assoc mj/options :return :bytes)))

(defn encode-client-state
  [client-state]
  {:status 200
   ;; async channels skip middleware, so encoding is applied here
   :headers {"Content-Type" "application/transit+json; charset=utf-8"}
   :body (m/encode encoder "application/transit+json" client-state)})

(defn on-db-change!
  [db]
  ;; minimally calculate the various states
  ;; island-state is the same for all watchers of an island
  ;; user-state and actor-state would be the same for a user with multiple sessions open
  (t/trace! {:id :push/on-db-change
             :data {:subscription-count (count @subscriptions)}}
    (let [subscriptions-snapshot @subscriptions ;; deref once and reuse, to avoid race conditions
          island-states (let [island-ids (->> (vals subscriptions-snapshot)
                                              (map :sub/island-id)
                                              set)]
                          (zipmap island-ids
                                  (->> island-ids
                                       (map (partial island-state db)))))
          user-states (let [user-ids (->> (vals subscriptions-snapshot)
                                          (map :sub/user-id)
                                          set)]
                        (zipmap user-ids
                                (->> user-ids
                                     (map (partial user-state db)))))]
      ;; sessions with the same user and island get identical payloads,
      ;; so encode once per group
      (doseq [[[user-id island-id] group-subscriptions] (group-by (juxt :sub/user-id :sub/island-id)
                                                                  (vals subscriptions-snapshot))]
        (let [response (encode-client-state
                         {:client-state/island (island-states island-id)
                          :client-state/user (user-states user-id)
                          :client-state/actor (actor-state db user-id island-id)})]
          (doseq [{:sub/keys [channel]} group-subscriptions]
            (http/send! channel response)))))))

(defn initialize!
  []
  (db-api/watch!
    ::push
    (fn [_report]
      (on-db-change! (db-api/db))))
  nil)
