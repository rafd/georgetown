(ns georgetown.server.state
  (:require
    [clojure.string :as string]
    [dat.api :as dat]
    [datascript.core :as datascript]
    [georgetown.server.db :as db-api]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.island :as island]
    [georgetown.sim.world :as world]))

;; TODO let's add a transfer function here that guarantees money moves atomically between accounts
;; register functions
(defn money-stock-entity
  [actor-entity]
  (->> (:actor/stocks actor-entity)
       (filter (fn [stock]
                 (= :resource/money (:stock/resource stock))))
       first))

(defn deposit-txs
  [actor-entity amount]
  (if-let [stock (money-stock-entity actor-entity)]
    [[:db/add (:db/id stock) :stock/amount
      (double (+ (:stock/amount stock) amount))]]
    [{:db/id (:db/id actor-entity)
      :actor/stocks [(world/money-stock amount)]}]))

(defn register-functions!
  [db]
  (dat/register-fn! db :fn/withdraw
    (fn [db actor-id amount]
      (if-let [actor (datascript/entity db [:actor/id actor-id])]
        (if (<= amount (or (:stock/amount (money-stock-entity actor)) 0.0))
          (deposit-txs actor (- amount))
          (throw (ex-info "Insuffient funds" {})))
        (throw (ex-info (str "No actor with id " actor-id) {})))))
  (dat/register-fn! db :fn/deposit
    (fn [db actor-id amount]
      (if-let [actor (datascript/entity db [:actor/id actor-id])]
        (deposit-txs actor amount)
        (throw (ex-info (str "No actor with id " actor-id) {})))))
  (dat/register-fn! db :fn/transfer-to-state
    (fn [db island-id amount]
      (if-let [state-actor (some->> (datascript/entity db [:island/id island-id])
                                    :island/actors
                                    (filter (fn [actor]
                                              (= :actor.type/state (:actor/type actor))))
                                    first)]
        (deposit-txs state-actor amount)
        (throw (ex-info (str "No state actor on island " island-id) {}))))))

(defn create-island! [db]
  (db-api/transact! db
    [(island/generate)]))

(defn retract-orphaned-offers!
  "Offers whose offerable was removed from the blueprints"
  [db]
  (let [orphaned-offer-ids (->> (db-api/q db '[:find [(pull ?offer [:offer/id :offer/type]) ...]
                                        :where
                                        [?offer :offer/id _]])
                                (remove (fn [offer]
                                          (contains? blueprints/offerables (:offer/type offer))))
                                (map :offer/id))]
    (when (seq orphaned-offer-ids)
      (db-api/transact! db
        (for [offer-id orphaned-offer-ids]
          [:db/retractEntity [:offer/id offer-id]])))))

(defn initialize! [db]
  (register-functions! db)
  (retract-orphaned-offers! db))

;; generics ----

(defn exists? [db attr value]
  (some?
    (db-api/q db '[:find ?e .
            :in $ ?attr ?value
            :where
            [?e ?attr ?value]]
          attr
          value)))

(defn by-id [db [id-attr id] pattern]
  (db-api/q db '[:find (pull ?e ?pattern) .
          :in $ ?attr ?value ?pattern
          :where
          [?e ?attr ?value]]
        id-attr
        id
        pattern))

(defn all-of-type
  [db id-attr pattern]
  (db-api/q db '[:find [(pull ?e ?pattern) ...]
          :in $ ?attr ?pattern
          :where
          [?e ?attr _]]
        id-attr
        pattern))

(defn qget
  [db [in-k in-v] path]
  (db-api/q db (concat [:find (symbol (str "?" (count path))) '.
                 :in '$ '?input-k '?input-v
                 :where
                 ['?0 '?input-k '?input-v]]
                (doall
                  (for [[i k] (map-indexed vector path)]
                    (if (string/starts-with? (name k) "_")
                      [(symbol (str "?" (inc i)))
                       (keyword
                         (namespace k)
                         (subs (name k) 1))
                       (symbol (str "?" i))]
                      [(symbol (str "?" i))
                       k
                       (symbol (str "?" (inc i)))]))))
        in-k
        in-v))

#_(defn qget
  [db [in-k in-v] path]
  (->> (db-api/q db (concat [:find (list 'pull '?e
                              [{:island/_lots [:island/id]}]) '.
                      :in '$ '?input-k '?input-v
                      :where
                      ['?e '?input-k '?input-v]])
             in-k
             in-v)
       :island/_lots
       :island/id))

#_(qget [:lot/id #uuid "0191d86a-6735-714b-934b-f451f14b4cdb"]
        [:island/_lots :island/id])

;; misc helpers ----

(defn email->user-id
  [db email]
  (db-api/q db '[:find ?user-id .
          :in $ ?email
          :where
          [?user :user/email ?email]
          [?user :user/id ?user-id]]
        email))

(defn ->actor-id
  [db user-id [id-attr id]]
  (case id-attr
    :loan/id
    (db-api/q db '[:find ?actor-id .
            :in $ ?user-id ?loan-id
            :where
            [?user :user/id ?user-id]
            [?loan :loan/id ?loan-id]
            [?actor :actor/loans ?loan]
            [?actor :actor/id ?actor-id]]
          user-id
          id)
    :island/id
    (db-api/q db '[:find ?actor-id .
            :in $ ?user-id ?island-id
            :where
            [?user :user/id ?user-id]
            [?island :island/id ?island-id]
            [?user :user/actors ?actor]
            [?island :island/actors ?actor]
            [?actor :actor/id ?actor-id]]
          user-id
          id)
    :lot/id
    (db-api/q db '[:find ?actor-id .
            :in $ ?user-id ?lot-id
            :where
            [?lot :lot/id ?lot-id]
            [?user :user/id ?user-id]
            [?island :island/lots ?lot]
            [?user :user/actors ?actor]
            [?island :island/actors ?actor]
            [?actor :actor/id ?actor-id]]
          user-id
          id)
    :improvement/id
    (db-api/q db '[:find ?actor-id .
            :in $ ?user-id ?improvement-id
            :where
            [?improvement :improvement/id ?improvement-id]
            [?lot :lot/improvement ?improvement]
            [?lot :lot/id ?lot-id]
            [?user :user/id ?user-id]
            [?island :island/lots ?lot]
            [?user :user/actors ?actor]
            [?island :island/actors ?actor]
            [?actor :actor/id ?actor-id]]
          user-id
          id)))

(defn can-afford?
  [db actor-id amount]
  (<= amount
      (or (db-api/q db '[:find ?balance .
                  :in $ ?actor-id
                  :where
                  [?actor :actor/id ?actor-id]
                  [?actor :actor/stocks ?stock]
                  [?stock :stock/resource :resource/money]
                  [?stock :stock/amount ?balance]]
                actor-id)
          0.0)))

(defn owns?
  ;; TODO rename to related-to?
  [db user-id [attr id]]
  (some?
    (case attr
      :deed/id
      (db-api/q db '[:find ?deed .
              :in $ ?user-id ?deed-id
              :where
              [?deed :deed/id ?deed-id]
              [?actor :actor/deeds ?deed]
              [?user :user/actors ?actor]
              [?user :user/id ?user-id]]
            user-id
            id)

      :actor/id
      (db-api/q db '[:find ?actor .
              :in $ ?user-id ?actor-id
              :where
              [?actor :actor/id ?actor-id]
              [?user :user/actors ?actor]
              [?user :user/id ?user-id]]
            user-id
            id)
      :loan/id
      (db-api/q db '[:find ?loan .
              :in $ ?user-id ?loan-id
              :where
              [?loan :loan/id ?loan-id]
              [?actor :actor/loans ?loan]
              [?user :user/actors ?actor]
              [?user :user/id ?user-id]]
            user-id
            id)
      :lot/id
      (db-api/q db '[:find ?deed .
              :in $ ?user-id ?lot-id
              :where
              [?lot :lot/id ?lot-id]
              [?lot :lot/deed ?deed]
              [?actor :actor/deeds ?deed]
              [?user :user/actors ?actor]
              [?user :user/id ?user-id]]
            user-id
            id)
      :improvement/id
      (db-api/q db '[:find ?deed .
              :in $ ?user-id ?improvement-id
              :where
              [?improvement :improvement/id ?improvement-id]
              [?lot :lot/improvement ?improvement]
              [?lot :lot/deed ?deed]
              [?actor :actor/deeds ?deed]
              [?user :user/actors ?actor]
              [?user :user/id ?user-id]]
            user-id
            id))))

;; client state ---



#_(client-state {:user-id (:user/id (by-id [:user/email "alice@example.com"]
                                           [:user/id]))
                 :island-id (:island/id (first (all-of-type :island/id [:island/id])))})
