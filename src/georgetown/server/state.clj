(ns georgetown.server.state
  (:require
    [clojure.string :as string]
    [dat.api :as dat]
    [datascript.core :as datascript]
    [georgetown.server.db :as db-api]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.island :as island]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.stock :as stock]))

;; money ----

(defn money-stock-entity
  [actor-entity]
  (->> (:actor/stocks actor-entity)
       (filter (fn [stock]
                 (= :resource/money (:stock/resource stock))))
       first))

(defn actor-entity
  [db actor-id]
  (or (datascript/entity @(dat/conn db) [:actor/id actor-id])
      (throw (ex-info (str "No actor with id " actor-id) {}))))

(defn state-actor-id
  [db island-id]
  (or (db-api/q db '[:find ?actor-id .
                     :in $ ?island-id
                     :where
                     [?island :island/id ?island-id]
                     [?island :island/actors ?actor]
                     [?actor :actor/type :actor.type/state]
                     [?actor :actor/id ?actor-id]]
                island-id)
      (throw (ex-info (str "No state actor on island " island-id) {}))))

(defn money-balance
  [db actor-id]
  (or (:stock/amount (money-stock-entity (actor-entity db actor-id)))
      0.0))

(defn set-money-balance-txs
  [db actor-id balance]
  (let [actor (actor-entity db actor-id)]
    (if-let [stock (money-stock-entity actor)]
      [[:db/add (:db/id stock) :stock/amount (double balance)]]
      [{:db/id (:db/id actor)
        :actor/stocks [(stock/money-stock balance)]}])))

(defn operation-ledger
  [[operation _actor-id amount flow-key] sector]
  (case operation
    :deposit (stocks/flow :resource/money flow-key sector amount)
    :withdraw (stocks/flow :resource/money flow-key sector (- amount))
    :debt (stocks/flow :resource/debt flow-key sector amount)))

(defn flows-txs
  "One write of :island/flows per island, as later writes in a tx replace earlier ones"
  [db operations]
  (->> operations
       (map (fn [[_ actor-id :as operation]]
              (let [actor (actor-entity db actor-id)]
                [(stocks/holder-island actor :actor/stocks)
                 (operation-ledger operation (stocks/sector actor :actor/stocks))])))
       (filter first)
       (reduce (fn [ledgers [island ledger]]
                 (update ledgers island stocks/merge-flows ledger))
               {})
       (map (fn [[island ledger]]
              [:db/add (:db/id island) :island/flows (stocks/merge-flows (or (:island/flows island) {}) ledger)]))))

(defn money-txs
  ;; operations: [[:deposit actor-id amount flow-key] [:withdraw actor-id amount flow-key] [:debt actor-id amount flow-key] ...]
  ;; applied in order against a running balance per actor, so that
  ;; several operations on the same actor do not overwrite each other;
  ;; :debt only records a change of the actor's debt in the island's flows
  [db operations]
  (concat
    (->> operations
         (remove (fn [[operation]]
                   (= :debt operation)))
         (reduce (fn [balances [operation actor-id amount]]
                   (let [balance (get balances actor-id (money-balance db actor-id))]
                     (assoc balances actor-id
                       (case operation
                         :deposit
                         (+ balance amount)
                         :withdraw
                         (if (<= amount balance)
                           (- balance amount)
                           (throw (ex-info "Insufficient funds"
                                           {:actor-id actor-id
                                            :amount amount})))))))
                 {})
         (mapcat (fn [[actor-id balance]]
                   (set-money-balance-txs db actor-id balance))))
    (flows-txs db operations)))

(defn create-island! [db]
  (let [new-island (island/generate)]
    (db-api/transact! db [new-island])
    (db-api/transact! db (island/new-island-wild-txs new-island))))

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
            (not [?actor :actor/bankrupt? true])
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
            (not [?actor :actor/bankrupt? true])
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
            (not [?actor :actor/bankrupt? true])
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
            (not [?actor :actor/bankrupt? true])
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
              (not [?actor :actor/bankrupt? true])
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
