(ns georgetown.sim.rules.util.stocks
  (:require
    [bloom.commons.uuid :as uuid]
    [datascript.core :as d]
    [hyperfiddle.rcf :as rcf]
    [taoensso.telemere :as t]))

;; float sums of many small changes can end a hair below zero
(def negative-tolerance 1e-6)

(defn may-go-negative?
  "Actor money may go negative; bankruptcy resolves it."
  [stocks-attr resource]
  (and (= :actor/stocks stocks-attr)
       (= :resource/money resource)))

(defn holder-stock
  [db holder stocks-attr resource]
  (->> (get (d/entity db holder) stocks-attr)
       (filter (fn [stock]
                 (= resource (:stock/resource stock))))
       first))

(defn checked-amount
  [{:keys [holder stocks-attr resource amount current-amount]}]
  (let [new-amount (double (+ current-amount amount))]
    (cond
      (or (<= 0.0 new-amount)
          (may-go-negative? stocks-attr resource))
      new-amount

      (< (- negative-tolerance) new-amount)
      0.0

      :else
      (throw (ex-info "Stock would go negative"
                      {:holder holder
                       :stocks-attr stocks-attr
                       :resource resource
                       :amount amount
                       :current-amount current-amount})))))

(defn single
  "Reverse refs are an entity for components, a set otherwise"
  [x]
  (if (set? x)
    (first x)
    x))

(def actor-type->sector
  {:actor.type/oligarch :sector/oligarchs
   :actor.type/state :sector/government
   :actor.type/homesteader :sector/homesteaders})

(defn improvement-owner
  [improvement-entity]
  (some-> (single (:lot/_improvement improvement-entity))
          :lot/deed
          :actor/_deeds
          single))

(defn sector
  "Improvement stocks count toward their owner's sector"
  [holder-entity stocks-attr]
  (case stocks-attr
    :citizen/stocks :sector/citizens
    :improvement/stocks (if-let [owner (improvement-owner holder-entity)]
                          (actor-type->sector (:actor/type owner))
                          :sector/improvements)
    :actor/stocks (actor-type->sector (:actor/type holder-entity))))

(defn holder-island
  [holder-entity stocks-attr]
  (case stocks-attr
    :citizen/stocks (single (:island/_citizens holder-entity))
    :actor/stocks (single (:island/_actors holder-entity))
    :improvement/stocks (some-> (single (:lot/_improvement holder-entity))
                                :island/_lots
                                single)))

(defn flow
  "Ledger entry: amount (may be negative) of resource that a flow moves into a sector"
  [resource flow-key sector amount]
  (when-not (keyword? flow-key)
    (t/log! {:level :warn
             :id ::flow-key-missing
             :data {:resource resource
                    :flow-key flow-key
                    :sector sector
                    :amount amount}
             :error (ex-info "Flow key is not a keyword" {})}))
  {resource {(if (keyword? flow-key) flow-key :flow/unknown) {sector (double amount)}}})

(defn merge-flows
  [& ledgers]
  (->> ledgers
       (apply merge-with
              (fn [flows-a flows-b]
                (merge-with
                  (fn [sectors-a sectors-b]
                    (merge-with + sectors-a sectors-b))
                  flows-a
                  flows-b)))))

(defn record-txs
  [db island ledger]
  (let [island-entity (d/entity db island)]
    [[:db/add (:db/id island-entity) :island/flows (merge-flows (or (:island/flows island-entity) {}) ledger)]]))

(defn record
  "Tx statement that adds a ledger entry to the island's flows for this tick"
  [island ledger]
  [:db.fn/call record-txs island ledger])

(defn record-for-txs
  [db holder stocks-attr resource flow-key amount]
  (let [holder-entity (d/entity db holder)]
    (if-let [island (holder-island holder-entity stocks-attr)]
      (record-txs db
                  (:db/id island)
                  (flow resource flow-key (sector holder-entity stocks-attr) amount))
      [])))

(defn record-for
  "Tx statement that records a flow on the holder's sector, without changing a stock (eg. debt)"
  [holder stocks-attr resource flow-key amount]
  [:db.fn/call record-for-txs holder stocks-attr resource flow-key amount])

(defn departure-txs
  [db holder stocks-attr flow-key]
  (->> (get (d/entity db holder) stocks-attr)
       (remove (fn [stock]
                 (zero? (:stock/amount stock))))
       (map (fn [stock]
              (record-for holder stocks-attr (:stock/resource stock) flow-key (- (:stock/amount stock)))))))

(defn departure
  "Tx statement that records the holder's stocks as leaving; put it before the holder's retraction"
  [holder stocks-attr flow-key]
  [:db.fn/call departure-txs holder stocks-attr flow-key])

(defn add-txs
  [db holder stocks-attr resource amount flow-key]
  (if (zero? amount)
    []
    (let [stock (holder-stock db holder stocks-attr resource)
          new-amount (checked-amount {:holder holder
                                      :stocks-attr stocks-attr
                                      :resource resource
                                      :amount amount
                                      :current-amount (or (:stock/amount stock) 0.0)})]
      (conj
        (if stock
          [[:db/add (:db/id stock) :stock/amount new-amount]]
          (let [tempid (str "stock-" (uuid/random))]
            [{:db/id tempid
              :stock/id (uuid/random)
              :stock/resource resource
              :stock/amount new-amount}
             [:db/add holder stocks-attr tempid]]))
        (record-for holder stocks-attr resource flow-key amount)))))

(defn add
  "Tx statement that adds amount (may be negative) to the holder's stock of resource, creating the stock when missing,
  and records it in the island's flows under flow-key.
  holder: eid or lookup ref; stocks-attr: :citizen/stocks, :actor/stocks or :improvement/stocks"
  [holder stocks-attr resource amount flow-key]
  [:db.fn/call add-txs holder stocks-attr resource amount flow-key])

(defn transfer
  [{:keys [from from-attr to to-attr resource amount flow]}]
  [(add from from-attr resource (- amount) flow)
   (add to to-attr resource amount flow)])

#_(rcf/enable!)

(rcf/tests
  (let [schema {:island/id {:db/unique :db.unique/identity}
                :island/citizens {:db/valueType :db.type/ref
                                  :db/cardinality :db.cardinality/many
                                  :db/isComponent true}
                :island/actors {:db/valueType :db.type/ref
                                :db/cardinality :db.cardinality/many
                                :db/isComponent true}
                :citizen/id {:db/unique :db.unique/identity}
                :actor/id {:db/unique :db.unique/identity}
                :stock/id {:db/unique :db.unique/identity}
                :citizen/stocks {:db/valueType :db.type/ref
                                 :db/cardinality :db.cardinality/many
                                 :db/isComponent true}
                :actor/stocks {:db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many
                               :db/isComponent true}}
        db (d/db-with (d/empty-db schema)
                      [{:island/id :island-a
                        :island/citizens [{:citizen/id :citizen-a
                                           :citizen/stocks [{:stock/id :money-a
                                                             :stock/resource :resource/money
                                                             :stock/amount 10.0}]}]
                        :island/actors [{:actor/id :actor-a
                                         :actor/type :actor.type/oligarch}]}])
        stock-amounts (fn [db holder stocks-attr]
                        (->> (get (d/entity db holder) stocks-attr)
                             (map (fn [stock]
                                    [(:stock/resource stock) (:stock/amount stock)]))
                             (into {})))
        flows (fn [db]
                (:island/flows (d/entity db [:island/id :island-a])))]

    "adds compose, also on a stock created within the transaction"
    (-> db
        (d/db-with [(add [:citizen/id :citizen-a] :citizen/stocks :resource/money -4 :flow/test)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/money 1.5 :flow/test)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/food 2 :flow/test)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/food 3 :flow/test)])
        (stock-amounts [:citizen/id :citizen-a] :citizen/stocks))
    := {:resource/money 7.5
        :resource/food 5.0}

    "adds sum in the flows, per resource, flow and sector"
    (-> db
        (d/db-with [(add [:citizen/id :citizen-a] :citizen/stocks :resource/money -4 :flow/test)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/money 1.5 :flow/test)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/food 2 :flow/other)])
        flows)
    := {:resource/money {:flow/test {:sector/citizens -2.5}}
        :resource/food {:flow/other {:sector/citizens 2.0}}}

    "a transfer nets to zero"
    (-> db
        (d/db-with (transfer {:from [:citizen/id :citizen-a]
                              :from-attr :citizen/stocks
                              :to [:actor/id :actor-a]
                              :to-attr :actor/stocks
                              :resource :resource/money
                              :amount 3
                              :flow :flow/rent}))
        flows)
    := {:resource/money {:flow/rent {:sector/citizens -3.0
                                     :sector/oligarchs 3.0}}}

    "actor money may go negative"
    (-> db
        (d/db-with [(add [:actor/id :actor-a] :actor/stocks :resource/money -5 :flow/test)])
        (stock-amounts [:actor/id :actor-a] :actor/stocks))
    := {:resource/money -5.0}

    "a result just below zero becomes zero"
    (-> db
        (d/db-with [(add [:citizen/id :citizen-a] :citizen/stocks :resource/money -10.0000001 :flow/test)])
        (stock-amounts [:citizen/id :citizen-a] :citizen/stocks))
    := {:resource/money 0.0}

    "other stocks may not go negative"
    (try
      (d/db-with db [(add [:citizen/id :citizen-a] :citizen/stocks :resource/money -11 :flow/test)])
      (catch Exception error
        (select-keys (ex-data error) [:resource :amount :current-amount])))
    := {:resource :resource/money
        :amount -11
        :current-amount 10.0}))
