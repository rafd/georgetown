(ns georgetown.sim.rules.util.stocks
  (:require
    [bloom.commons.uuid :as uuid]
    [datascript.core :as d]
    [hyperfiddle.rcf :as rcf]))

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

(defn add-txs
  [db holder stocks-attr resource amount]
  (if (zero? amount)
    []
    (let [stock (holder-stock db holder stocks-attr resource)
          new-amount (checked-amount {:holder holder
                                      :stocks-attr stocks-attr
                                      :resource resource
                                      :amount amount
                                      :current-amount (or (:stock/amount stock) 0.0)})]
      (if stock
        [[:db/add (:db/id stock) :stock/amount new-amount]]
        (let [tempid (str "stock-" (uuid/random))]
          [{:db/id tempid
            :stock/id (uuid/random)
            :stock/resource resource
            :stock/amount new-amount}
           [:db/add holder stocks-attr tempid]])))))

(defn add
  "Tx statement that adds amount (may be negative) to the holder's stock of resource, creating the stock when missing.
  holder: eid or lookup ref; stocks-attr: :citizen/stocks, :actor/stocks or :improvement/stocks"
  [holder stocks-attr resource amount]
  [:db.fn/call add-txs holder stocks-attr resource amount])

#_(rcf/enable!)

(rcf/tests
  (let [schema {:citizen/id {:db/unique :db.unique/identity}
                :actor/id {:db/unique :db.unique/identity}
                :stock/id {:db/unique :db.unique/identity}
                :citizen/stocks {:db/valueType :db.type/ref
                                 :db/cardinality :db.cardinality/many
                                 :db/isComponent true}
                :actor/stocks {:db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many
                               :db/isComponent true}}
        db (d/db-with (d/empty-db schema)
                      [{:citizen/id :citizen-a
                        :citizen/stocks [{:stock/id :money-a
                                          :stock/resource :resource/money
                                          :stock/amount 10.0}]}
                       {:actor/id :actor-a}])
        stock-amounts (fn [db holder stocks-attr]
                        (->> (get (d/entity db holder) stocks-attr)
                             (map (fn [stock]
                                    [(:stock/resource stock) (:stock/amount stock)]))
                             (into {})))]

    "adds compose, also on a stock created within the transaction"
    (-> db
        (d/db-with [(add [:citizen/id :citizen-a] :citizen/stocks :resource/money -4)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/money 1.5)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/food 2)
                    (add [:citizen/id :citizen-a] :citizen/stocks :resource/food 3)])
        (stock-amounts [:citizen/id :citizen-a] :citizen/stocks))
    := {:resource/money 7.5
        :resource/food 5.0}

    "actor money may go negative"
    (-> db
        (d/db-with [(add [:actor/id :actor-a] :actor/stocks :resource/money -5)])
        (stock-amounts [:actor/id :actor-a] :actor/stocks))
    := {:resource/money -5.0}

    "a result just below zero becomes zero"
    (-> db
        (d/db-with [(add [:citizen/id :citizen-a] :citizen/stocks :resource/money -10.0000001)])
        (stock-amounts [:citizen/id :citizen-a] :citizen/stocks))
    := {:resource/money 0.0}

    "other stocks may not go negative"
    (try
      (d/db-with db [(add [:citizen/id :citizen-a] :citizen/stocks :resource/money -11)])
      (catch Exception error
        (select-keys (ex-data error) [:resource :amount :current-amount])))
    := {:resource :resource/money
        :amount -11
        :current-amount 10.0}))
