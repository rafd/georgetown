(ns georgetown.dev.seed
  (:require
   [clojure.java.io :as io]
   [dat.api :as dat]
   [georgetown.server.db :as db]
   [georgetown.server.state :as s]
   [georgetown.server.tada :as tada]
   [georgetown.sim.actor-actions :as actions]
   [georgetown.sim.blueprints :as blueprints]
   [georgetown.sim.citizen :as citizen]
   [georgetown.sim.construction :as construction]
   [georgetown.sim.rules.util.stocks :as stocks]
   [georgetown.sim.schema :as schema]
   [georgetown.sim.terrain :as terrain]
   [georgetown.sim.tick :as tick]))

(defn seed! []
  #_(db/retract-all! (db/db))
  (db/clear! (db/db))
  ;; delete our version of the dump
  (io/delete-file db/datascript-dump-file true)
  (db/connect!)
  (tada/exec! :command/create-island! {})
  nil)

(defn land-lot-ids
  "the island's land lot ids, nearest the centre first, so that seeded improvements sit together"
  [tx island-id]
  (let [centre (/ (dec terrain/island-size) 2.0)]
    (->> (:island/lots (s/by-id tx [:island/id island-id]
                                [{:island/lots [:lot/id :lot/x :lot/y :lot/elevation]}]))
         (filter (fn [lot]
                   (= :placement/land (blueprints/lot-placement lot))))
         (sort-by (fn [{:lot/keys [x y]}]
                    (+ (Math/pow (- x centre) 2)
                       (Math/pow (- y centre) 2))))
         (mapv :lot/id))))

(defn lot-improvement
  [tx lot-id]
  (:lot/improvement (s/by-id tx [:lot/id lot-id]
                             [{:lot/improvement [:improvement/id :improvement/type]}])))

(defn stock-site-txs
  "dev shortcut: gives a construction site all of its materials and work, so that the next tick completes it"
  [improvement-id improvement-type]
  (when-let [work (construction/work-target improvement-type :improvement.status/construction)]
    (->> (assoc (construction/materials improvement-type)
           ;; site work decays a little before the site uses it
           :resource/work (* 1.01 work))
         (map (fn [[resource amount]]
                (stocks/add [:improvement/id improvement-id] :improvement/stocks resource amount :flow/dev))))))

(defn develop-lot!
  "Buys the lot, clears its wilderness and starts the improvement, all with player commands;
   then stocks the site, so that the next tick completes it"
  [{:keys [tx user-id lot-id improvement-type]}]
  (tada/exec! :command/buy-lot!
              {:user-id user-id
               :lot-id lot-id
               :tx tx})
  (when improvement-type
    (when-let [{:improvement/keys [id type]} (lot-improvement tx lot-id)]
      (when (actions/wild-improvement-type? type)
        (tada/exec! :command/demolish!
                    {:user-id user-id
                     :improvement-id id
                     :tx tx})))
    (tada/exec! :command/build!
                {:user-id user-id
                 :lot-id lot-id
                 :improvement-type improvement-type
                 :tx tx})
    (db/transact! tx (stock-site-txs (:improvement/id (lot-improvement tx lot-id))
                                     improvement-type))))

(defn set-offers!
  ;; offers: {offer-type amount}
  "Run after construction completes, which replaces the site's offers"
  [{:keys [tx user-id lot-id offers]}]
  (let [improvement-id (:improvement/id (lot-improvement tx lot-id))]
    (doseq [[offer-type amount] offers]
      (tada/exec! :command/set-offer!
                  {:user-id user-id
                   :improvement-id improvement-id
                   :offer-type offer-type
                   :offer-amount amount
                   :tx tx}))))

(defn join-island!
  [{:keys [tx island-id email]}]
  (tada/exec! :command/authenticate-user!
              {:email email})
  (let [user-id (s/email->user-id tx email)]
    (tada/exec! :command/immigrate!
                {:user-id user-id
                 :island-id island-id
                 :tx tx})
    {:user-id user-id
     :actor-id (s/->actor-id tx user-id [:island/id island-id])}))

(def plus-developments
  ;; [improvement-type offers]
  [[:improvement.type/house {:offer/house.rental 1}]
   [:improvement.type/house {:offer/house.rental 1}]
   [:improvement.type/farm {:offer/farm.job 10}]
   [:improvement.type/food-market {:offer/food-market.job 3
                                   :offer/food-market.offer 6}]
   [:improvement.type/park {}]
   ;; an undeveloped lot keeps its wilderness
   [nil {}]])

(defn seed-plus! []
  (let [island-id (:island/id (first (s/all-of-type (db/db) :island/id [:island/id])))
        lot-ids (land-lot-ids (db/db) island-id)
        developments
        (dat/with-transaction
         [tx (db/db)]
         (doall
           (for [[user-index email] [[0 "alice@example.com"]
                                     #_[1 "bob@example.com"]]
                 :let [{:keys [user-id actor-id]} (join-island! {:tx tx
                                                                 :island-id island-id
                                                                 :email email})]
                 [index [improvement-type offers]] (map-indexed vector plus-developments)
                 :let [lot-id (get lot-ids (+ (* user-index 20) index))]]
             (do
               ;; buildings cost materials, not money, so the loans pay wages, rent, and taxes
               (when (zero? index)
                 (dotimes [_ 2]
                   (tada/exec! :command/borrow-loan!
                               {:user-id user-id
                                :actor-id actor-id
                                :tx tx})))
               (develop-lot! {:tx tx
                              :user-id user-id
                              :lot-id lot-id
                              :improvement-type improvement-type})
               {:user-id user-id
                :lot-id lot-id
                :offers offers}))))]
    ;; the construction phase uses the stocked materials and work
    (tick/tick! (db/db) island-id)
    (dat/with-transaction
     [tx (db/db)]
     (doseq [development developments]
       (set-offers! (assoc development :tx tx))))))

;; ---- load testing ----

(def load-citizen-count 500)

(def load-improvement-counts
  {:improvement.type/house 60
   :improvement.type/apartment 10
   :improvement.type/farm 30
   :improvement.type/food-market 10
   :improvement.type/park 5
   :improvement.type/gym 3
   :improvement.type/library 3
   :improvement.type/pub 3})

(def load-var-amounts
  {:var/rent-rate 1
   :var/job-rate 10
   :var/food-price 6
   :var/drink-price 4
   :var/entry-fee 1
   :var/ticket-price 3
   :var/treatment-price 5})

(defn load-offers
  [improvement-type]
  (->> (blueprints/status-offerables improvement-type :improvement.status/active)
       (keep (fn [offerable]
               ;; offerables have at most one var
               (when-let [var-id (:var/id (first (:offerable/var offerable)))]
                 [(:offerable/id offerable) (load-var-amounts var-id)])))
       (into {})))

(defn island-ids
  [db]
  (set (map :island/id (s/all-of-type db :island/id [:island/id]))))

(defn seed-load!
  []
  (let [existing-island-ids (island-ids (db/db))
        _ (tada/exec! :command/create-island! {})
        island-id (first (remove existing-island-ids (island-ids (db/db))))
        improvement-types (->> load-improvement-counts
                               (mapcat (fn [[improvement-type n]]
                                         (repeat n improvement-type))))
        developments
        (dat/with-transaction
         [tx (db/db)]
         ;; dev shortcut: immigration would bring these citizens over many ticks
         (db/transact! tx
           [{:island/id island-id
             :island/citizens (vec (repeatedly load-citizen-count
                                               (fn []
                                                 (citizen/random ::schema/generator-immigrant))))}])
         (let [{:keys [user-id actor-id]} (join-island! {:tx tx
                                                         :island-id island-id
                                                         :email "load@example.com"})]
           (db/transact! tx
             (s/money-txs tx [[:deposit actor-id 100000000 :flow/dev]]))
           (doall
             (for [[lot-id improvement-type] (map vector
                                                  (shuffle (land-lot-ids tx island-id))
                                                  improvement-types)]
               (do
                 (develop-lot! {:tx tx
                                :user-id user-id
                                :lot-id lot-id
                                :improvement-type improvement-type})
                 {:user-id user-id
                  :lot-id lot-id
                  :offers (load-offers improvement-type)})))))]
    (tick/tick! (db/db) island-id)
    (dat/with-transaction
     [tx (db/db)]
     (doseq [development developments]
       (set-offers! (assoc development :tx tx))))
    island-id))

#_(seed!)
#_(seed-plus!)
#_(seed-load!)
