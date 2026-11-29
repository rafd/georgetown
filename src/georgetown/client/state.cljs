(ns georgetown.client.state
  (:require
    [bloom.commons.uuid :as uuid]
    [com.rpl.specter :as x]
    [bloom.commons.ajax :as ajax]
    [reagent.core :as r]
    [georgetown.client.productivity :as productivity]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.time :as time]))

(defn exec!
  [command params]
  (js/Promise.
    (fn [resolve reject]
      (ajax/request {:uri "/api/command"
                     :method :post
                     :params {:command command
                              :params params}
                     :on-success resolve
                     :on-error reject}))))

(defn exec-atom!
  [command params]
  (let [a (r/atom nil)]
    (-> (exec! command params)
        (.then (fn [x]
                 (reset! a x))))
    a))

(defonce session-id (uuid/random))

(defonce island-id (r/atom nil))

(defonce user (r/atom nil))

(defonce island (r/atom nil))

(defonce actor (r/atom nil))

(defonce private-stats-history (r/atom '()))
(defonce public-stats-history (r/atom '()))
(defonce tick-history (r/atom '()))

(defonce money-balance
  (r/reaction
    (or (->> (:actor/stocks @actor)
             (filter (fn [stock]
                       (= :resource/money (:stock/resource stock))))
             first
             :stock/amount)
        0)))

(defonce stocks
  (r/reaction
    (->> (:actor/stocks @actor)
         (filter (fn [stock]
                   (and
                     (not= :resource/money (:stock/resource stock))
                     (pos? (:stock/amount stock)))))
         (sort-by :stock/resource))))

(defonce improvements
  (r/reaction
    (->> @actor
         (x/select
           [:actor/deeds
            x/ALL
            :lot/_deed
            x/ALL
            :lot/improvement]))))

(defonce offers (r/reaction
                  (->> @improvements
                       (x/select
                         [x/ALL
                          :improvement/offers
                          x/ALL]))))

(defn subscribe
  [[source & path]]
  (r/reaction
    (x/select-one
      (->> path
           (map (fn [x]
                  (get {:ALL x/ALL} x x))))
      (case source
        :PRIVATE @actor
        :PUBLIC @island))))

(defn set-island-id! [id]
  (when (not= id @island-id)
    (reset! island-id id)
    (reset! island nil)
    (reset! actor nil)
    (reset! public-stats-history '())
    (reset! private-stats-history '())
    (reset! tick-history '())))

(defn offer-yields
  [improvement-id->lot offer]
  (let [offerable (blueprints/offerables (:offer/type offer))]
    (when (productivity/job-offerable? offerable)
      (productivity/offer-yields
        {:island @island
         :lot (improvement-id->lot (:improvement/id (:improvement/_offers offer)))
         :offer offer
         :offerable offerable}))))

(defn tick-history-entry
  [epoch]
  (let [improvement-id->lot (->> (:island/lots @island)
                                 (filter :lot/improvement)
                                 (map (fn [lot]
                                        [(:improvement/id (:lot/improvement lot)) lot]))
                                 (into {}))
        improvement-id->lot-improvement (->> improvement-id->lot
                                             (map (fn [[improvement-id lot]]
                                                    [improvement-id (:lot/improvement lot)]))
                                             (into {}))]
    {:tick/epoch epoch
     :tick/offer-id->utilization (->> @offers
                                      (map (fn [offer]
                                             [(:offer/id offer) (:offer/utilization offer)]))
                                      (into {}))
     :tick/offer-id->yields (->> @offers
                                  (map (fn [offer]
                                         [(:offer/id offer) (offer-yields improvement-id->lot offer)]))
                                       (into {}))
     ;; public lots carry only wild stocks; own improvements carry all of theirs
     :tick/improvement-id->stocks (->> (concat (vals improvement-id->lot-improvement)
                                               @improvements)
                                       (map (fn [improvement]
                                              [(:improvement/id improvement)
                                               (->> (:improvement/stocks improvement)
                                                    (map (fn [stock]
                                                           [(:stock/resource stock) (:stock/amount stock)]))
                                                    (into {}))]))
                                       (into {}))}))

(defn get-island-state []
  (when @island-id
    (ajax/request {:uri "/api/state"
                   :method :get
                   :params (merge {:session-id session-id
                                   :island-id @island-id}
                                  (when (nil? @island)
                                    {:force true}))
                   :on-error (fn [_]
                               (js/setTimeout get-island-state 10000))
                   :on-success (fn [client-state]
                                 (reset! user (:client-state/user client-state))
                                 (reset! actor (:client-state/actor client-state))
                                 (reset! island (:client-state/island client-state))
                                 ;; non-tick db changes also push state; only record newly ticked stats
                                 (let [public-stats (:island/public-stats (:client-state/island client-state))]
                                   (when (and (:sim.out/epoch public-stats)
                                              (not= (:sim.out/epoch public-stats)
                                                    (:sim.out/epoch (first @public-stats-history))))
                                     (swap! public-stats-history
                                            (fn [prev]
                                              (take 60 (conj prev public-stats))))
                                     (swap! private-stats-history
                                            (fn [prev]
                                              (take 360 (conj prev (:actor/private-stats (:client-state/actor client-state))))))
                                     (swap! tick-history
                                            (fn [prev]
                                              (take (* 7 time/ticks-per-day)
                                                    (conj prev (tick-history-entry (:sim.out/epoch public-stats))))))))
                                 (js/setTimeout get-island-state 0))})))

(defonce _watcher
  (add-watch island-id
    ::watcher
    (fn [_ _ old-id new-id]
      ;; start the loop
      (when (nil? old-id)
        (get-island-state)))))
