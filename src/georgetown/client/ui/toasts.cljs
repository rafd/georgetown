(ns georgetown.client.ui.toasts
  (:require
    [reagent.core :as r]
    [georgetown.client.state :as state]
    [georgetown.client.ui.events :as events]))

(def max-toasts 5)

(def toast-duration-ms 6000)

(defonce toasts (r/atom []))

;; nil until first load, so the backlog does not toast
(defonce seen-event-ids (atom nil))

(defn dismiss! [event-id]
  (swap! toasts
         (fn [current]
           (->> current
                (remove (fn [event]
                          (= event-id (:event/id event))))
                vec))))

(defn current-events []
  (concat (:island/events @state/island)
          (:actor/events @state/actor)))

(defn detect-new-events! []
  (let [events (current-events)]
    (if (nil? @seen-event-ids)
      (when (seq events)
        (reset! seen-event-ids (set (map :event/id events))))
      (let [new-events (->> events
                            (remove (fn [event]
                                      (contains? @seen-event-ids (:event/id event))))
                            (sort-by :event/epoch))]
        (when (seq new-events)
          (swap! seen-event-ids into (map :event/id new-events))
          (swap! toasts
                 (fn [current]
                   (->> (concat current new-events)
                        (take-last max-toasts)
                        vec)))
          (doseq [event new-events]
            (js/setTimeout (fn []
                             (dismiss! (:event/id event)))
                           toast-duration-ms)))))))

(defonce _watchers
  (do
    ;; island only: each push resets actor before island, so island sees both
    (add-watch state/island ::island
               (fn [_ _ _ _]
                 (detect-new-events!)))
    (add-watch state/island-id ::island-id
               (fn [_ _ old-id new-id]
                 (when (not= old-id new-id)
                   (reset! seen-event-ids nil)
                   (reset! toasts []))))))

(defn toast-view [event]
  [:div {:tw "pointer-events-auto bg-white shadow rounded px-2 py-1 max-w-sm cursor-pointer"
         :on-click (fn [_]
                     (dismiss! (:event/id event)))}
   [events/row-view event]])

(defn toasts-view []
  [:div {:tw "fixed bottom-2 left-2 z-50 flex flex-col gap-1 pointer-events-none"}
   (for [event @toasts]
     ^{:key (:event/id event)}
     [toast-view event])])
