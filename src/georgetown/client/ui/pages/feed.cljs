(ns georgetown.client.ui.pages.feed
  (:require
    [bloom.commons.pages :as pages]
    [georgetown.client.state :as state]
    [georgetown.client.ui.events :as events]
    [georgetown.client.ui.map :as map]))

(defn feed-view []
  (let [events (->> (concat (:island/events @state/island)
                            (:actor/events @state/actor))
                    (sort-by (juxt :event/epoch
                                   (fn [event]
                                     (str (:event/id event)))))
                    reverse)]
    [:section
     [:h1 "Feed"]
     [:div {:tw "space-y-1"}
      (doall
        (for [event events]
          ^{:key (:event/id event)}
          [events/row-view event]))]]))

(defn page [_]
  [map/page-wrapper
   [feed-view]])

(pages/register-page!
  {:page/id :page/feed
   :page/view #'page
   :page/path "/island/:island-id/feed"
   :page/parameters {:island-id :uuid}
   :page/on-enter! (fn [[_ {:keys [island-id]}]]
                     (state/set-island-id! island-id))})
