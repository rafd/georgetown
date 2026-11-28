(ns georgetown.client.ui.app
  (:require
    [bloom.commons.pages :as pages]
    [georgetown.client.ui.map :as map]
    [georgetown.client.ui.toasts :as toasts]))

(def map-page-ids
  #{:page/island
    :page/lot
    :page/citizen
    :page/citizens
    :page/bank
    :page/finances
    :page/flows
    :page/feed
    :page/gazette})

(defn app-view []
  (let [[page-id _] (pages/->args @pages/current-page)]
    [:<>
     ;; map lives outside the page view, so it is not remounted on page change
     (if (contains? map-page-ids page-id)
       [map/page-wrapper [pages/current-page-view]]
       [pages/current-page-view])
     [toasts/toasts-view]]))
