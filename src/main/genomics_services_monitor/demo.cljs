(ns genomics-services-monitor.demo
  "Demo mode, for the public demo on GitHub Pages: the site generates its
  data in the browser (see genomics-services-monitor.demo-data) instead
  of fetching the collector's files, and moves it on every refresh as the
  collector would, so it's always current.

  Turned on in the :demo build with the ENABLED closure define."
  (:require [clojure.string :as str]
            [genomics-services-monitor.demo-data :as demo-data]
            [genomics-services-monitor.requests :as requests]))

(goog-define ENABLED false)

(def repo-url "https://github.com/BCCDC-PHL/genomics-services-monitor-site")

(def collector-url "https://github.com/BCCDC-PHL/genomics-services-monitor")

(defonce state (atom nil))

(defn respond
  "What fetching `url` (e.g. \"data/config.json\") would return."
  [url]
  (let [path (str/replace-first url #"^data/" "")]
    (if-let [contents (get-in @state [:files path])]
      {:status 200 :body contents}
      {:status 404})))

(defn start!
  "Generate the demo data, serve it in place of fetches, and move it on
  every `interval-ms`, like the collector's scans."
  [interval-ms]
  (when-not @state
    (reset! state (demo-data/initial-state (js/Date.now) {}))
    (js/setInterval #(swap! state demo-data/tick (js/Date.now) {}) interval-ms))
  (reset! requests/local-source respond))
