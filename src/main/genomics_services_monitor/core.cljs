(ns genomics-services-monitor.core
  (:require [clojure.string :as str]
            [reagent.core :as r]
            [reagent.dom.client :as rdomc]
            [ag-grid-community :refer [ModuleRegistry AllCommunityModule]]
            [goog.crypt]
            [goog.crypt.Md5]
            [ag-charts-community :as ag-charts-community]
            [genomics-services-monitor.components :as c]
            [genomics-services-monitor.demo :as demo]
            [genomics-services-monitor.history :as history]
            [genomics-services-monitor.requests :as requests]))

(def default-config
  "Used until (or if) data/config.json loads."
  {:refresh-rate-ms 10000
   :max-time-since-last-checked-seconds 300
   :max-time-since-last-active-seconds 300
   :accounts []})

(defonce db (r/atom (merge default-config
                           {:current-time-ms (.getTime (js/Date.))
                            :services-by-account {}
                            :logs-by-service-by-account {}
                            :metrics-by-service-by-account {}
                            :host-metrics []
                            ;; Which tab the bottom panel shows: :log or :resources
                            :bottom-tab :log
                            :history-hours 6})))

(def app-version "v0.6.0")

(def config-url "data/config.json")

;;
;; Helper functions
;;

(defn md5-hash [s]
  (goog.crypt/byteArrayToHex
   (let [md5 (goog.crypt.Md5.)]
     (.update md5 (goog.crypt/stringToUtf8ByteArray s))
     (.digest md5))))

(defn sleep [ms]
  (js/Promise. (fn [resolve] (js/setTimeout resolve ms))))

(defn parse-timestamp
  "Parse a timestamp string in 'YYYY-MM-DD HH:mm:ss' format into a js/Date.
   Interprets the timestamp as local time."
  [ts-str]
  (js/Date. (str/replace ts-str #" " "T")))

(defn timestamp-stale?
  "True if `ts-str` is more than `max-age-seconds` before `current-time-ms`.
  Nil if either is missing, or `ts-str` can't be parsed."
  [current-time-ms ts-str max-age-seconds]
  (when (and current-time-ms ts-str max-age-seconds)
    (let [ts-ms (.getTime (parse-timestamp ts-str))]
      (when-not (js/isNaN ts-ms)
        (> (/ (- current-time-ms ts-ms) 1000) max-age-seconds)))))

;;
;; Data loading
;;
;; Every load goes through `requests/fetch-json!`, which records progress
;; and failures under :requests in the db (see
;; genomics-services-monitor.requests).

(defn config-from-json
  "The db keys set by a parsed config.json. Keys missing from the file
  are left out, so the defaults stay in place."
  [{:keys [accounts
           refresh_rate_ms
           max_time_since_last_checked_seconds
           max_time_since_last_active_seconds
           host_metrics_account]}]
  (cond-> {}
    (string? host_metrics_account) (assoc :host-metrics-account host_metrics_account)
    (sequential? accounts) (assoc :accounts (mapv str accounts))
    (and (number? refresh_rate_ms) (pos? refresh_rate_ms)) (assoc :refresh-rate-ms refresh_rate_ms)
    (number? max_time_since_last_checked_seconds) (assoc :max-time-since-last-checked-seconds max_time_since_last_checked_seconds)
    (number? max_time_since_last_active_seconds) (assoc :max-time-since-last-active-seconds max_time_since_last_active_seconds)))

(defn load-config
  "Load configuration from data/config.json and merge it into the db.
  Returns a promise that resolves once it has loaded (or failed)."
  []
  (requests/fetch-json! db config-url
                        {:label "site configuration (data/config.json)"
                         :valid? map?
                         :on-success #(swap! db merge (config-from-json %))}))

(defn services-url [account]
  (str "data/" account "_services.json"))

(defn records?
  "True if `x` is a sequence of maps, the shape of the services and log files."
  [x]
  (and (sequential? x) (every? map? x)))

(defn load-services
  "Load the services file for `account` and store it in the db."
  [account]
  (requests/fetch-json! db (services-url account)
                        {:label (str "services for account " account)
                         :valid? records?
                         :tags {:kind :services :account account}
                         :on-success #(swap! db assoc-in [:services-by-account account] %)}))

(defn log-url [account service-name]
  (str "data/logs/" account "/" service-name "_log.json"))

(defn load-service-log
  "Load the log for a service and store it in the db. Not every service
  has a log file yet, so a missing one isn't treated as an error."
  [account service-name]
  (requests/fetch-json! db (log-url account service-name)
                        {:label (str "log for " service-name " (" account ")")
                         :valid? records?
                         :optional? true
                         :tags {:kind :log :account account :service-name service-name}
                         :on-success #(swap! db assoc-in [:logs-by-service-by-account account service-name] %)}))

(defn metrics-url
  "Where the collector writes a service's resource usage history, as JSON
  Lines. With `old?`, where versions before that wrote it as a JSON list."
  ([account service-name] (metrics-url account service-name false))
  ([account service-name old?]
   (str "data/metrics/" account "/" service-name "_metrics.json" (when-not old? "l"))))

(defn host-metrics-url
  "Where the collector writes the host's resource usage history (see
  metrics-url)."
  ([account] (host-metrics-url account false))
  ([account old?]
   (str "data/metrics/" account "/host_metrics.json" (when-not old? "l"))))

(defn load-service-metrics
  "Load a service's resource usage history and store it in the db. Older
  collectors don't write one, so a missing file isn't an error."
  [account service-name]
  (requests/fetch-json! db (metrics-url account service-name)
                        {:label (str "resource history for " service-name " (" account ")")
                         :format :jsonl
                         :fallback-url (metrics-url account service-name true)
                         :valid? records?
                         :optional? true
                         :tags {:kind :metrics :account account :service-name service-name}
                         :on-success #(swap! db assoc-in [:metrics-by-service-by-account account service-name] %)}))

(defn load-host-metrics
  "Load the host's resource usage history, from the account configured as
  host_metrics_account, and store it in the db."
  [account]
  (requests/fetch-json! db (host-metrics-url account)
                        {:label (str "host resource history (" account ")")
                         :format :jsonl
                         :fallback-url (host-metrics-url account true)
                         :valid? records?
                         :optional? true
                         :tags {:kind :host-metrics}
                         :on-success #(swap! db assoc :host-metrics %)}))

(defn ^:async poll!
  "Call `f` (which returns a promise), wait for it, then sleep for the
  configured refresh rate, forever. Errors are recorded by the requests
  `f` makes, so they never stop the loop."
  [f]
  (while true
    (try
      (await (f))
      (catch :default e
        (js/console.error "Polling failed" e)))
    (await (sleep (:refresh-rate-ms @db)))))

(defn refresh-services
  "Load the services file for every configured account."
  []
  (swap! db assoc :current-time-ms (.getTime (js/Date.)))
  (js/Promise.all (into-array (map load-services (:accounts @db)))))

(defn load-selected-service
  "Load what the bottom panel shows for the selected service: its log, or
  on the Resource usage tab its history and the host's. The histories can
  be a few hundred KB, so they're only fetched while that tab is open."
  []
  (let [{:keys [selected-service-account selected-service-name bottom-tab host-metrics-account]} @db
        selected? (and selected-service-account selected-service-name)]
    (js/Promise.all
     (into-array
      (cond-> []
        (and selected? (= :log bottom-tab))
        (conj (load-service-log selected-service-account selected-service-name))

        (and selected? (= :resources bottom-tab))
        (conj (load-service-metrics selected-service-account selected-service-name))

        (and host-metrics-account (= :resources bottom-tab))
        (conj (load-host-metrics host-metrics-account)))))))

;;
;; Row data for tables
;;

(defn service-row-id [{:keys [account service_name]}]
  (str account ":" service_name))

(defn check-error-message
  "Explains a failed check, for the Service Status tooltip: when the
  collector last tried, the error, and what the status shown is based on.
  Nil if the last check didn't fail."
  [{:keys [check_error timestamp_check_failed timestamp_checked]} checked-stale?]
  (when (seq check_error)
    (str "The collector couldn't check this service"
         (when timestamp_check_failed (str " (last tried " timestamp_check_failed ")"))
         ":\n" check_error "\n\n"
         (cond
           (not timestamp_checked) "It hasn't been checked successfully yet."
           checked-stale? (str "Its state is unknown: it was last checked successfully at " timestamp_checked ".")
           :else (str "Showing its state from the last successful check, at " timestamp_checked ".")))))

(defn bytes->mb
  "Bytes as megabytes, to one decimal place. Missing values stay missing."
  [n]
  (when (number? n)
    (/ (js/Math.round (/ n 104857.6)) 10)))

(defn resource-usage-description
  "Explains a service's CPU and memory figures, for their tooltips: what
  they cover and where they came from. Nil if there are none."
  [{:keys [memory_bytes num_processes tasks metrics_source]} checked-stale?]
  (when (some? memory_bytes)
    (str (case metrics_source
           "procfs" (str "Added up from /proc over "
                         num_processes (if (= 1 num_processes) " process" " processes")
                         (when tasks (str " (" tasks " threads)"))
                         ". Memory is PSS; CPU is since the previous check.")
           "systemd" (str "Reported by systemd"
                          (when tasks (str " (" tasks " tasks)"))
                          ". CPU is since the previous check.")
           "")
         (when checked-stale? "\nThese are from the last successful check, so may be out of date."))))

(defn service-row
  "A service as shown in the services table. If it hasn't been checked
  recently its state is 'unknown', and stale timestamps are flagged. If
  the collector's last check failed, :check_error_message explains why."
  [{:keys [current-time-ms
           max-time-since-last-checked-seconds
           max-time-since-last-active-seconds]}
   service]
  (let [checked-stale? (boolean (timestamp-stale? current-time-ms (:timestamp_checked service)
                                                  max-time-since-last-checked-seconds))
        active-stale? (boolean (timestamp-stale? current-time-ms (:timestamp_last_active service)
                                                 max-time-since-last-active-seconds))]
    (cond-> (assoc service
                   :row_id (service-row-id service)
                   :timestamp_checked_stale checked-stale?
                   :timestamp_last_active_stale active-stale?
                   :check_error_message (check-error-message service checked-stale?)
                   :memory_mb (bytes->mb (:memory_bytes service))
                   :resource_usage_description (resource-usage-description service checked-stale?))
      checked-stale? (assoc :active_state "unknown"))))

(defn services-row-data [db-state]
  (->> (:accounts db-state)
       (mapcat #(get-in db-state [:services-by-account %]))
       (map #(service-row db-state %))))

(defn source-url
  "Link to `line-num` of a service's Python module on GitHub."
  [service-name module line-num]
  (when (and (seq service-name) (seq module))
    (str "https://github.com/BCCDC-PHL/"
         service-name
         "/blob/main/"
         (str/replace service-name #"-" "_") "/"
         module ".py"
         "#L" line-num)))

(defn log-row-id [{:keys [timestamp message]}]
  (str timestamp "-" (md5-hash (pr-str message))))

(defn selected-service-log [db-state]
  (let [{:keys [selected-service-account selected-service-name]} db-state]
    (get-in db-state [:logs-by-service-by-account selected-service-account selected-service-name])))

(defn event-type
  "A log entry's event type. Plain-string messages have none."
  [{:keys [message]}]
  (when (map? message)
    (get message :event_type "unknown")))

(def standard-log-fields
  "Fields every log entry has, shown as columns (or as the message)."
  #{:timestamp :level :module :function_name :line_num :message})

(defn extra-fields
  "A log entry's fields beyond the standard ones, e.g. an exception
  traceback or values passed with logging's extra=, sorted by name."
  [entry]
  (sort-by key (apply dissoc entry standard-log-fields)))

(defn selected-log-entry
  "The selected log entry, as it appears in the log file, or nil."
  [db-state]
  (when-let [row-id (:selected-log-row-id db-state)]
    (some #(when (= row-id (log-row-id %)) %) (selected-service-log db-state))))

(defn logs-row-data [db-state]
  (let [service-name (:selected-service-name db-state)]
    (map (fn [entry]
           (assoc entry
                  :row_id (log-row-id entry)
                  :event_type (event-type entry)
                  :source_url (source-url service-name (:module entry) (:line_num entry))))
         (selected-service-log db-state))))

;;
;; Loading and empty states
;;

(defn services-no-rows-message [db-state]
  (cond
    (= :error (requests/request-status db-state config-url))
    "The site configuration couldn't be loaded (see the message above)"

    (and (= :ok (requests/request-status db-state config-url))
         (empty? (:accounts db-state)))
    "No accounts are configured in data/config.json"

    (some #(= :error (:status %)) (requests/matching db-state {:kind :services}))
    "Services couldn't be loaded (see the message above)"

    :else "No services"))

(defn services-loading? [db-state]
  (or (= :loading (requests/request-status db-state config-url))
      (requests/loading? db-state {:kind :services})))

(defn selected-log-url [db-state]
  (let [{:keys [selected-service-account selected-service-name]} db-state]
    (when (and selected-service-account selected-service-name)
      (log-url selected-service-account selected-service-name))))

(defn logs-no-rows-message [db-state]
  (if-let [url (selected-log-url db-state)]
    (case (requests/request-status db-state url)
      :missing (str "No log file found for " (:selected-service-name db-state))
      :error "The log couldn't be loaded (see the message above)"
      "No log entries")
    "Select a service to see its log"))

(defn logs-loading? [db-state]
  (= :loading (some->> (selected-log-url db-state) (requests/request-status db-state))))

;;
;; Event handlers
;;

(defn service-selected
  "Selection handler for the services table: show the selected service's log."
  [^js e]
  (when (not= "rowDataChanged" (.-source e))
    (let [{:keys [service_name account]} (first (c/selected-rows e))]
      (when (and service_name account)
        (swap! db assoc
               :selected-service-name service_name
               :selected-service-account account
               :selected-log-row-id nil)
        (load-selected-service)))))

(defn restore-service-selection
  "Select the service recorded in the db once the services grid has rows.
  The grid forgets its selection when it remounts (in development, Reagent
  remounts the whole app on every hot reload)."
  [^js e]
  (let [{:keys [selected-service-account selected-service-name]} @db]
    (when (and selected-service-account selected-service-name)
      (some-> (.getRowNode (.-api e) (service-row-id {:account selected-service-account
                                                      :service_name selected-service-name}))
              (.setSelected true)))))

(defn log-selected
  "Selection handler for the logs table: show the selected entry's message."
  [^js e]
  (when (not= "rowDataChanged" (.-source e))
    (swap! db assoc :selected-log-row-id (:row_id (first (c/selected-rows e))))))

;;
;; Freshness
;;

(defn collector-ran-ms
  "When the collector last ran for an account, in ms: the latest
  timestamp_checked in its services file, or nil if there's none."
  [services]
  (let [times (keep #(when-let [ts (:timestamp_checked %)]
                       (let [ms (.getTime (parse-timestamp ts))]
                         (when-not (js/isNaN ms) ms)))
                    services)]
    (when (seq times) (apply max times))))

(defn data-freshness
  "Props for components/data-freshness. Each time is the oldest across
  the configured accounts, since the page is only as fresh as its
  stalest part."
  [db-state]
  (let [accounts (:accounts db-state)
        fetched (map #(get-in db-state [:requests (services-url %) :fetched-at]) accounts)
        collector-by-account (into {} (for [a accounts]
                                        [a (collector-ran-ms (get-in db-state [:services-by-account a]))]))
        oldest (fn [xs] (when (and (seq xs) (every? some? xs)) (apply min xs)))]
    {:fetched-ms (oldest fetched)
     :collector-ms (oldest (vals collector-by-account))
     :collector-by-account collector-by-account
     ;; A couple of missed polls is fine; more means the site has lost
     ;; touch with the server.
     :max-fetch-age-ms (* 3 (:refresh-rate-ms db-state))
     :max-collector-age-ms (* 1000 (:max-time-since-last-checked-seconds db-state))}))

(defn select-bottom-tab! [tab]
  (swap! db assoc :bottom-tab tab)
  (load-selected-service))

(defn select-history-hours! [hours]
  (swap! db assoc :history-hours hours))

;;
;; Resource usage charts
;;

(defn resource-usage-props
  "Props for components/resource-usage."
  [db-state]
  (let [{:keys [selected-service-account selected-service-name history-hours
                host-metrics-account host-metrics current-time-ms]} db-state
        now current-time-ms
        samples (get-in db-state [:metrics-by-service-by-account selected-service-account selected-service-name])
        metrics-status (when selected-service-name
                         (requests/request-status db-state (metrics-url selected-service-account selected-service-name)))
        host-status (when host-metrics-account
                      (requests/request-status db-state (host-metrics-url host-metrics-account)))]
    {:hours history-hours
     :hour-options [1 6 24]
     :on-select-hours select-history-hours!
     :window [(- now (* history-hours 3600 1000)) now]
     :service-name selected-service-name
     :service-points (history/service-points samples now history-hours)
     :restart-times (history/restart-times samples now history-hours)
     :service-message (cond
                        (not selected-service-name) "Select a service to see its history"
                        (= :loading metrics-status) "Loading…"
                        (= :missing metrics-status) (str "No history recorded for " selected-service-name)
                        (= :error metrics-status) "The history couldn't be loaded (see the message above)"
                        (empty? (history/in-window samples now history-hours))
                        (str "No samples for " selected-service-name " in the last " history-hours " h"))
     :host-points (history/host-points host-metrics now history-hours)
     :cpus (history/latest-cpus host-metrics)
     :host-message (cond
                     (not host-metrics-account) "Host figures aren't configured (see host_metrics_account in data/config.json)"
                     (= :loading host-status) "Loading…"
                     (= :missing host-status) "No host history recorded (run one collector with --host-metrics)"
                     (= :error host-status) "The host history couldn't be loaded (see the message above)"
                     (empty? (history/in-window host-metrics now history-hours))
                     (str "No host samples in the last " history-hours " h"))}))

(defn dismiss-error! [url]
  (swap! db requests/dismiss url))

;;
;; Layout
;;
;; The page is a flex column (.app in style.css): the header and any error
;; banner take the height they need and .app-body fills the rest. Inside the
;; body, resizable panels put the services table on top. Beneath it, tabs
;; switch between the selected service's log (with the selected entry's
;; message beside it) and charts of its resource usage and the host's.
;; Each panel has its own error boundary, so a rendering bug in one leaves
;; the others working.

(defn app
  "Root component."
  []
  (let [db-state @db]
    [:div.app
     [c/header app-version [c/data-freshness (data-freshness db-state)]]
     (when demo/ENABLED
       [c/demo-banner {:repo-url demo/repo-url :collector-url demo/collector-url}])
     [c/error-banner {:errors (requests/errors db-state)
                      :on-dismiss dismiss-error!}]
     [:div.app-body
      [c/panel-group {:orientation "vertical" :style {:height "100%"}}

       [c/panel {:id "services" :defaultSize "50" :minSize "15"}
        [c/error-boundary
         [c/services-table {:row-data (services-row-data db-state)
                            :loading? (services-loading? db-state)
                            :no-rows-message (services-no-rows-message db-state)
                            :on-first-data-rendered restore-service-selection
                            :on-selection-changed service-selected}]]]

       [c/resize-handle]

       [c/panel {:id "details" :minSize "15"}
        [c/tabs {:selected (:bottom-tab db-state)
                 :on-select select-bottom-tab!
                 :tabs [[:log "Log"] [:resources "Resource usage"]]}
         (case (:bottom-tab db-state)
           :resources
           [c/error-boundary
            [c/resource-usage (resource-usage-props db-state)]]

           [c/panel-group {:orientation "horizontal"}
            [c/panel {:id "log-entries" :defaultSize "50" :minSize "20"}
             [c/error-boundary
              [c/logs-table {:row-data (logs-row-data db-state)
                             :loading? (logs-loading? db-state)
                             :no-rows-message (logs-no-rows-message db-state)
                             :on-selection-changed log-selected}]]]
            [c/resize-handle]
            [c/panel {:id "message" :minSize "15"}
             [c/error-boundary
              (let [entry (selected-log-entry db-state)]
                [c/log-entry-view {:entry entry
                                   :extra-fields (extra-fields entry)}])]]])]]]]]))

;;

(defonce root
  (when (exists? js/document)
    (rdomc/create-root (.getElementById js/document "app"))))

(defn render
  "Render the app into the root app div."
  []
  (rdomc/render root [app]))

(defn ^:dev/after-load re-render
  "Hot-reload hook called by shadow-cljs after code changes.
  Re-renders from root so that new component definitions take effect.
  State is preserved because it lives in `defonce` app state db atom."
  []
  (render))

(defn ^:async ^:export init!
  "Exported entry point called by shadow-cljs on page load."
  []
  (.registerModules ModuleRegistry #js [AllCommunityModule])
  (.registerModules ag-charts-community/ModuleRegistry #js [ag-charts-community/AllCommunityModule])
  (when demo/ENABLED
    (demo/start! (:refresh-rate-ms default-config)))
  (render)
  (await (load-config))
  (poll! refresh-services)
  (poll! load-selected-service))

(comment
  @db
  (tap> @db))
