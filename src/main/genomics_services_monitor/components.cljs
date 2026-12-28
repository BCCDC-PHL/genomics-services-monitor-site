(ns genomics-services-monitor.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state, data loading and the
  shaping of row data live in `genomics-services-monitor.core`."
  (:require [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [ag-charts-react :refer [AgCharts]]
            [react-resizable-panels :refer [Group Panel Separator]]))

(def ag-grid-react (r/adapt-react-class AgGridReact))

(def ag-charts (r/adapt-react-class AgCharts))

(def palette {:red    "#e6675e"
              :yellow "#f5d76e"
              :green  "#6ade8a"
              :blue   "#9ec9f5"
              :grey   "#919191"})

;; Time since an update
;;
;; `now-ms` ticks every second so "updated 5 s ago" counts up without
;; re-rendering the rest of the app. Only components that deref it
;; re-render.

(defonce now-ms
  (let [a (r/atom (js/Date.now))]
    (when (exists? js/window)
      (js/setInterval #(reset! a (js/Date.now)) 1000))
    a))

(defn format-age
  "A duration in milliseconds as a short human-readable age, e.g. \"5 s\",
  \"3 min\", \"2 h\", \"4 d\". Negative durations (clock skew) count as 0."
  [ms]
  (let [s (max 0 (js/Math.floor (/ ms 1000)))]
    (cond
      (< s 60) (str s " s")
      (< s 3600) (str (js/Math.floor (/ s 60)) " min")
      (< s 86400) (str (js/Math.floor (/ s 3600)) " h")
      :else (str (js/Math.floor (/ s 86400)) " d"))))

;; Resizable layout
;;
;; Thin wrappers around react-resizable-panels. A `panel-group` lays out its
;; `panel` children in a row (:orientation "horizontal") or column
;; ("vertical"); put a `resize-handle` between panels to let users drag
;; the boundary. Panel sizes given as strings are percentages.

(def panel-group (r/adapt-react-class Group))

(def ^:private panel* (r/adapt-react-class Panel))

(defn panel
  "A resizable panel. Its content is given the panel's full height so
  tables inside can size themselves with height: 100%."
  [props & children]
  (into [panel* (update props :style #(merge {:height "100%"} %))] children))

(def separator (r/adapt-react-class Separator))

(defn resize-handle []
  [separator {:className "resize-handle"}])

;; Header

(defn data-freshness
  "How recently the site fetched the services files, and when the collector
  last checked the services, counting up every second. Turns amber when
  either is older than expected.

    :fetched-ms        when the services were last fetched (oldest account)
    :collector-ms      when the collector last ran (oldest account)
    :collector-by-account  {account ms}, listed in the tooltip
    :max-fetch-age-ms  older than this, the site has stopped updating
    :max-collector-age-ms  older than this, the collector has stopped"
  [{:keys [fetched-ms collector-ms collector-by-account max-fetch-age-ms max-collector-age-ms]}]
  (let [now @now-ms
        fetch-age (when fetched-ms (- now fetched-ms))
        collector-age (when collector-ms (- now collector-ms))
        fetch-stale? (and fetch-age (> fetch-age max-fetch-age-ms))
        collector-stale? (and collector-age (> collector-age max-collector-age-ms))]
    [:div.data-freshness
     {:title (str "The site fetches the services files every refresh, and the "
                  "collector checks each service on its own schedule."
                  (apply str (for [[account ms] (sort collector-by-account)]
                               (str "\nCollector last ran for " account ": "
                                    (if ms (str (format-age (- now ms)) " ago") "never")))))}
     (if fetch-age
       [:span {:class (when fetch-stale? "stale")}
        "Site updated " (format-age fetch-age) " ago"]
       [:span "Loading\u2026"])
     (when collector-age
       [:span {:class (when collector-stale? "stale")}
        "Collector last ran " (format-age collector-age) " ago"])]))

(defn header
  "Page header: title and app version on the left, then `status` (e.g.
  data-freshness) and the logo on the right. Styled by the .app-header
  rules in style.css."
  [app-version status]
  [:header.app-header
   [:div.app-title
    [:h1 "Genomics Services Monitor"]
    [:span.app-version app-version]]
   [:div.app-header-right
    status
    [:img {:src "images/logo.svg" :alt "Logo" :height "48px"}]]])

;; Demo

(defn demo-banner
  "Says that the page is a demo, with made-up data, and links to the code."
  [{:keys [repo-url collector-url]}]
  [:div.demo-banner {:role "note"}
   [:strong "Demo: "]
   "these services and their data are made up, and generated in your browser as the "
   [:a {:href collector-url :target "_blank" :rel "noopener noreferrer"} "collector"]
   " would write them on a real server. "
   [:a {:href repo-url :target "_blank" :rel "noopener noreferrer"} "Source on GitHub"]])

;; Errors

(defn error-banner
  "Lists data files that failed to load, each with Retry and Dismiss.
  `errors` is a seq of [url request] pairs (see
  genomics-services-monitor.requests/errors). Renders nothing when there
  are no errors."
  [{:keys [errors on-dismiss]}]
  (when (seq errors)
    [:div.error-banner {:role "alert"}
     (for [[url {:keys [label message retry]}] errors]
       ^{:key url}
       [:div.error-banner-item
        [:span [:strong "Couldn't load " label ": "] message]
        [:span.error-banner-actions
         [:button {:on-click retry} "Retry"]
         [:button {:on-click #(on-dismiss url) :aria-label "Dismiss"} "×"]]])]))

(def error-boundary
  "Catches errors thrown while rendering its children, so a bug in one panel
  shows a message there instead of blanking the whole page.

  The error has to live in React state set by getDerivedStateFromError:
  React re-renders the boundary straight after that, before
  componentDidCatch runs, so anything set later is too late."
  (r/create-class
   {:display-name "ErrorBoundary"
    :get-derived-state-from-error (fn [e] #js {:error e})
    :component-did-catch (fn [_this e _info]
                           (js/console.error "Render error caught by boundary" e))
    :reagent-render
    (fn [& children]
      (let [^js this (r/current-component)
            ^js state (.-state this)
            error (when state (.-error state))]
        (if error
          [:div.panel-error
           [:p [:strong "Something went wrong displaying this panel."]]
           [:p.panel-error-detail (str (or (ex-message error) (.-message ^js error) error))]
           [:button {:on-click #(.setState this #js {:error nil})} "Try again"]]
          (into [:<>] children))))}))

;; Tables

(def default-col-def
  {:minWidth 100
   :sortable true
   :resizable true
   :filter "agTextColumnFilter"
   :floatingFilter true})

(defn- table
  "An ag-grid table that fills its container. `opts` is merged over the
  defaults shared by every table on the page. `loading?` shows ag-grid's
  loading overlay; `no-rows-message` is shown when there are no rows;
  `on-first-data-rendered` is called with the grid event once rows appear."
  [{:keys [loading? no-rows-message on-first-data-rendered]} opts]
  [:div.table {:class "ag-theme-balham"}
   ;; ag-grid's own no-rows overlay doesn't update when its text changes
   ;; while it's showing, so the message is drawn here instead.
   (when (and (not loading?) (empty? (:rowData opts)))
     [:div.table-message (or no-rows-message "No rows")])
   [ag-grid-react
    (merge {:loading (boolean loading?)
            :suppressNoRowsOverlay true
            :defaultColDef default-col-def
            :theme "legacy"
            :pagination false
            :enableCellTextSelection true
            :onFirstDataRendered (fn [^js e]
                                   (.sizeColumnsToFit (.-api e))
                                   (when on-first-data-rendered (on-first-data-rendered e)))
            :onGridSizeChanged (fn [^js e] (.sizeColumnsToFit (.-api e)))}
           opts)]])

(defn selected-rows
  "The selected rows of the grid that raised event `e`, as Clojure maps."
  [^js e]
  (map (fn [^js node] (js->clj (.-data node) :keywordize-keys true))
       (.getSelectedNodes (.-api e))))

(defn- background [color]
  #js {:backgroundColor (palette color)})

(defn flag-style
  "Returns a cellStyle function that colours a cell red when the row's
  `flag-field` is true. The flags are computed into the row data (see
  genomics-services-monitor.core/service-row), so that ag-grid restyles a
  cell when its row's staleness changes.

  An unflagged cell gets an explicitly empty background, not nil: ag-grid
  ignores a nil style, which would leave a once-red cell red for good."
  [flag-field]
  (fn [^js params]
    (if (some-> params .-data (unchecked-get flag-field) true?)
      (background :red)
      #js {:backgroundColor ""})))

(defn active-state-style
  "Colours a systemd ActiveState. \"unknown\" is set by the site when the
  collector hasn't checked the service recently."
  [^js params]
  (case (.-value params)
    "active" (background :green)
    ("inactive" "failed") (background :red)
    ("activating" "deactivating" "reloading") (background :blue)
    "unknown" (background :yellow)
    (background :grey)))

(defn- status-cell-renderer
  "The service's state, with a warning marker when the collector's last
  check of it failed. Hovering the cell explains the failure."
  [^js params]
  (let [message (some-> params .-data .-check_error_message)]
    (r/as-element
     [:span.status-cell {:title message}
      (.-value params)
      (when message
        [:span.check-error-marker {:aria-label "The last check of this service failed"}
         "\u26a0"])])))

(def ^:private number-format
  (memoize (fn [decimals]
             (js/Intl.NumberFormat. js/undefined #js {:minimumFractionDigits decimals
                                                      :maximumFractionDigits decimals}))))

(defn- number-formatter
  "A valueFormatter showing numbers with thousands separators and
  `decimals` decimal places. Missing values stay blank."
  [decimals]
  (fn [^js params]
    (let [v (.-value params)]
      (if (number? v) (.format (number-format decimals) v) ""))))

(defn- numeric-cell-class
  "A cellClass for a numeric column that adds `extra-class` when
  `(pred params)` is true. A column's own cellClass replaces its type's,
  so this keeps numericColumn's right alignment."
  [pred extra-class]
  (fn [^js params]
    (if (pred params)
      #js ["ag-right-aligned-cell" extra-class]
      "ag-right-aligned-cell")))

(def ^:private stale-metric-class
  "Greys out CPU and memory figures when the service hasn't been checked
  recently, since they're out of date."
  (numeric-cell-class #(some-> ^js % .-data .-timestamp_checked_stale true?) "stale-metric"))

(def services-table-column-defs
  [{:field "service_name"
    :headerName "Service Name"
    :minWidth 180}
   {:field "account"
    :headerName "Account"
    :minWidth 180
    :sort "asc"}
   {:field "active_state"
    :headerName "Service Status"
    :minWidth 180
    :cellStyle active-state-style
    :cellRenderer status-cell-renderer}
   {:field "memory_mb"
    :headerName "Memory (MB)"
    :headerTooltip "Current memory use"
    :type "numericColumn"
    :minWidth 110
    :filter "agNumberColumnFilter"
    :valueFormatter (number-formatter 1)
    :cellClass stale-metric-class
    :tooltipField "resource_usage_description"}
   {:field "cpu_percent"
    :headerName "CPU (%)"
    :headerTooltip "CPU use since the previous check, as a percentage of one core (so it can be over 100)"
    :type "numericColumn"
    :minWidth 90
    :filter "agNumberColumnFilter"
    :valueFormatter (number-formatter 1)
    :cellClass stale-metric-class
    :tooltipField "resource_usage_description"}
   {:field "n_restarts"
    :headerName "Restarts"
    :headerTooltip "How many times systemd has restarted the service since it was started"
    :type "numericColumn"
    :minWidth 90
    :filter "agNumberColumnFilter"
    :cellClass (numeric-cell-class #(pos? (.-value ^js %)) "restarted")}
   {:field "timestamp_started"
    :headerName "Timestamp Started"
    :minWidth 180}
   {:field "timestamp_checked"
    :headerName "Timestamp Last Checked"
    :minWidth 180
    :cellStyle (flag-style "timestamp_checked_stale")}
   {:field "timestamp_last_active"
    :headerName "Timestamp Last Active"
    :minWidth 180
    :cellStyle (flag-style "timestamp_last_active_stale")}])

(defn services-table
  "Services across all accounts. One service may be selected at a time.
  Also takes :loading?, :no-rows-message and :on-first-data-rendered
  (see `table`)."
  [{:keys [row-data on-selection-changed] :as props}]
  [table props
   {:columnDefs services-table-column-defs
    :rowData row-data
    :rowSelection {:mode "singleRow" :checkboxes true :enableClickSelection true}
    :getRowId (fn [^js params] (.. params -data -row_id))
    :onSelectionChanged on-selection-changed}])

(defn- colored-tag
  "`content` as a coloured token, coloured by `color-by-tag` (tag string ->
  colour), or `default-color` for tags not in it."
  [content color-by-tag default-color]
  [:span.colored-tag {:style {:background-color (get color-by-tag content default-color)}}
   (str content)])

(def level-colors
  {"DEBUG"    (palette :grey)
   "INFO"     (palette :green)
   "WARNING"  (palette :yellow)
   "ERROR"    (palette :red)
   "CRITICAL" (palette :red)})

(defn- level-cell-renderer [^js params]
  (r/as-element [colored-tag (.-value params) level-colors (palette :grey)]))

(defn- line-num-cell-renderer
  "Links a line number to the source on GitHub, using the row's source_url."
  [^js params]
  (let [line-num (.-value params)
        url (some-> params .-data .-source_url)]
    (r/as-element
     (if url
       [:a {:href url :target "_blank" :rel "noopener noreferrer"} line-num]
       [:span line-num]))))

(def logs-table-column-defs
  [{:field "timestamp"
    :headerName "Timestamp"
    :minWidth 180
    :sort "desc"}
   {:field "level"
    :headerName "Level"
    :minWidth 120
    :cellRenderer level-cell-renderer}
   {:field "module"
    :headerName "Module"
    :minWidth 120}
   {:field "function_name"
    :headerName "Function"
    :minWidth 180}
   {:field "line_num"
    :headerName "Line Number"
    :minWidth 96
    :filter "agNumberColumnFilter"
    :cellRenderer line-num-cell-renderer}
   {:field "event_type"
    :headerName "Event Type"
    :minWidth 180}])

(defn logs-table
  "Log entries for the selected service. Selecting an entry shows its
  message. Also takes :loading?, :no-rows-message and
  :on-first-data-rendered (see `table`)."
  [{:keys [row-data on-selection-changed] :as props}]
  [table props
   {:columnDefs logs-table-column-defs
    :rowData row-data
    :rowSelection {:mode "singleRow" :checkboxes true :enableClickSelection true}
    :getRowId (fn [^js params] (.. params -data -row_id))
    :onSelectionChanged on-selection-changed}])

(defn- pretty
  "Strings as they are (so tracebacks keep their line breaks), anything
  else as indented JSON."
  [v]
  (if (string? v)
    v
    (.stringify js/JSON (clj->js v) nil 2)))

(defn log-entry-view
  "The selected log entry: its message, then any fields beyond the standard
  ones (`extra-fields`, e.g. an exception traceback or values passed with
  logging's extra=), each under its name. `entry` is nil when nothing is
  selected."
  [{:keys [entry extra-fields]}]
  [:div.log-entry-view
   (if-not entry
     [:p.log-entry-empty "Select a log entry to see its message"]
     (into [:<>
            [:section
             [:h3 "message"]
             [:pre (pretty (:message entry))]]]
           (for [[k v] extra-fields]
             ^{:key k}
             [:section
              [:h3 (name k)]
              [:pre (pretty v)]])))])

;; Tabs

(defn tabs
  "A row of tabs above `content`, which fills the rest of the height.
  `tabs` is a seq of [key label]; `selected` is the selected key."
  [{:keys [tabs selected on-select]} content]
  [:div.tabs
   [:div.tab-bar {:role "tablist"}
    (for [[k label] tabs]
      ^{:key k}
      [:button.tab {:role "tab"
                    :type "button"
                    :aria-selected (= k selected)
                    :class (when (= k selected) "selected")
                    :on-click #(on-select k)}
       label])]
   [:div.tab-content {:role "tabpanel"} content]])

;; Resource usage charts

(def chart-colors
  {:service "#004a87"
   :used "#004a87"
   :total "#919191"
   :swap "#e6675e"
   :load "#e69b00"})

(defn- history-chart
  "A line chart of `points` (maps with :time in ms) over the time window
  `[start end]` (ms), so that every chart lines up. `series` is a seq of
  {:y-key :y-name :color :dashed?}. `markers` are times (ms) to mark
  with a vertical line labelled `marker-label`."
  [{:keys [title points series window markers marker-label y-max]}]
  (let [[start end] window]
    [:div.history-chart
     [ag-charts
      {:style {:height "100%" :width "100%"}
       :options {:data (map #(update % :time (fn [t] (js/Date. t))) points)
                 :animation {:enabled false}
                 ;; ag-charts won't otherwise draw smaller than 300x300,
                 ;; which overflows the panel when it's short.
                 :minHeight 80
                 :minWidth 200
                 :title {:text title :fontSize 13}
                 :padding {:top 4 :right 12 :bottom 4 :left 4}
                 :legend {:enabled (> (count series) 1) :position "top" :item {:marker {:size 8}}}
                 :series (for [{:keys [y-key y-name color dashed?]} series]
                           (cond-> {:type "line"
                                    :xKey "time"
                                    :yKey (name y-key)
                                    :yName y-name
                                    :stroke color
                                    :strokeWidth 1.5
                                    :marker {:enabled false}}
                             dashed? (assoc :lineDash [4 4])))
                 :axes {:x {:type "time"
                            :position "bottom"
                            :min (js/Date. start)
                            :max (js/Date. end)
                            :crossLines (for [m markers]
                                          {:type "line"
                                           :value (js/Date. m)
                                           :stroke (palette :red)
                                           :lineDash [3 3]
                                           :label {:text marker-label :placement "top" :fontSize 10}})}
                        :y (cond-> {:type "number" :position "left" :min 0}
                             y-max (assoc :max y-max))}}}]]))

(defn- chart-message [message]
  [:div.history-chart.history-chart-message message])

(defn resource-usage
  "Charts of the selected service's memory and CPU use beside the host's,
  over the chosen number of hours. Props come from
  genomics-services-monitor.core/resource-usage-props."
  [{:keys [hours hour-options on-select-hours window
           service-name service-points restart-times service-message
           host-points cpus host-message]}]
  [:div.resource-usage
   [:div.resource-usage-toolbar
    [:span "Last"]
    (for [h hour-options]
      ^{:key h}
      [:button {:type "button"
                :class (when (= h hours) "selected")
                :on-click #(on-select-hours h)}
       (str h " h")])
    (when (seq restart-times)
      [:span.resource-usage-note "Dashed red lines mark restarts"])]
   [:div.resource-usage-charts
    [:div.resource-usage-column
     [:h3 (or service-name "Service")]
     (if service-message
       [chart-message service-message]
       [:<>
        [history-chart {:title "Memory (MB)"
                        :points service-points
                        :series [{:y-key :memory_mb :y-name "Memory (MB)" :color (chart-colors :service)}]
                        :window window
                        :markers restart-times
                        :marker-label "restart"}]
        [history-chart {:title "CPU (% of one core)"
                        :points service-points
                        :series [{:y-key :cpu_percent :y-name "CPU (%)" :color (chart-colors :service)}]
                        :window window
                        :markers restart-times
                        :marker-label "restart"}]])]
    [:div.resource-usage-column
     [:h3 "Host"]
     (if host-message
       [chart-message host-message]
       [:<>
        [history-chart {:title "Memory (GB)"
                        :points host-points
                        :series [{:y-key :memory_used_gb :y-name "Used" :color (chart-colors :used)}
                                 {:y-key :memory_total_gb :y-name "Total" :color (chart-colors :total) :dashed? true}
                                 {:y-key :swap_used_gb :y-name "Swap used" :color (chart-colors :swap)}]
                        :window window}]
        [history-chart {:title (str "CPU (% of all " (or cpus "") " CPUs)")
                        :points host-points
                        :series [{:y-key :cpu_percent :y-name "CPU busy" :color (chart-colors :used)}
                                 {:y-key :load_percent :y-name "Load (1 min, % of CPUs)" :color (chart-colors :load)}]
                        :window window}]])]]])
