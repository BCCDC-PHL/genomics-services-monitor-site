(ns genomics-services-monitor.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state, data loading and the
  shaping of row data live in `genomics-services-monitor.core`."
  (:require [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [react-resizable-panels :refer [Group Panel Separator]]))

(def ag-grid-react (r/adapt-react-class AgGridReact))

(def palette {:red    "#e6675e"
              :yellow "#f5d76e"
              :green  "#6ade8a"
              :grey   "#919191"})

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

(defn header
  "Page header: title and app version on the left, logo on the right.
  Styled by the .app-header rules in style.css."
  [app-version]
  [:header.app-header
   [:div.app-title
    [:h1 "Genomics Services Monitor"]
    [:span.app-version app-version]]
   [:img {:src "images/logo.svg" :alt "Logo" :height "48px"}]])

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

(defn- flag-style
  "Returns a cellStyle function that colours a cell red when the row's
  `flag-field` is true. The flags are computed into the row data (see
  genomics-services-monitor.core/service-row), so that ag-grid restyles a
  cell when its row's staleness changes."
  [flag-field]
  (fn [^js params]
    (when (some-> params .-data (unchecked-get flag-field) true?)
      (background :red))))

(defn active-state-style
  [^js params]
  (case (.-value params)
    "active" (background :green)
    "inactive" (background :red)
    "unknown" (background :yellow)
    (background :grey)))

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
    :cellStyle active-state-style}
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
    :rowSelection {:mode "singleRow" :checkboxes true}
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
    :rowSelection {:mode "singleRow" :checkboxes true}
    :getRowId (fn [^js params] (.. params -data -row_id))
    :onSelectionChanged on-selection-changed}])

(defn message-view
  "A log entry's message, pretty-printed as JSON."
  [message]
  [:textarea.message-view
   {:value (.stringify js/JSON (clj->js message) nil 2)
    :read-only true
    :spell-check false}])
