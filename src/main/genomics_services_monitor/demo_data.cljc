(ns genomics-services-monitor.demo-data
  "Made-up data for development and the public demo, in the shape the
  collector (github.com/BCCDC-PHL/genomics-services-monitor) writes.

  Shared by scripts/generate-dev-data.clj, which writes it to
  resources/public/data for local development, and the demo build of the
  site, which generates it in the browser in place of fetching files.

  The data is a state map: {:files {path data} :last-sample-ms ms}, where
  each path is relative to the data directory (e.g.
  \"analysis_services.json\" or \"logs/analysis/x_log.json\").
  `initial-state` makes it, and `tick` moves it on as the collector would
  on each scan: services re-checked, busy services logging, and a resource
  usage sample a minute. All times are relative to the `now` passed in
  (epoch ms), and timestamps are written in local time, as the collector
  does.

  The services cover each state the site handles: active, inactive,
  failed, activating, an idle service, two whose checks are failing (one
  recently, one for long enough that it's shown as unknown), one with no
  version and one with no log file. Running services have CPU and memory
  figures, as the collector reads them from /proc on cgroups v1, and a
  couple have been restarted by systemd. Each has 24 hours of resource
  usage history, as does the host.

  Logs come in the two formats the services use. Newer services
  (JSONFormatter in logging_config.py) sometimes log a plain-string
  message, add an `exception` traceback to some errors and occasionally an
  extra= field. Older services (:old-style?, a logging.basicConfig format
  string) only ever get as far as the site with a JSON message and the
  standard fields, since the collector drops their traceback lines and
  string messages as invalid JSON.

  `version` isn't written by the collector yet; it's included for the
  planned version column."
  (:require [clojure.string :as str])
  #?(:clj (:import [java.time Instant LocalDateTime ZoneId])))

;;
;; Time
;;

#?(:clj (def ^:dynamic *zone*
          "The timezone timestamps are written in. The site reads them as the
          browser's local time."
          (ZoneId/systemDefault)))

(def minute-ms 60000)

(defn minutes-ago [now m] (- now (* m minute-ms)))

(defn- pad [n width]
  (let [s (str n)]
    (str (apply str (repeat (- width (count s)) "0")) s)))

(defn- local-time-parts
  "[year month day hour minute second millisecond] of `ms` in local time."
  [ms]
  #?(:clj (let [t (LocalDateTime/ofInstant (Instant/ofEpochMilli (long ms)) *zone*)]
            [(.getYear t) (.getMonthValue t) (.getDayOfMonth t)
             (.getHour t) (.getMinute t) (.getSecond t) (quot (.getNano t) 1000000)])
     :cljs (let [d (js/Date. ms)]
             [(.getFullYear d) (inc (.getMonth d)) (.getDate d)
              (.getHours d) (.getMinutes d) (.getSeconds d) (.getMilliseconds d)])))

(defn service-ts
  "'YYYY-MM-DD HH:mm:ss', as in the collector's services and metrics files."
  [ms]
  (let [[y mo d h mi s] (local-time-parts ms)]
    (str y "-" (pad mo 2) "-" (pad d 2) " " (pad h 2) ":" (pad mi 2) ":" (pad s 2))))

(defn log-ts
  "'YYYY-MM-DDTHH:mm:ss.SSS', as the services' loggers write."
  [ms]
  (let [[y mo d h mi s milli] (local-time-parts ms)]
    (str y "-" (pad mo 2) "-" (pad d 2) "T" (pad h 2) ":" (pad mi 2) ":" (pad s 2) "." (pad milli 3))))

(defn- round-1 [x] (/ (Math/round (* 10.0 x)) 10.0))

(defn- noise
  "A random factor within `spread` of 1."
  [spread]
  (+ (- 1 spread) (* 2 spread (rand))))

;;
;; Services
;;

(def services
  "Each service's state. Times are minutes before now. :checked nil means
  the collector checks it on every scan; a number means it stopped
  checking that long ago. :check-error means the collector is trying but
  its checks fail, so it writes check_error with the time of the failed
  attempt (and leaves timestamp_checked alone). :usage is [memory-mb
  cpu-percent processes threads], and :pattern shapes its history."
  [{:account "analysis" :service_name "auto-fastq-symlink" :version "0.1.1" :usage [62 0.4 1 2] :pattern :periodic
    :active_state "active" :started (* 60 24 3) :last-active 0}
   {:account "analysis" :service_name "auto-irida-upload-staging" :version "1.0.0" :usage [85 0.1 1 3]
    :active_state "active" :started (* 60 24 12) :last-active 25}
   {:account "analysis" :service_name "auto-nanopore-run-qc-check" :version "0.1.0" :restarts 3
    :usage [300 60 2 12] :pattern :leak :restart-at [260 150]
    :active_state "failed" :started (* 60 5) :last-active 47}
   {:account "analysis" :service_name "sequencing-runs-collector" :old-style? true :version "0.2.0"
    :active_state "inactive" :started (* 60 24 30) :last-active (* 60 24 2)}
   {:account "analysis" :service_name "routine-sequence-qc-collector" :version nil :usage [140 2.5 2 6]
    :active_state "active" :started (* 60 24 40) :last-active 3 :no-log? true
    :checked 2 :check-error "Failed to get properties: Connection timed out"}
   {:account "sequencing" :service_name "illumina-uploader" :old-style? true :version "0.9.0" :usage [210 35 3 9] :pattern :bursty
    :active_state "active" :started (* 60 24 6) :last-active 1}
   {:account "sequencing" :service_name "nanopore-uploader" :version "0.3.2" :usage [1150 140 6 70] :restarts 1
    :pattern :sawtooth :history-start (* 60 24) :restart-at [190]
    :active_state "activating" :started 0 :last-active 0}
   {:account "sequencing" :service_name "sequence-data-submission-service" :old-style? true :version "0.4.1" :usage [95 0.2 1 2]
    :active_state "active" :started (* 60 24 9) :last-active 90 :checked 45
    :check-error "Failed to connect to bus: No such file or directory"}])

(defn accounts [] (distinct (map :account services)))

(def host-metrics-account "analysis")

(def sub-states
  "A plausible systemd SubState for each ActiveState."
  {"active" "running" "inactive" "dead" "failed" "failed" "activating" "start"})

(defn- running? [{:keys [active_state]}]
  (contains? #{"active" "activating"} active_state))

(defn resource-usage
  "CPU and memory for a running service, varying a little on each scan
  like real measurements. Empty for services that aren't running."
  [{:keys [usage] :as s}]
  (if (and usage (running? s))
    (let [[memory-mb cpu processes threads] usage]
      {:memory_bytes (long (* 1024 1024 memory-mb (noise 0.05)))
       :cpu_percent (round-1 (* cpu (noise 0.5)))
       :tasks threads
       :num_processes processes
       :metrics_source "procfs"})
    {:memory_bytes nil :cpu_percent nil :tasks nil :num_processes nil :metrics_source nil}))

(defn service-record
  "A service's status as the collector writes it, checked `now`."
  [now {:keys [service_name active_state version started last-active checked check-error restarts] :as s}]
  (-> s
      (select-keys [:service_name :account :active_state])
      (assoc :service_id (str service_name ".service")
             :sub_state (sub-states active_state)
             :n_restarts (or restarts 0))
      (merge (resource-usage s))
      (cond-> version (assoc :version version))
      (cond-> check-error (assoc :check_error check-error
                                 :timestamp_check_failed (service-ts now)))
      (assoc :timestamp_started (service-ts (minutes-ago now started))
             :timestamp_checked (service-ts (minutes-ago now (or checked 0)))
             :timestamp_last_active (service-ts (minutes-ago now last-active)))))

;;
;; Logs
;;

(defn- library-id [] (str "BC26A" (pad (rand-int 1000) 3)))

(def events
  "Per service: [module function line level event-type extra-fields-fn]."
  {"auto-fastq-symlink"
   [["core" "scan" 71 "INFO" "scan_start" (fn [] {})]
    ["core" "find_runs" 112 "INFO" "sequencing_run_found"
     (fn [] {:sequencing_run_id (str "2612" (pad (inc (rand-int 28)) 2) "_M00325_0" (+ 100 (rand-int 900))
                                     "_000000000-L" (rand-int 9) "W" (rand-int 9) "Z")})]
    ["core" "find_libraries" 287 "DEBUG" "found_library" (fn [] {:library_id (library-id)})]
    ["core" "symlink_run" 402 "INFO" "symlink_run_complete" (fn [] {:num_symlinks_created (rand-int 96)})]
    ["samplesheet" "parse_samplesheet" 58 "WARNING" "using_samplesheet_with_unexpected_name"
     (fn [] {:samplesheet_path "/data/runs/current/SampleSheet_v2.csv"})]
    ["core" "find_libraries" 301 "ERROR" "find_libraries_failed" (fn [] {:error "KeyError: 'Sample_ID'"})]]
   "auto-irida-upload-staging"
   [["core" "scan" 88 "INFO" "scan_start" (fn [] {})]
    ["core" "find_fastq" 214 "INFO" "fastq_file_found" (fn [] {:fastq_path (str "/staging/R" (rand-int 9999) "_R1.fastq.gz")})]
    ["core" "find_fastq" 229 "WARNING" "fastq_file_not_found" (fn [] {:library_id (library-id)})]
    ["notification" "send_notification_email" 47 "ERROR" "send_notification_email_failed" (fn [] {:error "SMTPServerDisconnected"})]
    ["core" "scan" 140 "INFO" "scan_complete" (fn [] {:duration_seconds (rand-int 120)})]]
   "auto-nanopore-run-qc-check"
   [["core" "scan" 63 "INFO" "scan_start" (fn [] {})]
    ["core" "check_run" 151 "INFO" "qc_check_started" (fn [] {:run_id (str "20261214_1532_MN" (rand-int 99999) "_FBA" (rand-int 99999))})]
    ["parsers" "parse_minknow_report" 33 "WARNING" "minknow_report_not_found" (fn [] {})]
    ["core" "check_run" 188 "ERROR" "qc_check_failed" (fn [] {:error "ZeroDivisionError: division by zero"})]]
   "sequencing-runs-collector"
   [["core" "collect" 52 "INFO" "collect_start" (fn [] {})]
    ["core" "collect" 97 "INFO" "collect_complete" (fn [] {:num_runs (rand-int 400)})]]
   "illumina-uploader"
   [["illumina_uploader" "upload_run" 204 "INFO" "upload_started" (fn [] {:run_id (str "2612" (rand-int 99) "_VH00" (rand-int 999))})]
    ["illumina_uploader" "upload_run" 251 "INFO" "upload_run_finished" (fn [] {:bytes_transferred (* 1000000 (rand-int 50000))})]
    ["database" "mark_uploaded" 118 "DEBUG" "run_marked_uploaded" (fn [] {})]
    ["illumina_uploader" "upload_run" 263 "ERROR" "upload_failed" (fn [] {:error "rsync exited with code 23"})]]
   "nanopore-uploader"
   [["service" "start" 41 "INFO" "upload_mode" (fn [] {:mode "continuous"})]
    ["core" "upload" 322 "INFO" "upload_requested" (fn [] {})]
    ["core" "upload" 360 "WARNING" "upload_retrying" (fn [] {:attempt (inc (rand-int 3))})]]
   "sequence-data-submission-service"
   [["core" "submit" 77 "INFO" "submission_started" (fn [] {})]
    ["core" "submit" 133 "INFO" "submission_complete" (fn [] {:accession (str "SRR" (+ 30000000 (rand-int 999999)))})]]})

(def traceback
  "Traceback (most recent call last):
  File \"/opt/service/core.py\", line 188, in check_run
    yield_per_pore = total_bases / num_pores
ZeroDivisionError: division by zero")

(defn log-entry
  "A random log entry for a service, logged at `ms`."
  [ms {:keys [service_name old-style?]}]
  (let [[module function line level event-type extra] (rand-nth (get events service_name))
        string-message? (and (not old-style?) (zero? (rand-int 12)))]
    (cond-> {:timestamp (log-ts ms)
             :level level
             :module module
             :function_name function
             :line_num line
             :message (if string-message?
                        (str (str/replace event-type "_" " ") " (plain string message)")
                        (merge {:event_type event-type} (extra)))}
      (and (not old-style?) (= "ERROR" level) (even? (rand-int 2))) (assoc :exception traceback)
      (and (not old-style?) (zero? (rand-int 20))) (assoc :hostname "genomics-01"))))

(defn- startup-entries
  "What a service logs when it starts, including one deliberately long
  message for checking how the message view wraps."
  [ms]
  [{:timestamp (log-ts ms) :level "INFO" :module "__main__" :function_name "main" :line_num 29
    :message {:event_type "config_loaded"
              :config {:scan_interval_seconds 60
                       :run_dirs ["/data/runs/illumina/miseq" "/data/runs/illumina/nextseq"
                                  "/data/runs/nanopore/gridion" "/data/runs/nanopore/promethion"]
                       :excluded_runs (vec (for [i (range 12)] (str "260101_M00325_00" (+ 10 i) "_000000000-EXCL")))
                       :notification {:enabled true :smtp_host "smtp.example.org" :recipients ["genomics-alerts@example.org"]}}}}])

(defn- crash-entry [ms {:keys [old-style?]}]
  (cond-> {:timestamp (log-ts ms) :level "CRITICAL" :module "__main__" :function_name "main" :line_num 61
           :message {:event_type "unexpected_error" :error "ZeroDivisionError: division by zero"}}
    (not old-style?) (assoc :exception traceback)))

(def max-log-entries
  "The collector keeps the last 100 lines of each log."
  100)

(defn- last-entries [entries]
  (vec (take-last max-log-entries entries)))

(defn log-entries
  "Startup entries, then `n` entries spread between when the service
  started (at most a day ago) and when it was last active, oldest first.
  A failed service's log ends with the crash."
  [now {:keys [started history-start last-active active_state] :as s} n]
  ;; A service that has only just (re)started, like nanopore-uploader, has
  ;; logged since its history began.
  (let [span (max 1 (- (min (or history-start started) (* 60 24)) last-active))
        started-at (minutes-ago now (+ span last-active))]
    (last-entries
     (cond-> (into (startup-entries started-at)
                   (->> (range n)
                        (map (fn [_] (+ minute-ms (rand-int (max 1 (* (dec span) minute-ms))))))
                        sort
                        (map #(log-entry (+ started-at %) s))))
       (= "failed" active_state) (conj (crash-entry (minutes-ago now last-active) s))))))

(defn- still-logging?
  "True for services that are running and being checked, which keep
  adding to their logs."
  [{:keys [last-active checked] :as s}]
  (and (running? s) (zero? last-active) (not checked)))

;;
;; Resource usage history
;;
;; What the collector writes to metrics/<account>/: a sample a minute for
;; each running service over the last 24 hours, and one for the host. The
;; services' figures follow a :pattern, and the host's are their sum plus a
;; baseline. There's a half-hour collector outage (no samples at all), the
;; failed service's memory climbs until it crashes, and :restart-at marks
;; restarts (minutes ago) by changing the main PID.

(def history-minutes (* 60 24))

(def outage-minutes
  "A gap in every history, as if the collector was stopped."
  [390 420])

(defn history-range
  "[from to] minutes ago that a service has samples for."
  [{:keys [active_state started last-active checked history-start]}]
  [(or history-start (min started history-minutes))
   (cond
     (= "failed" active_state) last-active
     checked checked
     :else 0)])

(defn sampled-at?
  "True if a service (or the host, for nil) has a sample `m` minutes ago."
  [s m]
  (let [[outage-from outage-to] outage-minutes]
    (and (not (<= outage-from m outage-to))
         (or (nil? s)
             (and (:usage s)
                  (not= "inactive" (:active_state s))
                  (let [[from to] (history-range s)]
                    (<= to m from)))))))

(defn usage-at
  "[memory-mb cpu-percent] for a service `m` minutes ago."
  [{:keys [usage pattern last-active]} m]
  (let [[memory-mb cpu] usage
        wave (Math/sin (/ (* 2 Math/PI m) 360))]
    (case pattern
      ;; Scans every 15 minutes
      :periodic [(* memory-mb (noise 0.03))
                 (if (< (mod m 15) 2) (* 40 (noise 0.3)) (* cpu (noise 0.5)))]
      ;; Uploads come in bursts
      :bursty (let [busy? (> (Math/sin (/ m 37.0)) 0.4)]
                [(* memory-mb (if busy? 1.6 1.0) (noise 0.03))
                 (if busy? (* 90 (noise 0.3)) (* 2 (noise 0.5)))])
      ;; Memory builds up over each two-hour run, then drops
      :sawtooth [(* memory-mb (+ 0.6 (* 0.6 (/ (mod (- history-minutes m) 120) 120.0))) (noise 0.02))
                 (* cpu (+ 0.7 (* 0.3 wave)) (noise 0.2))]
      ;; Memory climbs steadily until the service fails
      :leak (let [since-start (- 300 m)]
              [(* memory-mb (+ 1 (* 9 (/ (max 0 since-start) (- 300 last-active)))) (noise 0.02))
               (* cpu (noise 0.3))])
      [(* memory-mb (+ 1 (* 0.03 wave)) (noise 0.02))
       (* cpu (noise 0.5))])))

(defn- main-pid-at [{:keys [service_name restart-at]} m]
  (+ 1000 (mod (Math/abs (hash service_name)) 30000)
     (count (filter #(< m %) restart-at))))

(defn service-sample
  "A service's history sample `m` minutes before `now`."
  [now s m]
  (let [[memory-mb cpu] (usage-at s m)]
    {:timestamp (service-ts (minutes-ago now m))
     :memory_bytes (long (* memory-mb 1024 1024))
     :cpu_percent (round-1 cpu)
     :tasks (nth (:usage s) 3)
     :main_pid (main-pid-at s m)}))

(def ^:private gib (* 1024 1024 1024))
(def ^:private host-cpus 16)

(defn host-sample
  "The host's history sample `m` minutes before `now`: a baseline plus the
  services running then."
  [now m]
  (let [running (filter #(sampled-at? % m) services)
        usages (map #(usage-at % m) running)
        services-mb (reduce + (map first usages))
        services-cpu (reduce + (map second usages))
        total (* 64 gib)
        used (+ (* 9 gib) (* services-mb 1024 1024) (* 2 gib (Math/sin (/ m 200.0))))
        leak-mb (or (some (fn [[s [mb _]]] (when (= :leak (:pattern s)) mb))
                          (map vector running usages))
                    0)
        swap-used (* 1024 1024 (+ 120 (max 0 (* 0.5 (- leak-mb 2000)))))
        cpu-percent (min 100 (* (+ 3 (/ services-cpu host-cpus)) (noise 0.15)))
        ticks-per-minute (* host-cpus 100 60)
        elapsed (- history-minutes m)]
    {:timestamp (service-ts (minutes-ago now m))
     :memory_total_bytes total
     :memory_available_bytes (long (- total used))
     :swap_total_bytes (* 8 gib)
     :swap_free_bytes (long (- (* 8 gib) swap-used))
     :load_1 (round-1 (* (/ cpu-percent 100) host-cpus 1.15 (noise 0.1)))
     :load_5 (round-1 (* (/ cpu-percent 100) host-cpus 1.1))
     :load_15 (round-1 (* (/ cpu-percent 100) host-cpus 1.05))
     :cpus host-cpus
     :cpu_busy_ticks (long (* elapsed ticks-per-minute 0.08))
     :cpu_total_ticks (long (* elapsed ticks-per-minute))
     :cpu_percent (round-1 cpu-percent)}))

(defn- append-sample
  "Add a sample to a history, dropping samples over 24 hours old."
  [samples sample now]
  (let [cutoff (service-ts (minutes-ago now history-minutes))]
    (conj (filterv #(>= (compare (:timestamp %) cutoff) 0) samples) sample)))

;;
;; Files
;;

(defn config-path [] "config.json")
(defn services-path [account] (str account "_services.json"))
(defn log-path [{:keys [account service_name]}] (str "logs/" account "/" service_name "_log.json"))
(defn metrics-path [{:keys [account service_name]}] (str "metrics/" account "/" service_name "_metrics.jsonl"))
(defn host-metrics-path [] (str "metrics/" host-metrics-account "/host_metrics.jsonl"))

(defn raw
  "File contents that aren't JSON data, written as they are."
  [text]
  {::raw text})

(defn raw-text [contents] (::raw contents))

(defn- config [{:keys [errors?]}]
  {:accounts (cond-> (vec (accounts)) errors? (conj "gpu"))
   :refresh_rate_ms 10000
   :max_time_since_last_checked_seconds 300
   :max_time_since_last_active_seconds 300
   :host_metrics_account host-metrics-account})

(defn- services-files [now]
  (into {} (for [account (accounts)]
             [(services-path account)
              (->> services
                   (filter #(= account (:account %)))
                   (mapv #(service-record now %)))])))

(def ^:private broken-log
  "With :errors?, the first service's log isn't valid JSON."
  (raw "[{\"timestamp\": \"2026-12-14T08:00:00.000\", \"level\": \"INFO\","))

(defn initial-state
  "The data as the collector would have written it by `now` (epoch ms).
  With :errors?, config.json also lists an account with no services file,
  and one log isn't valid JSON, to exercise the error banner."
  [now {:keys [errors?] :as opts}]
  {:last-sample-ms now
   :files (merge {(config-path) (config opts)}
                 (services-files now)
                 (into {} (for [s services :when (not (:no-log? s))]
                            [(log-path s) (log-entries now s (+ 40 (rand-int 100)))]))
                 (when errors?
                   {(log-path (first services)) broken-log})
                 (into {} (for [s services
                                :let [samples (vec (for [m (range history-minutes -1 -1)
                                                         :when (sampled-at? s m)]
                                                     (service-sample now s m)))]
                                :when (seq samples)]
                            [(metrics-path s) samples]))
                 {(host-metrics-path) (vec (for [m (range history-minutes -1 -1)
                                                 :when (sampled-at? nil m)]
                                             (host-sample now m)))})})

(defn tick
  "One collector scan at `now`: every service re-checked, about half the
  busy services adding a log entry, and, once a minute, a resource usage
  sample for each running service and the host."
  [{:keys [last-sample-ms] :as state} now {:keys [errors?]}]
  (let [sample? (>= (- now last-sample-ms) minute-ms)
        logging (filter #(and (still-logging? %)
                              (not (:no-log? %))
                              ;; Leave the deliberately broken log broken.
                              (not (and errors? (= % (first services))))
                              (zero? (rand-int 2)))
                        services)]
    (cond-> (update state :files merge (services-files now))

      true
      (update :files (fn [files]
                       (reduce (fn [files s]
                                 (update files (log-path s)
                                         #(last-entries (conj (vec %) (log-entry now s)))))
                               files
                               logging)))

      sample?
      (-> (assoc :last-sample-ms now)
          (update :files (fn [files]
                           (reduce (fn [files s]
                                     (update files (metrics-path s)
                                             #(append-sample (vec %) (service-sample now s 0) now)))
                                   files
                                   (filter #(and (sampled-at? % 0) (zero? (second (history-range %))))
                                           services))))
          (update-in [:files (host-metrics-path)]
                     #(append-sample (vec %) (host-sample now 0) now))))))
