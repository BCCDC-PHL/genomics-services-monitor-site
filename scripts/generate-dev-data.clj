#!/usr/bin/env bb
;; Generate seed data for local development in resources/public/data.
;;
;;   bb scripts/generate-dev-data.clj            write the data once
;;   bb scripts/generate-dev-data.clj --watch    keep it fresh, like the real collector
;;   bb scripts/generate-dev-data.clj --errors   also add files that fail to load
;;
;; Timestamps are relative to now, so data written once goes stale (and
;; shows red/unknown) after max_time_since_last_checked_seconds. Use
;; --watch while developing to keep re-checking the services and
;; appending log entries.
;;
;; The files match what the collector
;; (github.com/BCCDC-PHL/genomics-services-monitor) writes: a status per
;; service from `systemctl show`, and the last 100 lines of each log.
;; `version` isn't written by the collector yet; it's included for the
;; planned version column.
;;
;; The services cover each state the UI handles: active, inactive,
;; failed, activating, an idle service, two whose checks are failing
;; (one recently, one for long enough that it's shown as unknown), one
;; with no version and one with no log file. Running services have CPU and
;; memory figures, as the collector reads them from /proc on cgroups v1, and
;; a couple have been restarted by systemd. Logs come in
;; the two formats the services use. Newer services (JSONFormatter in
;; logging_config.py) sometimes log a plain-string message, add an
;; `exception` traceback to some errors and occasionally an extra= field.
;; Older services (:old-style?, a logging.basicConfig format string) only
;; ever get as far as the site with a JSON message and the standard fields,
;; since the collector drops their traceback lines and string messages as
;; invalid JSON.
;;
;; Timestamps are local time (see `zone`); set TZ to override it.
;;
;; With --errors, config.json lists an account with no services file, and
;; one service's log is not valid JSON, to exercise the error banner.

(require '[babashka.process :refer [shell]]
         '[cheshire.core :as json]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(import '[java.time LocalDateTime ZoneId ZoneOffset]
        '[java.time.format DateTimeFormatter])

(def data-dir "resources/public/data")

(def args (set *command-line-args*))
(def watch? (contains? args "--watch"))
(def errors? (contains? args "--errors"))
(def interval-seconds 10)

(def rng (java.util.Random. 42))
(defn rand-int* [n] (.nextInt rng n))
(defn rand-nth* [xs] (nth xs (rand-int* (count xs))))

(def service-ts-format (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm:ss"))
(def log-ts-format (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss.SSS"))

(def zone
  "The site reads timestamps as the browser's local time, so they're
  written in the local timezone. Java takes the zone's name from the
  /etc/localtime symlink, which on WSL can disagree with the file it
  points to (what `date` and the browser use), so the offset is taken
  from `date` unless TZ is set."
  (or (when-not (System/getenv "TZ")
        (try (ZoneOffset/of (str/trim (:out (shell {:out :string} "date" "+%z"))))
             (catch Exception _ nil)))
      (ZoneId/systemDefault)))

(defn now [] (LocalDateTime/now zone))
(defn minutes-ago [t m] (.minusSeconds t (long (* 60 m))))
(defn service-ts [t] (.format t service-ts-format))
(defn log-ts [t] (.format t log-ts-format))

;;
;; Services
;;

(def services
  "Each service's state. Times are minutes before now. :checked nil means
  the collector checks it on every write; a number means it stopped
  checking that long ago. :check-error means the collector is trying but
  its checks fail, so it writes check_error with the time of the failed
  attempt (and leaves timestamp_checked alone)."
  [{:account "analysis" :service_name "auto-fastq-symlink" :version "0.1.1" :usage [62 0.4 1 2]
    :active_state "active" :started (* 60 24 3) :last-active 0}
   {:account "analysis" :service_name "auto-irida-upload-staging" :version "1.0.0" :usage [85 0.1 1 3]
    :active_state "active" :started (* 60 24 12) :last-active 25}
   {:account "analysis" :service_name "auto-nanopore-run-qc-check" :version "0.1.0" :restarts 3
    :active_state "failed" :started (* 60 5) :last-active 47}
   {:account "analysis" :service_name "sequencing-runs-collector" :old-style? true :version "0.2.0"
    :active_state "inactive" :started (* 60 24 30) :last-active (* 60 24 2)}
   {:account "analysis" :service_name "routine-sequence-qc-collector" :version nil :usage [140 2.5 2 6]
    :active_state "active" :started (* 60 24 40) :last-active 3 :no-log? true
    :checked 2 :check-error "Failed to get properties: Connection timed out"}
   {:account "sequencing" :service_name "illumina-uploader" :old-style? true :version "0.9.0" :usage [210 35 3 9]
    :active_state "active" :started (* 60 24 6) :last-active 1}
   {:account "sequencing" :service_name "nanopore-uploader" :version "0.3.2" :usage [1150 140 6 70] :restarts 1
    :active_state "activating" :started 0 :last-active 0}
   {:account "sequencing" :service_name "sequence-data-submission-service" :old-style? true :version "0.4.1" :usage [95 0.2 1 2]
    :active_state "active" :started (* 60 24 9) :last-active 90 :checked 45
    :check-error "Failed to connect to bus: No such file or directory"}])

(def sub-states
  "A plausible systemd SubState for each ActiveState."
  {"active" "running" "inactive" "dead" "failed" "failed" "activating" "start"})

(defn resource-usage
  "CPU and memory for a running service, varying a little on each write
  like real measurements. Empty for services that aren't running.
  :usage is [memory-mb cpu-percent processes threads]."
  [{:keys [active_state usage]}]
  (if (and usage (#{"active" "activating"} active_state))
    (let [[memory-mb cpu processes threads] usage
          jitter (fn [x spread] (* x (+ (- 1 spread) (* 2 spread (.nextDouble rng)))))]
      {:memory_bytes (long (* 1024 1024 (jitter memory-mb 0.05)))
       :cpu_percent (/ (Math/round (* 10 (jitter cpu 0.5))) 10.0)
       :tasks threads
       :num_processes processes
       :metrics_source "procfs"})
    {:memory_bytes nil :cpu_percent nil :tasks nil :num_processes nil :metrics_source nil}))

(defn service-record [t {:keys [service_name active_state version started last-active checked check-error restarts] :as s}]
  (-> s
      (select-keys [:service_name :account :active_state])
      (assoc :service_id (str service_name ".service")
             :sub_state (sub-states active_state)
             :n_restarts (or restarts 0))
      (merge (resource-usage s))
      (cond-> version (assoc :version version))
      (cond-> check-error (assoc :check_error check-error
                                 :timestamp_check_failed (service-ts t)))
      (assoc :timestamp_started (service-ts (minutes-ago t started))
             :timestamp_checked (service-ts (minutes-ago t (or checked 0)))
             :timestamp_last_active (service-ts (minutes-ago t last-active)))))

(defn accounts [] (distinct (map :account services)))

;;
;; Logs
;;

(def events
  "Per service: [module function line level event-type extra-fields-fn]."
  {"auto-fastq-symlink"
   [["core" "scan" 71 "INFO" "scan_start" (fn [] {})]
    ["core" "find_runs" 112 "INFO" "sequencing_run_found"
     (fn [] {:sequencing_run_id (str "2612" (format "%02d" (inc (rand-int* 28))) "_M00325_0" (+ 100 (rand-int* 900)) "_000000000-L" (rand-int* 9) "W" (rand-int* 9) "Z")})]
    ["core" "find_libraries" 287 "DEBUG" "found_library" (fn [] {:library_id (str "BC26A" (format "%03d" (rand-int* 1000)))})]
    ["core" "symlink_run" 402 "INFO" "symlink_run_complete" (fn [] {:num_symlinks_created (rand-int* 96)})]
    ["samplesheet" "parse_samplesheet" 58 "WARNING" "using_samplesheet_with_unexpected_name"
     (fn [] {:samplesheet_path "/data/runs/current/SampleSheet_v2.csv"})]
    ["core" "find_libraries" 301 "ERROR" "find_libraries_failed" (fn [] {:error "KeyError: 'Sample_ID'"})]]
   "auto-irida-upload-staging"
   [["core" "scan" 88 "INFO" "scan_start" (fn [] {})]
    ["core" "find_fastq" 214 "INFO" "fastq_file_found" (fn [] {:fastq_path (str "/staging/R" (rand-int* 9999) "_R1.fastq.gz")})]
    ["core" "find_fastq" 229 "WARNING" "fastq_file_not_found" (fn [] {:library_id (str "BC26A" (format "%03d" (rand-int* 1000)))})]
    ["notification" "send_notification_email" 47 "ERROR" "send_notification_email_failed" (fn [] {:error "SMTPServerDisconnected"})]
    ["core" "scan" 140 "INFO" "scan_complete" (fn [] {:duration_seconds (rand-int* 120)})]]
   "auto-nanopore-run-qc-check"
   [["core" "scan" 63 "INFO" "scan_start" (fn [] {})]
    ["core" "check_run" 151 "INFO" "qc_check_started" (fn [] {:run_id (str "20261214_1532_MN" (rand-int* 99999) "_FBA" (rand-int* 99999))})]
    ["parsers" "parse_minknow_report" 33 "WARNING" "minknow_report_not_found" (fn [] {})]
    ["core" "check_run" 188 "ERROR" "qc_check_failed" (fn [] {:error "ZeroDivisionError: division by zero"})]]
   "sequencing-runs-collector"
   [["core" "collect" 52 "INFO" "collect_start" (fn [] {})]
    ["core" "collect" 97 "INFO" "collect_complete" (fn [] {:num_runs (rand-int* 400)})]]
   "illumina-uploader"
   [["illumina_uploader" "upload_run" 204 "INFO" "upload_started" (fn [] {:run_id (str "2612" (rand-int* 99) "_VH00" (rand-int* 999))})]
    ["illumina_uploader" "upload_run" 251 "INFO" "upload_run_finished" (fn [] {:bytes_transferred (* 1000000 (rand-int* 50000))})]
    ["database" "mark_uploaded" 118 "DEBUG" "run_marked_uploaded" (fn [] {})]
    ["illumina_uploader" "upload_run" 263 "ERROR" "upload_failed" (fn [] {:error "rsync exited with code 23"})]]
   "nanopore-uploader"
   [["service" "start" 41 "INFO" "upload_mode" (fn [] {:mode "continuous"})]
    ["core" "upload" 322 "INFO" "upload_requested" (fn [] {})]
    ["core" "upload" 360 "WARNING" "upload_retrying" (fn [] {:attempt (inc (rand-int* 3))})]]
   "sequence-data-submission-service"
   [["core" "submit" 77 "INFO" "submission_started" (fn [] {})]
    ["core" "submit" 133 "INFO" "submission_complete" (fn [] {:accession (str "SRR" (+ 30000000 (rand-int* 999999)))})]]})

(def traceback
  "Traceback (most recent call last):
  File \"/opt/service/core.py\", line 188, in check_run
    yield_per_pore = total_bases / num_pores
ZeroDivisionError: division by zero")

(defn log-entry [t {:keys [service_name old-style?]}]
  (let [[module function line level event-type extra] (rand-nth* (get events service_name))
        string-message? (and (not old-style?) (zero? (rand-int* 12)))]
    (cond-> {:timestamp (log-ts t)
             :level level
             :module module
             :function_name function
             :line_num line
             :message (if string-message?
                        (str (str/replace event-type "_" " ") " (plain string message)")
                        (merge {:event_type event-type} (extra)))}
      (and (not old-style?) (= "ERROR" level) (even? (rand-int* 2))) (assoc :exception traceback)
      (and (not old-style?) (zero? (rand-int* 20))) (assoc :hostname "genomics-01"))))

(defn startup-entries
  "What a service logs when it starts, including one deliberately long
  message for checking how the message view wraps."
  [t]
  [{:timestamp (log-ts t) :level "INFO" :module "__main__" :function_name "main" :line_num 29
    :message {:event_type "config_loaded"
              :config {:scan_interval_seconds 60
                       :run_dirs ["/data/runs/illumina/miseq" "/data/runs/illumina/nextseq"
                                  "/data/runs/nanopore/gridion" "/data/runs/nanopore/promethion"]
                       :excluded_runs (vec (for [i (range 12)] (str "260101_M00325_00" (+ 10 i) "_000000000-EXCL")))
                       :notification {:enabled true :smtp_host "smtp.example.org" :recipients ["genomics-alerts@example.org"]}}}}])

(defn crash-entry [t {:keys [old-style?]}]
  (cond-> {:timestamp (log-ts t) :level "CRITICAL" :module "__main__" :function_name "main" :line_num 61
   :message {:event_type "unexpected_error" :error "ZeroDivisionError: division by zero"}}
    (not old-style?) (assoc :exception traceback)))

(defn log-entries
  "Startup entries, then `n` entries spread between when the service
  started (at most a day ago) and when it was last active, oldest first.
  A failed service's log ends with the crash."
  [t {:keys [started last-active active_state] :as s} n]
  (let [span (max 1 (- (min started (* 60 24)) last-active))
        started-at (minutes-ago t (+ span last-active))]
    (cond-> (into (startup-entries started-at)
                  (->> (range n)
                       (map (fn [_] (+ 60000 (rand-int* (int (max 1 (* (dec span) 60000)))))))
                       sort
                       (map #(log-entry (.plusNanos started-at (* 1000000 (long %))) s))))
      (= "failed" active_state) (conj (crash-entry (minutes-ago t last-active) s)))))

;;
;; Writing
;;

(def max-log-entries
  "The collector keeps the last 100 lines of each log."
  100)

(defn last-entries [entries]
  (vec (take-last max-log-entries entries)))

(defn write-json! [path data]
  (io/make-parents path)
  (spit path (json/generate-string data {:pretty true})))

(defn log-path [{:keys [account service_name]}]
  (str data-dir "/logs/" account "/" service_name "_log.json"))

(defn write-config! []
  (write-json! (str data-dir "/config.json")
               {:accounts (cond-> (vec (accounts)) errors? (conj "gpu"))
                :refresh_rate_ms 10000
                :max_time_since_last_checked_seconds 300
                :max_time_since_last_active_seconds 300}))

(defn write-services! [t]
  (doseq [account (accounts)]
    (write-json! (str data-dir "/" account "_services.json")
                 (->> services
                      (filter #(= account (:account %)))
                      (mapv #(service-record t %))))))

(defn logged-services [] (remove :no-log? services))

(defn write-logs! [t]
  (doseq [s (logged-services)]
    (write-json! (log-path s) (last-entries (log-entries t s (+ 40 (rand-int* 100))))))
  (when errors?
    (spit (log-path (first services)) "[{\"timestamp\": \"2026-12-14T08:00:00.000\", \"level\": \"INFO\",")))

(defn append-log-entry!
  "Add a new entry to a running service's log, as the service would."
  [t s]
  (let [path (log-path s)
        entries (try (json/parse-string (slurp path) true) (catch Exception _ []))]
    (write-json! path (last-entries (conj (vec entries) (log-entry t s))))))

(defn tick!
  "One collector pass: re-check every service and let the busy ones log."
  [t]
  (write-services! t)
  (doseq [s (logged-services)
          ;; Leave the deliberately broken log broken.
          :when (and (not (and errors? (= s (first services)))) (#{"active" "activating"} (:active_state s))
                     (zero? (:last-active s))
                     (not (:checked s))
                     (zero? (rand-int* 2)))]
    (append-log-entry! t s)))

(let [t (now)]
  (write-config!)
  (write-services! t)
  (write-logs! t)
  (println "Wrote seed data to" data-dir
           (str "(" (count services) " services across " (count (accounts)) " accounts"
                (when errors? ", plus files that fail to load") ")")))

(when watch?
  (println "Refreshing every" interval-seconds "seconds; Ctrl+C to stop.")
  (loop []
    (Thread/sleep (* 1000 interval-seconds))
    (tick! (now))
    (recur)))
