#!/usr/bin/env bb
;; Generate seed data for local development in resources/public/data.
;;
;;   bb scripts/generate-dev-data.clj            write the data once
;;   bb scripts/generate-dev-data.clj --watch    keep it fresh, like the real collector
;;   bb scripts/generate-dev-data.clj --errors   also add files that fail to load
;;
;; The data itself comes from genomics-services-monitor.demo-data (in
;; src/main), which the demo build of the site also uses to generate it in
;; the browser; see that namespace for what it covers.
;;
;; Timestamps are relative to now, so data written once goes stale (and
;; shows red/unknown) after max_time_since_last_checked_seconds. Use
;; --watch while developing to keep re-checking the services, appending
;; log entries and adding resource usage samples.
;;
;; Timestamps are local time (see `zone`); set TZ to override it.

(require '[babashka.classpath :refer [add-classpath]]
         '[babashka.fs :as fs]
         '[babashka.process :refer [shell]]
         '[cheshire.core :as json]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(add-classpath (str (fs/path (fs/parent (fs/parent (fs/absolutize *file*))) "src" "main")))

(require '[genomics-services-monitor.demo-data :as demo-data])

(import '[java.time ZoneId ZoneOffset])

(def data-dir "resources/public/data")

(def args (set *command-line-args*))
(def opts {:errors? (contains? args "--errors")})
(def watch? (contains? args "--watch"))
(def interval-seconds 10)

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

(defn write-file!
  "Write one file of the data: resource usage histories as JSON Lines, the
  rest pretty-printed JSON, like the collector's."
  [path contents]
  (let [file (io/file data-dir path)]
    (io/make-parents file)
    (spit file (or (demo-data/raw-text contents)
                   (if (str/ends-with? path ".jsonl")
                     (apply str (map #(str (json/generate-string %) "\n") contents))
                     (json/generate-string contents {:pretty true}))))))

(defn write-changed!
  "Write the files in `state` that aren't the same as in `previous`."
  [previous state]
  (doseq [[path contents] (:files state)
          :when (not (identical? contents (get-in previous [:files path])))]
    (write-file! path contents)))

(binding [demo-data/*zone* zone]
  (let [state (demo-data/initial-state (System/currentTimeMillis) opts)]
    (write-changed! nil state)
    (println "Wrote seed data to" data-dir
             (str "(" (count demo-data/services) " services across " (count (demo-data/accounts)) " accounts"
                  (when (:errors? opts) ", plus files that fail to load") ")"))
    (when watch?
      (println "Refreshing every" interval-seconds "seconds; Ctrl+C to stop.")
      (loop [state state]
        (Thread/sleep (* 1000 interval-seconds))
        (let [next-state (demo-data/tick state (System/currentTimeMillis) opts)]
          (write-changed! state next-state)
          (recur next-state))))))
