(ns genomics-services-monitor.demo-data-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [genomics-services-monitor.core :as core]
            [genomics-services-monitor.demo-data :as demo-data]
            [genomics-services-monitor.history :as history]))

(def now (.getTime (js/Date. 2026 0 2 12 0 0)))

(deftest timestamps-test
  (testing "local time, in the collector's and the loggers' formats"
    (is (= "2026-01-02 12:00:00" (demo-data/service-ts now)))
    (is (= "2026-01-02T11:59:00.250" (demo-data/log-ts (+ (demo-data/minutes-ago now 1) 250))))))

(deftest initial-state-test
  (let [{:keys [files]} (demo-data/initial-state now {})]
    (testing "the files the site loads, with data the site accepts"
      (is (= ["analysis" "sequencing"] (:accounts (get files "config.json"))))
      (is (core/records? (get files "analysis_services.json")))
      (is (core/records? (get files "logs/analysis/auto-fastq-symlink_log.json")))
      (is (core/records? (get files "metrics/analysis/host_metrics.jsonl"))))
    (testing "every service is listed once, under its account"
      (is (= (count demo-data/services)
             (+ (count (get files "analysis_services.json"))
                (count (get files "sequencing_services.json"))))))
    (testing "log entries are spread out, so they don't share timestamps"
      (let [entries (get files "logs/sequencing/nanopore-uploader_log.json")]
        ;; The number of entries is random, and two could land on the same
        ;; millisecond, so compare with the count and allow a few repeats.
        (is (< (* 0.9 (count entries)) (count (set (map :timestamp entries)))))))
    (testing "logs are capped like the collector's"
      (is (every? #(<= (count %) 100)
                  (keep (fn [[path data]] (when (re-find #"^logs/" path) data)) files))))
    (testing "a running service is fresh: checked now"
      (let [row (core/service-row {:current-time-ms now
                                   :max-time-since-last-checked-seconds 300
                                   :max-time-since-last-active-seconds 300}
                                  (first (get files "analysis_services.json")))]
        (is (= "active" (:active_state row)))
        (is (false? (:timestamp_checked_stale row)))))
    (testing "24 hours of history, with the outage as a gap"
      (let [points (history/host-points (get files "metrics/analysis/host_metrics.jsonl") now 24)]
        (is (< 1300 (count points)))
        (is (some #(= [:time] (keys %)) points))))))

(deftest tick-test
  (let [state (demo-data/initial-state now {})
        later (+ now 10000)
        ticked (demo-data/tick state later {})]
    (testing "services are re-checked"
      (is (= (demo-data/service-ts later)
             (:timestamp_checked (first (get-in ticked [:files "analysis_services.json"]))))))
    (testing "no history sample until a minute has passed"
      (is (identical? (get-in state [:files "metrics/analysis/host_metrics.jsonl"])
                      (get-in ticked [:files "metrics/analysis/host_metrics.jsonl"]))))
    (testing "a minute on, a new host sample"
      (let [a-minute-on (+ now 60000)
            samples (get-in (demo-data/tick state a-minute-on {}) [:files "metrics/analysis/host_metrics.jsonl"])]
        (is (= (demo-data/service-ts a-minute-on) (:timestamp (peek samples))))))))

(deftest errors-test
  (let [{:keys [files]} (demo-data/initial-state now {:errors? true})]
    (is (= "gpu" (peek (:accounts (get files "config.json")))))
    (is (string? (demo-data/raw-text (get files "logs/analysis/auto-fastq-symlink_log.json"))))))
