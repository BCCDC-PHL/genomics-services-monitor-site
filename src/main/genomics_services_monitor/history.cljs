(ns genomics-services-monitor.history
  "Shaping the collector's resource usage history for charts.

  The collector keeps a rolling history per service
  (data/metrics/<account>/<service>_metrics.json) and optionally one for
  the host (host_metrics.json): a list of samples, one per scan, each with
  a 'YYYY-MM-DD HH:mm:ss' timestamp. A service that wasn't running, or
  couldn't be checked, has no samples for that time, so long gaps between
  samples are kept as gaps in the chart rather than drawn across."
  (:require [clojure.string :as str]))

(def mib (* 1024 1024))
(def gib (* 1024 1024 1024))

(defn timestamp-ms
  "A sample's timestamp in ms (local time), or nil if it can't be parsed."
  [ts]
  (when (string? ts)
    (let [ms (.getTime (js/Date. (str/replace ts " " "T")))]
      (when-not (js/isNaN ms) ms))))

(defn in-window
  "The samples within the last `hours` before `now-ms`, oldest first, each
  with its time in ms as :time."
  [samples now-ms hours]
  (let [start (- now-ms (* hours 3600 1000))]
    (->> samples
         (keep (fn [s] (when-let [t (timestamp-ms (:timestamp s))]
                         (assoc s :time t))))
         (filter #(<= start (:time %) now-ms))
         (sort-by :time))))

(defn typical-interval-ms
  "The median time between consecutive samples, or nil if there are
  fewer than two."
  [times]
  (let [diffs (sort (map - (rest times) times))]
    (when (seq diffs)
      (nth diffs (quot (count diffs) 2)))))

(defn with-gaps
  "Inserts a point with only a :time between samples more than three
  typical intervals apart, which the chart draws as a break in the line."
  [points]
  (if-let [interval (typical-interval-ms (map :time points))]
    (let [max-gap (* 3 (max interval 1000))]
      (reduce (fn [acc p]
                (let [prev (peek acc)]
                  (if (and prev (> (- (:time p) (:time prev)) max-gap))
                    (conj acc {:time (inc (:time prev))} p)
                    (conj acc p))))
              []
              points))
    (vec points)))

(defn- round-1 [x]
  (when (number? x)
    (/ (js/Math.round (* 10 x)) 10)))

(defn service-points
  "Chart points for a service's history: :time (ms), :memory_mb and
  :cpu_percent, with gaps where it wasn't measured."
  [samples now-ms hours]
  (->> (in-window samples now-ms hours)
       (map (fn [{:keys [time memory_bytes cpu_percent]}]
              {:time time
               :memory_mb (when (number? memory_bytes) (round-1 (/ memory_bytes mib)))
               :cpu_percent cpu_percent}))
       with-gaps))

(defn restart-times
  "The times (ms) in a service's history when its main process changed,
  i.e. it was restarted."
  [samples now-ms hours]
  (->> (in-window samples now-ms hours)
       (partition 2 1)
       (keep (fn [[a b]]
               (when (and (:main_pid a) (:main_pid b) (not= (:main_pid a) (:main_pid b)))
                 (:time b))))))

(defn host-points
  "Chart points for the host's history: memory used and total (GB), swap
  used (GB), CPU use (% of all CPUs) and the 1-minute load average as a
  percentage of the number of CPUs (100 = as many runnable tasks as
  CPUs), with gaps where it wasn't measured."
  [samples now-ms hours]
  (->> (in-window samples now-ms hours)
       (map (fn [{:keys [time memory_total_bytes memory_available_bytes
                         swap_total_bytes swap_free_bytes
                         cpu_percent load_1 cpus]}]
              {:time time
               :memory_used_gb (when (and memory_total_bytes memory_available_bytes)
                                 (round-1 (/ (- memory_total_bytes memory_available_bytes) gib)))
               :memory_total_gb (when memory_total_bytes (round-1 (/ memory_total_bytes gib)))
               :swap_used_gb (when (and swap_total_bytes swap_free_bytes (pos? swap_total_bytes))
                               (round-1 (/ (- swap_total_bytes swap_free_bytes) gib)))
               :cpu_percent cpu_percent
               :load_percent (when (and load_1 cpus (pos? cpus))
                               (round-1 (* 100 (/ load_1 cpus))))}))
       with-gaps))

(defn latest-cpus
  "The number of CPUs in the host's latest sample, for labels."
  [samples]
  (:cpus (last (sort-by #(timestamp-ms (:timestamp %)) samples))))
