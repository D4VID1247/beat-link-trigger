(ns beat-link-trigger.activity
  "Writes one line to the log every 30 seconds summing up what XDJ-AZ
  Link has been doing: status packets and track changes received from
  each deck, track metadata updates, requests sent to the XDJ-AZ (which
  reads them from its USB stick) or answered from the cache, and how
  busy the Mac's processor is for this app. Used to find what slows the
  XDJ-AZ or the Mac down."
  (:require [taoensso.timbre :as timbre])
  (:import [java.lang.management ManagementFactory]
           [java.util Timer TimerTask]
           [org.deepsymmetry.beatlink CdjStatus DeviceUpdateListener VirtualCdj]
           [org.deepsymmetry.beatlink.data MetadataFinder TrackMetadataListener]))

(defonce ^:private counts (atom {}))
(defonce ^:private last-ids (atom {}))
(defonce ^:private started (atom false))

(defn- bump! [k & path]
  (swap! counts update-in (into [k] path) (fnil inc 0)))

(def ^:private status-listener
  (reify DeviceUpdateListener
    (received [_ update]
      (when (instance? CdjStatus update)
        (let [^CdjStatus s update
              n            (.getDeviceNumber s)
              id           (.getRekordboxId s)]
          (bump! :status n)
          (let [before (get @last-ids n)]
            (when (and before (not= before id))
              (bump! :changes n)
              (swap! counts update-in [:ids n] (fnil conj #{}) before id)))
          (swap! last-ids assoc n id))))))

(def ^:private metadata-listener
  (reify TrackMetadataListener
    (metadataChanged [_ _update]
      (bump! :metadata))))

(defn- cache-count
  "Reads a counter of the Beat Link patch made at build time (absent when
  running from source)."
  [method]
  (try
    (long (.invoke (.getMethod (Class/forName "org.deepsymmetry.beatlink.data.OnceCache") method (make-array Class 0))
                   nil (make-array Object 0)))
    (catch Throwable _ -1)))

(defn- cpu-percent []
  (try
    (let [os (ManagementFactory/getOperatingSystemMXBean)]
      (if (instance? com.sun.management.OperatingSystemMXBean os)
        (Math/round (* 100.0 (.getProcessCpuLoad ^com.sun.management.OperatingSystemMXBean os)))
        -1))
    (catch Throwable _ -1)))

(defn start
  "Starts counting and logging, once."
  []
  (when (compare-and-set! started false true)
    (.addUpdateListener (VirtualCdj/getInstance) status-listener)
    (.addTrackMetadataListener (MetadataFinder/getInstance) metadata-listener)
    (let [prev  (atom [(cache-count "asked") (cache-count "served")])
          timer (Timer. "XDJ-AZ Link activity" true)]
      (.scheduleAtFixedRate
       timer
       (proxy [TimerTask] []
         (run []
           (try
             (let [c                 (first (reset-vals! counts {}))
                   asked             (cache-count "asked")
                   served            (cache-count "served")
                   [pa ps]           @prev]
               (reset! prev [asked served])
               (timbre/info (str "Activité 30 s : statuts " (into (sorted-map) (:status c))
                                 ", changements de morceau " (into (sorted-map) (:changes c))
                                 (when (seq (:ids c)) (str " (ids " (into (sorted-map) (:ids c)) ")"))
                                 ", mises à jour métadonnées " (or (:metadata c) 0)
                                 ", demandes au XDJ-AZ " (- asked pa)
                                 ", servies par le cache " (- served ps)
                                 ", processeur " (cpu-percent) " %"
                                 ", threads " (Thread/activeCount))))
             (catch Throwable t
               (timbre/warn t "Problem writing the activity summary.")))))
       30000 30000)
      (timbre/info "Activity summary started."))))
