(ns beat-link-trigger.phrases
  "Sends the rekordbox phrase of the tempo master deck to HuePush, as a
  short text message over UDP on this Mac (127.0.0.1, port 17200), ten
  times a second. HuePush uses it to play the light page that goes with
  each phrase, switching exactly where the next phrase starts.

  Message: PHRASE <deck> <phrase> <index> <beats left> <next phrase> <track>
  where phrases are written like INTRO1, UP3, CHORUS2, DOWN, VERSE1,
  BRIDGE, OUTRO1 (rekordbox names without spaces), <beats left> is the
  number of beats until the next phrase starts (END after the last one),
  and <track> identifies the loaded track. When no phrase is known the
  message is just: PHRASE NONE"
  (:require [clojure.string :as str]
            [taoensso.timbre :as timbre])
  (:import [java.net DatagramPacket DatagramSocket InetAddress]
           [java.util Locale Timer TimerTask]
           [org.deepsymmetry.beatlink CdjStatus DeviceUpdate Util VirtualCdj]
           [org.deepsymmetry.beatlink.data AnalysisTagFinder AnalysisTagListener BeatGrid BeatGridFinder TimeFinder]
           [org.deepsymmetry.cratedigger.pdb RekordboxAnlz$SongStructureBody RekordboxAnlz$SongStructureEntry
            RekordboxAnlz$SongStructureTag RekordboxAnlz$TaggedSection]))

(def port
  "The UDP port HuePush listens to on this Mac."
  17200)

(def ^:private keep-loaded
  "Registering this makes the analysis finder load the phrases of every
  track, even while no waveform is shown."
  (reify AnalysisTagListener
    (analysisChanged [_this _update])))

(defn- label
  "The rekordbox name of a phrase, in capitals and without spaces."
  [^RekordboxAnlz$SongStructureEntry entry]
  (-> (Util/phraseLabel entry) str/upper-case (str/replace #"\s+" "")))

(defn- master-phrase
  "Works out where the tempo master deck is in its phrases, or returns
  `nil` when that is not known."
  []
  (let [vcdj (VirtualCdj/getInstance)
        tf   (TimeFinder/getInstance)
        bgf  (BeatGridFinder/getInstance)
        atf  (AnalysisTagFinder/getInstance)]
    (when (and (.isRunning vcdj) (.isRunning tf) (.isRunning bgf) (.isRunning atf))
      (when-let [^DeviceUpdate master (.getTempoMaster vcdj)]
        (let [n                             (.getDeviceNumber master)
              ms                            (.getTimeFor tf n)
              ^BeatGrid grid                (.getLatestBeatGridFor bgf n)
              ^RekordboxAnlz$TaggedSection s (.getLatestTrackAnalysisFor atf n ".EXT" "PSSI")
              tag                           (when s (.body s))]
          (when (and grid (>= ms 0) (instance? RekordboxAnlz$SongStructureTag tag))
            (let [^RekordboxAnlz$SongStructureBody body (.body ^RekordboxAnlz$SongStructureTag tag)
                  entries                               (vec (.entries body))
                  beat                                  (.findBeatAtTime grid ms)]
              (when (and (pos? beat) (seq entries))
                (let [t0    (.getTimeWithinTrack grid beat)
                      t1    (if (< beat (.-beatCount grid)) (.getTimeWithinTrack grid (inc beat)) t0)
                      frac  (if (> t1 t0) (/ (double (- ms t0)) (double (- t1 t0))) 0.0)
                      pos   (+ beat (min 0.999 (max 0.0 frac)))
                      idx   (or (last (keep-indexed (fn [i ^RekordboxAnlz$SongStructureEntry e]
                                                      (when (<= (.beat e) beat) i))
                                                    entries))
                                0)
                      ^RekordboxAnlz$SongStructureEntry cur (nth entries idx)
                      ^RekordboxAnlz$SongStructureEntry nxt (get entries (inc idx))
                      next-beat (if nxt (.beat nxt) (.endBeat body))]
                  {:deck   n
                   :phrase (label cur)
                   :index  idx
                   :left   (max 0.0 (- next-beat pos))
                   :next   (if nxt (label nxt) "END")
                   :track  (if (instance? CdjStatus master) (.getRekordboxId ^CdjStatus master) 0)})))))))))

(defn- message
  "Builds the text sent to HuePush."
  [p]
  (if p
    (String/format Locale/ROOT "PHRASE %d %s %d %.3f %s %d"
                   (to-array [(int (:deck p)) (:phrase p) (int (:index p)) (double (:left p)) (:next p)
                              (int (:track p))]))
    "PHRASE NONE"))

(defonce ^{:private true
           :doc     "Whether our analysis listener has been registered."}
  keep-loaded-added (atom false))

(defonce ^{:private true
           :doc     "The timer that sends the phrases, once started."}
  sender (atom nil))

(defn start
  "Starts sending the phrase of the master deck to HuePush. Calling it
  again has no effect."
  []
  (when-not @sender
    (let [socket  (DatagramSocket.)
          address (InetAddress/getLoopbackAddress)
          state   (atom [nil 0])
          timer   (Timer. "XDJ-AZ Link phrases" true)
          send!   (fn [^String text]
                    (let [data (.getBytes text "UTF-8")]
                      (.send socket (DatagramPacket. data (alength data) address (int port)))))
          task    (proxy [TimerTask] []
                    (run []
                      (try
                        (let [atf (AnalysisTagFinder/getInstance)]
                          (when (and (.isRunning atf) (not @keep-loaded-added))
                            (.addAnalysisTagListener atf keep-loaded ".EXT" "PSSI")
                            (reset! keep-loaded-added true)))
                        (let [text           (message (master-phrase))
                              [sent at]      @state
                              now            (System/currentTimeMillis)]
                          ;; Send when it changes, and at least once a second so HuePush knows we are here.
                          (when (or (not= text sent) (> (- now at) 1000))
                            (send! text)
                            (reset! state [text now])))
                        (catch Throwable t
                          (timbre/warn t "Problem sending the phrase to HuePush.")))))]
      (.scheduleAtFixedRate timer task 1000 100)
      (reset! sender timer)
      (timbre/info "Sending the master phrase to HuePush on UDP port" port))))
