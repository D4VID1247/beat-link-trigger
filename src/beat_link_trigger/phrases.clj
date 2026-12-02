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
  message is just: PHRASE NONE

  Twenty-five times a second it also sends the color and level of the
  master deck's RGB waveform where it is playing (a little ahead, to make
  up for the lamps' delay): WAVE <deck> <red> <green> <blue> <level>, with
  colors from 0 to 255 and a level from 0 to 1, or WAVE NONE."
  (:require [clojure.string :as str]
            [taoensso.timbre :as timbre])
  (:import [java.net DatagramPacket DatagramSocket InetAddress]
           [java.util Locale Timer TimerTask]
           [org.deepsymmetry.beatlink CdjStatus DeviceUpdate Util VirtualCdj]
           [org.deepsymmetry.beatlink.data AnalysisTagFinder AnalysisTagListener BeatGrid BeatGridFinder TimeFinder
            WaveformDetail WaveformFinder WaveformFinder$WaveformStyle]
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

(def ^:private wave-ahead-ms
  "How far ahead of the playing position the waveform color is read, so
  the lamps change color when the sound is heard."
  80)

(def ^:private wave-frames
  "How many waveform frames (150 a second) are averaged for each color."
  8)

(defn- master-wave
  "Reads the color and level of the tempo master deck's RGB waveform at
  its playing position, or returns `nil` when they are not known."
  []
  (let [vcdj (VirtualCdj/getInstance)
        tf   (TimeFinder/getInstance)
        wf   (WaveformFinder/getInstance)]
    (when (and (.isRunning vcdj) (.isRunning tf) (.isRunning wf))
      (when-let [^DeviceUpdate master (.getTempoMaster vcdj)]
        (let [n                     (.getDeviceNumber master)
              ms                    (.getTimeFor tf n)
              ^WaveformDetail detail (.getLatestDetailFor wf n)]
          (when (and detail (>= ms 0) (= WaveformFinder$WaveformStyle/RGB (.-style detail)))
            (let [frames (.getFrameCount detail)
                  end    (min frames (Util/timeToHalfFrame (+ ms wave-ahead-ms)))
                  start  (max 0 (- end wave-frames))]
              (when (> end start)
                ;; Louder frames count more in the color; the level is the average height.
                (loop [i start, r 0.0, g 0.0, b 0.0, w 0.0, h 0]
                  (if (< i end)
                    (let [height (.segmentHeight detail i 1)
                          ^java.awt.Color c (.segmentColor detail i 1)
                          weight (+ 0.2 height)]
                      (recur (inc i) (+ r (* weight (.getRed c))) (+ g (* weight (.getGreen c)))
                             (+ b (* weight (.getBlue c))) (+ w weight) (+ h height)))
                    {:deck  n
                     :red   (int (/ r w))
                     :green (int (/ g w))
                     :blue  (int (/ b w))
                     :level (/ (double h) (* 31.0 (- end start)))}))))))))))

(defn- wave-message
  "Builds the waveform text sent to HuePush."
  [w]
  (if w
    (String/format Locale/ROOT "WAVE %d %d %d %d %.3f"
                   (to-array [(int (:deck w)) (int (:red w)) (int (:green w)) (int (:blue w)) (double (:level w))]))
    "WAVE NONE"))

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
      (.scheduleAtFixedRate timer (proxy [TimerTask] []
                                    (run []
                                      (try
                                        (send! (wave-message (master-wave)))
                                        (catch Throwable t
                                          (timbre/warn t "Problem sending the waveform color to HuePush.")))))
                            1000 40)
      (reset! sender timer)
      (timbre/info "Sending the master phrase to HuePush on UDP port" port))))
