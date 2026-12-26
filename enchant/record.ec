(ns record (:require [record-logic :as logic] [clojure.string :as s]))

;; Native Enchant screen & audio recorder replacing wf_recorder.clj.
;; Uses target/enchant/screenshot select (no slurp), wf-recorder (video),
;; pw-record + ffmpeg (audio-only MP3), pactl (dual-channel mic/playback mix),
;; and optional local whisper-cli + sherpa-onnx speaker-attributed transcription.

(defn- self-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        installed (when (seq root) (str root "/record"))
        local (when (seq root) (str root "/target/enchant/record"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "target/enchant/record") "target/enchant/record"
          :else "record")))

(defn- screenshot-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        installed (when (seq root) (str root "/screenshot"))
        local (when (seq root) (str root "/target/enchant/screenshot"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "target/enchant/screenshot") "target/enchant/screenshot"
          :else "screenshot")))

(defn- camera-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        installed (when (seq root) (str root "/camera"))
        local (when (seq root) (str root "/target/enchant/camera"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "target/enchant/camera") "target/enchant/camera"
          :else nil)))

(defn- prefs-file []
  (let [xdg (ec.sys/env "XDG_CACHE_HOME")
        base (if (seq xdg) xdg (str (ec.sys/env "HOME") "/.cache"))]
    (str base "/cloncher-ec/record-prefs.edn")))

(defn- load-prefs []
  (let [p (prefs-file)
        saved (if (ec.io.files/file? p)
                (try (read-string (slurp p)) (catch _ {}))
                {})]
    {:mic? (if (contains? saved :mic?) (boolean (:mic? saved)) true)
     :camera? (boolean (:camera? saved))}))

(defn- save-prefs! [m]
  (let [p (prefs-file)
        cut (s/last-index-of p "/")]
    (when (and cut (pos? cut)) (ec.io.files/mkdir-p (subs p 0 cut)))
    (ec.io.files/write p (pr-str m))))

(defn- start-camera-for-recording! [bounds]
  (when-let [cb (camera-bin)]
    (let [args (if (and (string? bounds) (not (s/blank? bounds)))
                 ["-f" "sh" "-c" "exec \"$1\" start --auto --bounds \"$2\" </dev/null >/dev/null 2>&1" "sh" cb bounds]
                 ["-f" "sh" "-c" "exec \"$1\" start --auto </dev/null >/dev/null 2>&1" "sh" cb])]
      (ec.sys/cmd "setsid" args)
      (ec.sys/sleep-ms 250))))

(defn- stop-auto-camera! []
  (when-let [cb (camera-bin)]
    (ec.sys/cmd cb ["stop-auto"])))

(defn- ws-state-file []
  (str (or (ec.sys/env "XDG_RUNTIME_DIR") "/tmp") "/cloncher-record-ws.edn"))

(defn- restore-workspace! []
  (let [p (ws-state-file)]
    (when (ec.io.files/file? p)
      (let [st (try (read-string (slurp p)) (catch _ nil))]
        (ec.sys/cmd "rm" ["-f" p])
        (when (map? st)
          (doseq [argv (logic/workspace-restore-cmds st)]
            (ec.sys/cmd (first argv) (vec (rest argv)))))))))

(defn- cloncher-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        local (when (seq root) (str root "/bin/cloncher-ec"))]
    (cond (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "bin/cloncher-ec") "bin/cloncher-ec"
          :else (str (ec.sys/env "HOME") "/.local/bin/cloncher"))))

(defn- notify! [msg]
  (when (ec.sys/find-exec "notify-send")
    (ec.sys/cmd "notify-send" ["Recording" msg])))

(defn- timestamp []
  (let [[out rc] (ec.sys/cmd "date" ["+%Y-%m-%d_%H-%M-%S"])]
    (if (zero? rc) (s/trim out) (str (ec.core.time/system-time :second)))))

(defn- today-date []
  (let [[out rc] (ec.sys/cmd "date" ["+%Y-%m-%d"])]
    (when (zero? rc) (s/trim out))))

(defn- ensure-parent! [path]
  (when-let [cut (s/last-index-of path "/")]
    (when (pos? cut) (ec.io.files/mkdir-p (subs path 0 cut)))))

(defn- recording? []
  (let [[_ rc1] (ec.sys/cmd "pgrep" ["-x" "wf-recorder"])
        [_ rc2] (ec.sys/cmd "pgrep" ["-f" logic/audio-only-pattern])]
    (or (zero? rc1) (zero? rc2))))

(defn- stop-recording! []
  (ec.sys/cmd "pkill" ["-INT" "-x" "wf-recorder"])
  (ec.sys/cmd "pkill" ["-INT" "-f" logic/audio-only-pattern]))

(defn- niri-json [& args]
  (let [[out rc] (ec.sys/cmd "niri" (into ["msg" "-j"] args))]
    (when (zero? rc) (ec.data.json/decode out))))

(defn- focused-output []
  (let [ws (niri-json "workspaces")]
    (some #(when (get % "is_focused") (get % "output")) ws)))

(defn- show-picker [prompt items]
  (let [input (s/join "\n" items)
        [out rc] (ec.sys/cmd (cloncher-bin) ["dmenu" "-p" (str prompt "…")] {:stdin input})]
    (when (zero? rc)
      (let [v (s/trim (or (last (s/split-lines out)) ""))]
        (when (seq v) v)))))

;; ---- Audio devices & dual-channel mix ----

(defn- pactl-out [& args]
  (let [[out rc] (ec.sys/cmd "pactl" (vec args))]
    (if (zero? rc) (s/trim out) "")))

(defn- microphone-sources []
  (let [raw (pactl-out "-f" "json" "list" "sources")
        sources (if (seq raw) (ec.data.json/decode raw) [])]
    (vec (keep (fn [src]
                 (let [nm (str (or (get src "name") ""))]
                   (when-not (s/includes? nm ".monitor")
                     {:name nm :description (or (get src "description") nm)})))
               sources))))

(defn- choose-microphone []
  (let [sources (microphone-sources)]
    (case (count sources)
      0 nil
      1 (:name (first sources))
      (when-let [chosen (show-picker "Microphone" (mapv :description sources))]
        (some #(when (= (:description %) chosen) (:name %)) sources)))))

(defn- current-playback-monitors []
  (let [sinks (try (ec.data.json/decode (pactl-out "-f" "json" "list" "sinks")) (catch _ []))
        streams (try (ec.data.json/decode (pactl-out "-f" "json" "list" "sink-inputs")) (catch _ []))
        default-sink (pactl-out "get-default-sink")]
    (logic/playback-monitors sinks streams default-sink)))

(defn- sync-output-monitors! [modules monitors]
  (doseq [[src idx] modules]
    (when-not (contains? monitors src)
      (pactl-out "unload-module" idx)))
  (reduce (fn [m src]
            (if (contains? m src)
              m
              (assoc m src
                     (pactl-out "load-module" "module-loopback"
                                (str "source=" src) (str "sink=" logic/mix-sink "_playback")
                                "latency_msec=20" "source_dont_move=true" "sink_dont_move=true"))))
          (select-keys modules (vec monitors))
          monitors))

(defn- unload-mix-modules! []
  (ec.sys/cmd "pkill" ["-f" (str "^pw-loopback .*" logic/output-follower)])
  (ec.sys/cmd "pkill" ["-f" (str (self-bin) " follow-output$")])
  (doseq [idx (logic/mix-module-indices (pactl-out "list" "short" "modules"))]
    (ec.sys/cmd "pactl" ["unload-module" idx])))

(defn- start-audio-mix! [mic]
  (unload-mix-modules!)
  (try
    (pactl-out "load-module" "module-null-sink" (str "sink_name=" logic/mix-sink)
               "channels=2" "channel_map=front-left,front-right"
               "sink_properties=device.description=Recording-mix")
    (doseq [[nm ch] [["mic" "front-left"] ["playback" "front-right"]]]
      (pactl-out "load-module" "module-remap-sink"
                 (str "sink_name=" logic/mix-sink "_" nm) (str "master=" logic/mix-sink)
                 "channels=1" "channel_map=mono" (str "master_channel_map=" ch) "remix=no"))
    (sync-output-monitors! {} (current-playback-monitors))
    (ec.sys/cmd "setsid" ["-f" "sh" "-c" "exec \"$1\" follow-output </dev/null >/dev/null 2>&1" "sh" (self-bin)])
    (when (seq mic)
      (pactl-out "load-module" "module-loopback" (str "source=" mic) (str "sink=" logic/mix-sink "_mic")
                 "latency_msec=20" "source_dont_move=true" "sink_dont_move=true"))
    (ec.sys/sleep-ms 300)
    (str logic/mix-sink ".monitor")
    (catch e
      (unload-mix-modules!)
      (throw e))))

(defn- write-channel-metadata! [filename mic]
  (when (seq mic)
    (ec.io.files/write (logic/channel-metadata-path filename)
                       (ec.data.json/encode {"version" 1 "layout" "mic-left-playback-right"}))))

(defn- isolated-channels? [filename]
  (let [p (logic/channel-metadata-path filename)]
    (and (ec.io.files/file? p)
         (try
           (let [d (ec.data.json/decode (slurp p))]
             (and (= 1 (get d "version")) (= "mic-left-playback-right" (get d "layout"))))
           (catch _ false)))))

;; ---- Transcription state (shared with Cloncher live-status strip) ----

(defn- transcription-state-dir []
  (str (or (ec.sys/env "XDG_RUNTIME_DIR")
           (str (ec.sys/env "HOME") "/.cache"))
       "/recording-transcriptions"))

(defn- pid-alive? [pid]
  (and (integer? pid) (ec.io.files/dir? (str "/proc/" pid))))

(defn- active-transcriptions []
  (let [dir (transcription-state-dir)]
    (if-not (ec.io.files/dir? dir)
      []
      (let [[out rc] (ec.sys/cmd "find" [dir "-maxdepth" "2" "-name" "job.json"])]
        (if-not (zero? rc)
          []
          (vec (keep (fn [p]
                       (when (seq p)
                         (try
                           (let [job (ec.data.json/decode (slurp p))
                                 pid (get job "pid")]
                             (when (pid-alive? pid)
                               (let [parent (subs p 0 (s/last-index-of p "/"))
                                     prog-p (str parent "/progress.json")
                                     prog (if (ec.io.files/file? prog-p)
                                            (try (ec.data.json/decode (slurp prog-p)) (catch _ {}))
                                            {})]
                                 {:file (get job "file")
                                  :language (get job "language")
                                  :phase (get prog "phase")
                                  :progress (get prog "progress")})))
                           (catch _ nil))))
                     (s/split-lines out))))))))

(defn- update-progress! [job-dir phase progress]
  (let [tmp (str job-dir "/progress.tmp")
        dst (str job-dir "/progress.json")
        payload (if (number? progress) {"phase" phase "progress" progress} {"phase" phase})]
    (ec.io.files/write tmp (ec.data.json/encode payload))
    (ec.sys/cmd "mv" ["-f" tmp dst])))

(defn- transcription-config []
  (let [exe (or (ec.sys/find-exec "whisper-cli") (ec.sys/find-exec "whisper-cpp"))
        local (str (ec.sys/env "HOME") "/.local/share/whisper/ggml-base.bin")
        pkg "/usr/share/whisper.cpp-model-base/ggml-base.bin"
        model (or (ec.sys/env "WHISPER_MODEL") (if (ec.io.files/file? local) local pkg))]
    {:executable exe :model model}))

(defn- diarization-config []
  (let [root (str (or (ec.sys/env "XDG_DATA_HOME") (str (ec.sys/env "HOME") "/.local/share"))
                  "/sherpa-onnx")]
    {:executable (ec.sys/find-exec "sherpa-onnx-offline-speaker-diarization")
     :segmentation (or (ec.sys/env "DIARIZATION_SEGMENTATION_MODEL")
                       (str root "/sherpa-onnx-pyannote-segmentation-3-0/model.int8.onnx"))
     :embedding (or (ec.sys/env "DIARIZATION_EMBEDDING_MODEL")
                    (str root "/nemo_en_titanet_large.onnx"))}))

(defn- audio-duration [wav]
  (let [[out rc] (ec.sys/cmd "ffprobe" ["-v" "error" "-show_entries" "format=duration"
                                        "-of" "default=nw=1:nk=1" wav])]
    (if (zero? rc) (read-string (s/trim out)) 0.0)))

(defn- decode-source! [dir wav language executable model job-dir source source-idx source-count]
  (let [windows (logic/decode-windows (audio-duration wav) (logic/mixed-language? language))
        w-count (count windows)]
    (loop [i 0 acc []]
      (if (>= i w-count)
        acc
        (let [{:keys [offset start end duration]} (nth windows i)
              chunk-wav (str dir "/" (name source) "-" i ".wav")
              prefix (str chunk-wav "-transcript")]
          (ec.sys/cmd "ffmpeg" ["-nostdin" "-v" "error" "-ss" (str offset) "-i" wav
                                "-t" (str duration) "-c:a" "pcm_s16le" chunk-wav])
          (update-progress! job-dir "Transcribing"
                            (logic/transcription-percent source-idx source-count
                                                         (logic/transcription-percent i w-count 0)))
          (let [[_ rc] (ec.sys/cmd "nice" (vec (rest (logic/transcription-args executable model chunk-wav prefix language))))]
            (when-not (zero? rc) (throw "Whisper transcription failed")))
          (update-progress! job-dir "Transcribing"
                            (logic/transcription-percent source-idx source-count
                                                         (logic/transcription-percent i w-count 100)))
          (let [raw-json (ec.data.json/decode (slurp (str prefix ".json")))
                segs (vec (keep (fn [seg]
                                  (let [off (get seg "offsets")
                                        s-ms (or (get off "from") 0)
                                        e-ms (or (get off "to") 0)
                                        st (+ offset (/ (double s-ms) 1000.0))
                                        en (+ offset (/ (double e-ms) 1000.0))
                                        ctr (/ (+ st en) 2.0)
                                        txt (s/trim (or (get seg "text") ""))]
                                    (when (and (seq txt) (<= start ctr) (< ctr end))
                                      {:start st :end en :text txt :source source})))
                                (get raw-json "transcription")))]
            (recur (inc i) (into acc segs))))))))

(defn- transcribe! [filename language speakers]
  (let [{:keys [executable model]} (transcription-config)
        diar (diarization-config)]
    (cond
      (not (and executable (ec.io.files/file? model)))
      (notify! "Local transcription needs whisper-cpp and a multilingual model (WHISPER_MODEL). Recording kept.")

      (not (and (:executable diar) (ec.io.files/file? (:segmentation diar)) (ec.io.files/file? (:embedding diar))))
      (notify! "Speaker detection needs sherpa-onnx-bin and segmentation/embedding models. Recording kept.")

      :else
      (let [tmp-dir (str "/tmp/cloncher-transcript-" (ec.core.time/monotonic-time :nanosecond))
            job-dir (str (transcription-state-dir) "/job-" (ec.core.time/monotonic-time :nanosecond))
            wav (str tmp-dir "/audio.wav")
            isolated? (isolated-channels? filename)
            dest (str (s/replace filename #"\.[^.]+$" "") ".txt")]
        (ec.io.files/mkdir-p tmp-dir)
        (ec.io.files/mkdir-p job-dir)
        (try
          (ec.io.files/write (str job-dir "/job.json")
                             (ec.data.json/encode {"pid" (ec.sys/pid) "file" filename "language" language}))
          (update-progress! job-dir "Preparing audio" 0)
          (notify! "Transcribing and detecting speakers locally…")
          (ec.sys/cmd "ffmpeg" ["-nostdin" "-v" "error" "-i" filename "-vn"
                                "-ar" "16000" "-ac" "1" "-c:a" "pcm_s16le" wav])
          (update-progress! job-dir "Detecting speakers" 5)
          (let [sources (if isolated? [:me :playback] [:mixed])
                scount (count sources)
                res (loop [idx 0 turns [] segs []]
                      (if (>= idx scount)
                        {:turns (vec (sort-by :start turns)) :segs (vec (sort-by :start segs))}
                        (let [src (nth sources idx)
                              swav (if (= src :mixed) wav (str tmp-dir "/" (name src) ".wav"))]
                          (when-not (= src :mixed)
                            (ec.sys/cmd "ffmpeg" ["-nostdin" "-v" "error" "-i" filename "-vn"
                                                  "-af" (if (= src :me) "pan=mono|c0=c0" "pan=mono|c0=c1")
                                                  "-ar" "16000" "-c:a" "pcm_s16le" swav]))
                          (let [spk-n (cond (= src :me) 1
                                            (and isolated? speakers) (max 1 (dec speakers))
                                            :else speakers)
                                dargs (logic/diarization-args diar swav spk-n)
                                [dout _] (ec.sys/cmd (first dargs) (vec (rest dargs)))
                                raw-turns (logic/parse-speaker-turns dout)
                                src-turns (if (= src :me) (mapv #(assoc % :speaker :me) raw-turns) raw-turns)
                                src-segs (if (seq src-turns)
                                           (decode-source! tmp-dir swav language executable model job-dir src idx scount)
                                           [])
                                attributed (mapv (fn [sg]
                                                   (assoc sg :speaker (logic/segment-speaker src-turns (:start sg) (:end sg))))
                                                 src-segs)]
                            (recur (inc idx) (into turns src-turns) (into segs attributed))))))]
            (when (empty? (:segs res)) (throw "No speech transcribed"))
            (when (ec.io.files/file? dest) (throw "Transcript already exists"))
            (update-progress! job-dir "Saving transcript" 100)
            (ec.io.files/write dest (logic/speaker-transcript (:turns res) (:segs res)))
            (notify! (str "Speaker-labelled transcript saved: " dest)))
          (catch _
            (notify! "Transcription/speaker detection failed (or transcript already exists). Recording kept."))
          (finally
            (ec.sys/cmd "rm" ["-rf" tmp-dir job-dir])))))))

;; ---- Launch & finish ----

(defn- start-detached! [cmd mix? filename audio?]
  (let [wrapper (into ["-f" "sh" "-c"
                       "exec </dev/null >/dev/null 2>&1; trap : INT; s=$1; f=$2; mix=$3; audio=$4; shift 4; \"$@\"; if [ \"$mix\" = true ]; then \"$s\" unmix; fi; exec \"$s\" finish --file \"$f\" --has-audio \"$audio\""
                       "sh" (self-bin) filename (if mix? "true" "false") (if audio? "true" "false")]
                      cmd)]
    (ec.sys/cmd "setsid" wrapper)))

(defn- record! [{:keys [output geometry mic-source audio-only? camera? dir]}]
  (let [save-dir (or dir (ec.sys/env "CLONCHER_RECORDINGS_DIR"))
        home (ec.sys/env "HOME")]
    (when (and camera? (not audio-only?))
      (start-camera-for-recording! geometry))
    (cond
      audio-only?
      (let [filename (logic/default-recording-path home save-dir (timestamp) "mp3")]
        (ensure-parent! filename)
        (start-audio-mix! mic-source)
        (write-channel-metadata! filename mic-source)
        (start-detached!
          ["sh" "-c"
           (str "pw-record --target " logic/mix-sink
                " -P '{ stream.capture.sink = true }'"
                " --raw --format s16 --rate 48000 --channels 2 - | "
                "exec ffmpeg -nostdin -hide_banner -loglevel error"
                " -f s16le -ar 48000 -ac 2 -i pipe:0 -c:a libmp3lame -b:a 192k \"$1\"")
           "sh" filename]
          true filename true))

      (seq mic-source)
      (let [source (start-audio-mix! mic-source)
            filename (logic/default-recording-path home save-dir (timestamp) "mp4")]
        (ensure-parent! filename)
        (write-channel-metadata! filename mic-source)
        (start-detached!
          (into ["wf-recorder"] (logic/build-recording-args {:output output :geometry geometry
                                                             :mic-source source :filename filename}))
          true filename true))

      :else
      (let [filename (logic/default-recording-path home save-dir (timestamp) "mp4")]
        (ensure-parent! filename)
        (start-detached!
          (into ["wf-recorder"] (logic/build-recording-args {:output output :geometry geometry
                                                             :filename filename}))
          false filename false)))))

(defn- rename-recording! [filename custom-name]
  (let [target (logic/named-path filename custom-name (or (logic/date-prefix filename) (today-date)))]
    (if (= target filename)
      filename
      (if (ec.io.files/file? target)
        (do (notify! "Could not rename (name already exists); kept timestamped recording.") filename)
        (let [[_ rc] (ec.sys/cmd "mv" ["-n" filename target])]
          (if (zero? rc)
            (do (let [mc (logic/channel-metadata-path filename)]
                  (when (ec.io.files/file? mc)
                    (ec.sys/cmd "mv" ["-n" mc (logic/channel-metadata-path target)])))
                target)
            (do (notify! "Could not rename; kept timestamped recording.") filename)))))))

(defn- discard-recording! [filename]
  (ec.sys/cmd "rm" ["-f" filename (logic/channel-metadata-path filename)])
  (notify! "Recording discarded."))

(defn- finish-recording! [filename has-audio?]
  (stop-auto-camera!)
  (restore-workspace!)
  (when (and (seq filename) (ec.io.files/file? filename))
    (let [picked (show-picker "Recording name (Esc/empty to keep or discard)" [])
          discard? (and (s/blank? (or picked ""))
                        (= "Discard recording"
                           (show-picker "No name entered — discard recording?"
                                        ["Keep recording" "Discard recording"])))]
      (if discard?
        (discard-recording! filename)
        (let [saved (rename-recording! filename picked)]
          (when (and has-audio?
                     (= "Transcribe locally"
                        (show-picker "Transcribe recording?" ["Skip" "Transcribe locally"])))
            (when-let [lang-label (show-picker "Recording language" logic/transcription-language-options)]
              (when-let [lang (get logic/transcription-languages lang-label)]
                (when-let [ans (show-picker "Expected speakers (Auto or 1-32; Esc cancels)"
                                            ["Auto" "2" "3" "4" "5" "6"])]
                  (if (= ans "Auto")
                    (transcribe! saved lang nil)
                    (let [n (try (parse-long ans) (catch _ nil))]
                      (if (logic/valid-speaker-count? n)
                        (transcribe! saved lang n)
                        (notify! "Expected speakers must be Auto or 1-32.")))))))))))))

(defn- record-region! [mic-source camera? dir]
  (let [out (focused-output)
        [geom rc] (ec.sys/cmd (screenshot-bin) ["select"])]
    (when (and (zero? rc) (not (s/blank? geom)))
      (record! {:output out :geometry (s/trim geom) :mic-source mic-source :camera? camera? :dir dir}))))

(defn- record-window! [mic-source camera? dir]
  (notify! "Click a window to record")
  (let [[out rc] (ec.sys/cmd "niri" ["msg" "-j" "pick-window"])]
    (when (and (zero? rc) (not (s/blank? out)))
      (let [win (try (ec.data.json/decode out) (catch _ nil))]
        (when (map? win)
          (let [layout (get win "layout")
                tp (get layout "tile_pos_in_workspace_view")
                floating? (get win "is_floating")]
            (when-not (or tp floating?)
              (ec.sys/cmd "niri" ["msg" "action" "focus-window" "--id" (str (get win "id"))])
              (ec.sys/cmd "niri" ["msg" "action" "center-column"])
              (ec.sys/sleep-ms 600))
            (if-let [target (logic/window-geometry win (niri-json "workspaces")
                                                   (niri-json "outputs") (niri-json "windows"))]
              (record! {:output (:output target) :geometry (:geometry target)
                        :mic-source mic-source :camera? camera? :dir dir})
              (notify! "Could not locate that window on screen"))))))))

(defn- record-workspace! [mic-source dir]
  (let [outputs (niri-json "outputs")
        virt (logic/virtual-output outputs)]
    (cond
      (and (nil? virt) (not (ec.io.files/dir? "/sys/module/vkms")))
      (notify! "Workspace recording needs a virtual screen: run `sudo modprobe vkms` once.")

      (nil? virt)
      (notify! "vkms is loaded, but niri reports no Virtual output.")

      :else
      (let [ws-items (logic/workspace-picker-items (or (niri-json "workspaces") []))
            chosen (case (count ws-items)
                     0 nil
                     1 (first ws-items)
                     (when-let [lbl (show-picker "Workspace to record in background"
                                                 (mapv :label ws-items))]
                       (some #(when (= (:label %) lbl) %) ws-items)))]
        (when chosen
          (let [vname (get virt "name")
                orig-out (:output chosen)
                ws-ref (:ref chosen)
                mode-args (logic/virtual-mode-args virt 1920 1080)]
            ;; Persist restore state BEFORE powering on Virtual-1 so any failure
            ;; during mode-set, move, or launch always powers Virtual-1 back off.
            (ec.io.files/write (ws-state-file)
                               (pr-str {:workspace-ref ws-ref
                                        :origin-output orig-out
                                        :virtual-output vname}))
            (try
              (ec.sys/cmd "niri" ["msg" "output" vname "on"])
              (ec.sys/cmd "niri" (into ["msg"] mode-args))
              (ec.sys/sleep-ms 250)
              (let [[_ rc] (ec.sys/cmd "niri" ["msg" "action" "move-workspace-to-monitor"
                                               "--reference" ws-ref vname])]
                (when-not (zero? rc)
                  (throw "Could not move workspace to virtual monitor"))
                (when (seq orig-out)
                  (ec.sys/cmd "niri" ["msg" "action" "focus-monitor" orig-out]))
                (ec.sys/sleep-ms 150)
                (record! {:output vname :mic-source mic-source :camera? false :dir dir})
                (notify! (str "Recording Workspace " ws-ref " in background — switch workspaces freely.")))
              (catch e
                (restore-workspace!)
                (throw e)))))))))

(defn run [args]
  (try
    (let [{:keys [cmd edn? mic? camera? mic-device dir file has-audio? language speakers]} (logic/parse-args args)
          prefs (load-prefs)
          use-mic? (if (nil? mic?) (:mic? prefs) mic?)
          use-cam? (if (nil? camera?) (:camera? prefs) camera?)]
      (case cmd
        "status"
        (let [rec? (recording?)]
          (if edn?
            (prn {:recording rec? :mic? (:mic? prefs) :camera? (:camera? prefs)
                  :transcriptions (active-transcriptions)})
            (println (if rec? "Recording is active" "Not recording")))
          0)

        "toggle-mic"
        (let [next-p (assoc prefs :mic? (not (:mic? prefs)))]
          (save-prefs! next-p)
          0)

        "toggle-camera"
        (let [next-p (assoc prefs :camera? (not (:camera? prefs)))]
          (save-prefs! next-p)
          0)

        "waybar"
        (do (println (ec.data.json/encode
                       (if (recording?)
                         {"text" "󰑊" "class" "recording" "tooltip" "Recording in progress"}
                         {"text" "" "class" "idle" "tooltip" "Not recording"})))
            0)

        "stop"
        (do (stop-auto-camera!)
            (if (recording?)
              (stop-recording!)
              (do (restore-workspace!) (println "No active recording")))
            0)

        "workspace"
        (if (recording?)
          (do (println "Recording already in progress") 1)
          (let [mic (or mic-device (when use-mic? (choose-microphone)))]
            (when (or (not use-mic?) mic (empty? (microphone-sources)))
              (record-workspace! mic dir))
            0))

        "screen"
        (if (recording?)
          (do (println "Recording already in progress") 1)
          (let [mic (when use-mic? (choose-microphone))]
            (when (or (not use-mic?) mic (empty? (microphone-sources)))
              (record! {:output (focused-output) :mic-source mic :camera? use-cam? :dir dir}))
            0))

        "region"
        (if (recording?)
          (do (println "Recording already in progress") 1)
          (let [mic (or mic-device (when use-mic? (choose-microphone)))]
            (when (or (not use-mic?) mic (empty? (microphone-sources)))
              (record-region! mic use-cam? dir))
            0))

        "window"
        (if (recording?)
          (do (println "Recording already in progress") 1)
          (let [mic (or mic-device (when use-mic? (choose-microphone)))]
            (when (or (not use-mic?) mic (empty? (microphone-sources)))
              (record-window! mic use-cam? dir))
            0))

        "audio"
        (if (recording?)
          (do (println "Recording already in progress") 1)
          (let [mics (microphone-sources)
                mic (choose-microphone)]
            (when (or mic (empty? mics))
              (record! {:audio-only? true :mic-source mic :dir dir}))
            0))

        "follow-output"
        (loop []
          (try (sync-output-monitors!
                 (logic/parse-output-monitor-modules (pactl-out "list" "short" "modules"))
                 (current-playback-monitors))
               (catch _ nil))
          (ec.sys/sleep-ms 500)
          (recur))

        "unmix"
        (do (unload-mix-modules!) 0)

        "finish"
        (do (finish-recording! file has-audio?) 0)

        "transcribe"
        (if-not (and (seq file) (ec.io.files/file? file))
          (do (notify! "Recording file no longer exists.") 1)
          (let [lang (or language
                         (when-let [lbl (show-picker "Recording language" logic/transcription-language-options)]
                           (get logic/transcription-languages lbl)))]
            (when lang
              (let [spk (or speakers
                            (when-let [ans (show-picker "Expected speakers (Auto or 1-32; Esc cancels)"
                                                        ["Auto" "2" "3" "4" "5" "6"])]
                              (if (= ans "Auto") :auto (try (parse-long ans) (catch _ nil)))))]
                (when spk
                  (transcribe! file lang (if (= spk :auto) nil spk)))))
            0))

        (do (println "Usage: record [status|waybar|stop|screen|region|window|workspace|audio|toggle-mic|toggle-camera|transcribe|finish|follow-output|unmix]")
            2)))
    (catch e
      (println (str "record: " e))
      1)))
