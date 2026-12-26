(ns record-logic (:require [clojure.string :as s]))

;; Pure logic for native Enchant screen/audio recording, dual-channel audio mix
;; routing, Niri window geometry, rename safety, and local speaker-attributed
;; transcription.

(def mix-sink "wf_recorder_mix")
(def output-follower "wf_recorder_mix_output")
(def audio-only-pattern (str "^pw-record .*" mix-sink))
(def niri-gap 15)
(def mixed-window-seconds 10.0)

(def transcription-language-options
  ["Auto-detect" "English" "Russian" "Ukrainian"
   "Mixed (Russian / Ukrainian)"
   "Mixed (English / Russian)"
   "Mixed (English / Ukrainian)"
   "Mixed (English / Russian / Ukrainian)"])

(def transcription-languages
  {"Auto-detect" "auto"
   "English" "en"
   "Russian" "ru"
   "Ukrainian" "uk"
   "Mixed (Russian / Ukrainian)" "ru,uk"
   "Mixed (English / Russian)" "en,ru"
   "Mixed (English / Ukrainian)" "en,uk"
   "Mixed (English / Russian / Ukrainian)" "mixed"})

(def mixed-language-prompts
  {"ru,uk" "Разговор на русском языке. Розмова українською мовою."
   "en,ru" "A conversation in English. Разговор на русском языке."
   "en,uk" "A conversation in English. Розмова українською мовою."
   "mixed" "A conversation in English. Разговор на русском языке. Розмова українською мовою."})

(defn mixed-language? [language]
  (contains? mixed-language-prompts language))

(defn valid-speaker-count? [n]
  (and (integer? n) (>= n 1) (<= n 32)))

(defn expand-dir [home dir]
  (let [raw (if (and (string? dir) (not (s/blank? dir)))
              (let [t (s/trim dir)]
                (cond (= t "~") home
                      (s/starts-with? t "~/") (str home (subs t 1))
                      :else t))
              (str home "/Videos"))]
    (if (and (> (count raw) 1) (s/ends-with? raw "/"))
      (subs raw 0 (dec (count raw)))
      raw)))

(defn default-recording-path
  ([home stamp ext] (default-recording-path home nil stamp ext))
  ([home dir stamp ext]
   (str (expand-dir home dir) "/" stamp "." ext)))

(defn date-prefix
  "Extract YYYY-MM-DD from a filename or stamp, or nil."
  [s]
  (when (string? s)
    (when-let [m (re-find #"(\d{4}-\d{2}-\d{2})" s)]
      (nth m 1))))

(defn named-path
  "Keep custom names inside the recording directory, prepend a YYYY-MM-DD_ date
   prefix (unless already present), and preserve the media extension."
  ([filename custom-name] (named-path filename custom-name (date-prefix filename)))
  ([filename custom-name date-str]
   (let [cut (or (s/last-index-of filename "/") -1)
         dir (if (>= cut 0) (subs filename 0 cut) ".")
         base (if (>= cut 0) (subs filename (inc cut)) filename)
         ext (re-find #"\.[^.]+$" base)
         cleaned (s/replace (s/trim (or custom-name "")) #"[/\\\x00-\x1f\x7f]" "-")
         stem (if (and ext (s/ends-with? cleaned ext))
                (subs cleaned 0 (- (count cleaned) (count ext)))
                cleaned)]
     (if (or (s/blank? stem) (contains? #{"." ".."} stem))
       filename
       (let [prefixed (if (and (seq date-str) (not (re-find #"^\d{4}-\d{2}-\d{2}" stem)))
                        (str date-str "_" stem)
                        stem)]
         (str dir "/" prefixed (or ext "")))))))

(defn channel-metadata-path [filename]
  (str filename ".channels.json"))

(defn build-recording-args [{:keys [output geometry mic-source filename]}]
  (let [a ["-o" output "-f" filename]
        b (if (and (string? geometry) (not (s/blank? geometry)))
            (into a ["-g" geometry])
            a)]
    (if (and (string? mic-source) (not (s/blank? mic-source)))
      (conj b (str "--audio=" mic-source))
      b)))

;; ---- PulseAudio / PipeWire playback monitor routing ----

(defn playback-monitors
  "Determine monitor sources of actual application playback destinations.
   Excludes our mix sink and EasyEffects/loopback forwarding."
  [sinks streams default-sink]
  (let [destinations
        (set (keep (fn [st]
                     (let [props (get st "properties")
                           app-id (get props "application.id")
                           app-name (get props "application.name")
                           node (str (or (get props "node.name") ""))]
                       (when-not (or (= "com.github.wwmm.easyeffects" app-id)
                                     (= "easyeffects" app-name)
                                     (= "module-loopback" app-name)
                                     (s/includes? node mix-sink))
                         (get st "sink"))))
                   streams))
        targets (filter (fn [sk]
                          (let [nm (str (or (get sk "name") ""))]
                            (and (not (s/starts-with? nm mix-sink))
                                 (contains? destinations (get sk "index")))))
                        sinks)
        chosen (if (seq targets)
                 targets
                 (filter (fn [sk]
                           (let [nm (str (or (get sk "name") ""))]
                             (and (= default-sink nm)
                                  (not (s/starts-with? nm mix-sink)))))
                         sinks))]
    (set (keep #(get % "monitor_source") chosen))))

(defn parse-output-monitor-modules
  "Parse `pactl list short modules` into {monitor-source module-index}."
  [text]
  (reduce (fn [acc line]
            (let [parts (s/split line "\t")
                  idx (first parts)
                  mod-name (second parts)
                  args (or (nth parts 2 nil) "")
                  src (second (re-find #"(?:^| )source=([^ ]+\.monitor)(?: |$)" args))
                  sink-tok (str "sink=" mix-sink "_playback")]
              (if (and (= mod-name "module-loopback") src
                       (some #(= sink-tok %) (s/split args #" +")))
                (assoc acc src idx)
                acc)))
          {} (s/split-lines (or text ""))))

(defn mix-module-indices
  "Return module indices belonging to our recording mix sink."
  [text]
  (vec (keep (fn [line]
               (let [parts (s/split line "\t")
                     idx (first parts)
                     args (nth parts 2 nil)]
                 (when (and idx args (s/includes? args mix-sink)) idx)))
             (s/split-lines (or text "")))))

;; ---- Niri window geometry ----

(defn tiled-origin [window all-windows logical-w logical-h]
  (let [wid (get window "id")
        ws (get window "workspace_id")
        layout (get window "layout")
        pos (get layout "pos_in_scrolling_layout")
        col (first pos)
        row (second pos)
        below (reduce (fn [sum w]
                        (let [wpos (get-in w ["layout" "pos_in_scrolling_layout"])
                              tsize (get-in w ["layout" "tile_size"])]
                          (if (and (= (get w "workspace_id") ws)
                                   (not= (get w "id") wid)
                                   (= col (first wpos))
                                   (number? row) (number? (second wpos))
                                   (< row (second wpos)))
                            (+ sum niri-gap (or (second tsize) 0))
                            sum)))
                      0 all-windows)
        tsize (get layout "tile_size")
        tw (double (or (first tsize) 0))
        th (double (or (second tsize) 0))]
    [(/ (- (double logical-w) tw) 2.0)
     (- (double logical-h) (double niri-gap) (double below) th)]))

(defn window-geometry
  "Compute {:output name :geometry \"x,y WxH\"} from Niri IPC snapshots."
  [window workspaces outputs all-windows]
  (let [ws-id (get window "workspace_id")
        output-name (some #(when (= (get % "id") ws-id) (get % "output")) workspaces)
        logical (when output-name (get-in outputs [output-name "logical"]))
        lx (get logical "x")
        ly (get logical "y")
        lw (get logical "width")
        lh (get logical "height")
        layout (get window "layout")
        tp (get layout "tile_pos_in_workspace_view")
        off (or (get layout "window_offset_in_tile") [0 0])
        wsize (get layout "window_size")
        tsize (get layout "tile_size")
        ww (int (+ 0.5 (double (or (first wsize) 0))))
        wh (int (+ 0.5 (double (or (second wsize) 0))))
        fullscreen? (and (number? (first tsize)) (number? (second tsize))
                         (= (int (+ 0.5 (double (first tsize)))) lw)
                         (= (int (+ 0.5 (double (second tsize)))) lh))
        origin (cond tp tp
                     fullscreen? [0 0]
                     (get layout "pos_in_scrolling_layout") (tiled-origin window all-windows lw lh)
                     :else nil)]
    (when (and output-name (number? lx) (number? ly) origin (pos? ww) (pos? wh))
      (let [gx (int (+ 0.5 (+ (double lx) (double (first origin)) (double (first off)))))
            gy (int (+ 0.5 (+ (double ly) (double (second origin)) (double (second off)))))]
        {:output output-name
         :geometry (str gx "," gy " " ww "x" wh)}))))

;; ---- Local transcription & speaker diarization ----

(defn transcription-args [executable model wav prefix language]
  (let [base ["nice" "-n" "10" executable "-m" model "-f" wav
              "-t" "4" "-l" (if (mixed-language? language) "auto" language)
              "-pp" "-ojf" "-ml" "1" "-sow" "-of" prefix]]
    (if (mixed-language? language)
      (into base ["-mc" "0" "--prompt" (get mixed-language-prompts language)])
      base)))

(defn diarization-args
  ([cfg wav] (diarization-args cfg wav nil))
  ([{:keys [executable segmentation embedding]} wav speakers]
   ["nice" "-n" "10" executable
    (str "--segmentation.pyannote-model=" segmentation)
    (str "--embedding.model=" embedding)
    "--segmentation.num-threads=4" "--embedding.num-threads=4"
    (if speakers (str "--clustering.num-clusters=" speakers)
        "--clustering.cluster-threshold=0.9")
    wav]))

(defn whisper-progress [line]
  (when-let [m (re-find #"whisper_print_progress_callback:.*?([0-9]+)%" (or line ""))]
    (min 100 (max 0 (or (parse-long (second m)) 0)))))

(defn transcription-percent [index total percent]
  (if (pos? total)
    (min 100 (quot (+ (* index 100) percent) total))
    100))

(defn decode-windows [duration mixed?]
  (if-not mixed?
    [{:offset 0.0 :start 0.0 :end duration :duration duration}]
    (loop [start 0.0 acc []]
      (if (>= start duration)
        acc
        (let [offset (max 0.0 (- start 0.5))
              end (min duration (+ start mixed-window-seconds))
              dur (- (min duration (+ end 0.5)) offset)]
          (recur (+ start mixed-window-seconds)
                 (conj acc {:offset offset :start start :end end :duration dur})))))))

(defn parse-speaker-turns [output]
  (vec (sort-by :start
                (keep (fn [line]
                        (when-let [m (re-matches #"\s*([0-9.]+) -- ([0-9.]+) speaker_([0-9]+)\s*" line)]
                          {:start (read-string (nth m 1))
                           :end (read-string (nth m 2))
                           :speaker (parse-long (nth m 3))}))
                      (s/split-lines (or output ""))))))

(defn segment-speaker [turns start end]
  (let [scores (reduce (fn [sc t]
                         (let [ov (max 0.0 (- (min end (:end t)) (max start (:start t))))]
                           (if (pos? ov)
                             (assoc sc (:speaker t) (+ (get sc (:speaker t) 0.0) ov))
                             sc)))
                       {} turns)
        ranked (sort-by (fn [[_ v]] (- v)) scores)
        top (first ranked)
        second-ov (if (> (count ranked) 1) (second (second ranked)) 0.0)]
    (if (and top (pos? (second top)))
      (let [ov (second top)]
        (when (and (>= ov (* 0.5 (- end start)))
                   (> ov (* 1.5 second-ov)))
          (first top)))
      (let [before (last (sort-by :end (filter #(<= (:end %) start) turns)))
            after (first (sort-by :start (filter #(>= (:start %) end) turns)))]
        (when (and before after (= (:speaker before) (:speaker after))
                   (<= (- (:start after) (:end before)) 0.6))
          (:speaker before))))))

(defn- pad2 [n]
  (if (< n 10) (str "0" n) (str n)))

(defn format-hms [seconds]
  (let [sec (max 0 (int seconds))
        h (quot sec 3600)
        m (mod (quot sec 60) 60)
        s-rem (mod sec 60)]
    (str (pad2 h) ":" (pad2 m) ":" (pad2 s-rem))))

(defn transcript-blocks [segments]
  (reduce (fn [blocks seg]
            (let [prev (peek blocks)]
              (if (and prev (= (:speaker prev) (:speaker seg))
                       (<= (- (:start seg) (:end prev)) 2.0)
                       (not (and (>= (- (:start seg) (:start prev)) 60.0)
                                 (re-find #"[.!?…][\"'»)]*$" (:text prev))))
                       (< (- (:start seg) (:start prev)) 90.0))
                (conj (pop blocks)
                      (assoc prev :end (:end seg)
                             :text (str (:text prev)
                                        (when-not (re-find #"^[,.;:!?…)]" (:text seg)) " ")
                                        (:text seg))))
                (conj blocks seg))))
          [] segments))

(defn speaker-transcript [turns segments]
  (let [other-speakers (vec (distinct (remove #(= :me %) (map :speaker (sort-by :start turns)))))
        labels (loop [i 0 acc {}]
                 (if (>= i (count other-speakers))
                   acc
                   (recur (inc i) (assoc acc (nth other-speakers i) (inc i)))))
        blocks (transcript-blocks segments)]
    (if (empty? blocks)
      ""
      (str (s/join "\n\n"
                   (map (fn [{:keys [start speaker text]}]
                          (let [who (cond (nil? speaker) "Unknown speaker"
                                          (= speaker :me) "MB"
                                          :else (str "Speaker " (get labels speaker)))]
                            (str "[" (format-hms start) "] [" who "]\n" text)))
                        blocks))
           "\n"))))

;; ---- Virtual output & workspace recording ----

(defn virtual-output
  "Find the first vkms Virtual-* output from `niri msg -j outputs`, or nil."
  [outputs]
  (let [vals-list (if (map? outputs) (vals outputs) outputs)]
    (first (sort-by #(str (get % "name"))
                    (filter (fn [o]
                              (s/starts-with? (s/lower-case (str (or (get o "name") ""))) "virtual"))
                            vals-list)))))

(defn workspace-reference
  "Stable niri workspace reference: name if set, otherwise 1-based idx string."
  [ws]
  (let [nm (get ws "name")]
    (if (and (string? nm) (not (s/blank? nm)))
      nm
      (str (get ws "idx")))))

(defn workspace-picker-items
  "Format niri workspaces for Cloncher picker, focused workspace first."
  [workspaces]
  (let [ordered (sort-by (fn [w] [(if (get w "is_focused") 0 1)
                                  (str (or (get w "output") ""))
                                  (or (get w "idx") 0)])
                         workspaces)]
    (mapv (fn [w]
            (let [ref (workspace-reference w)
                  out (or (get w "output") "")
                  focused? (boolean (get w "is_focused"))
                  lbl (str (if focused? "★ " "") "Workspace " ref
                           (when (seq out) (str " (" out ")"))
                           (when focused? " · current"))]
              {:label lbl :ref ref :output out :focused? focused?}))
          ordered)))

(defn virtual-mode-args
  "Return the `niri msg output <conn> ...` mode args for [w h]."
  [output w h]
  (let [conn (get output "name")
        modes (or (get output "modes") [])
        hits (sort-by #(- (or (get % "refresh_rate") 0))
                      (filter #(and (= w (get % "width")) (= h (get % "height"))) modes))
        best (first hits)]
    (if best
      (let [rr (or (get best "refresh_rate") 60000)
            whole (quot rr 1000)
            frac (mod rr 1000)
            pad3 (cond (< frac 10) (str "00" frac)
                       (< frac 100) (str "0" frac)
                       :else (str frac))]
        ["output" conn "mode" (str w "x" h "@" whole "." pad3)])
      ["output" conn "custom-mode" (str w "x" h "@60")])))

(defn workspace-restore-cmds
  "Build niri commands to return a recorded workspace to its original monitor
   and power off the virtual output. Invariant: returns [] if state is incomplete."
  [{:keys [workspace-ref origin-output virtual-output]}]
  (if (and (string? workspace-ref) (not (s/blank? workspace-ref))
           (string? origin-output) (not (s/blank? origin-output))
           (string? virtual-output) (not (s/blank? virtual-output))
           (not= origin-output virtual-output))
    [["niri" "msg" "action" "move-workspace-to-monitor" "--reference" workspace-ref origin-output]
     ["niri" "msg" "output" virtual-output "off"]]
    []))

;; ---- CLI argument parsing ----

(defn parse-args [args]
  (let [xs (vec args)
        cmd (first xs)
        more (if (seq xs) (subvec xs 1) [])]
    (loop [rs more
           opts {:cmd cmd :edn? false :mic? nil :camera? nil :mic-device nil :dir nil
                 :file nil :has-audio? false :language nil :speakers nil}]
      (if (empty? rs)
        opts
        (let [a (first rs) tail (subvec rs 1)]
          (cond
            (= a "--edn") (recur tail (assoc opts :edn? true))
            (= a "--mic") (recur tail (assoc opts :mic? true))
            (= a "--no-mic") (recur tail (assoc opts :mic? false))
            (= a "--camera") (recur tail (assoc opts :camera? true))
            (= a "--no-camera") (recur tail (assoc opts :camera? false))
            (= a "--mic-device") (recur (if (seq tail) (subvec tail 1) [])
                                        (assoc opts :mic-device (first tail)))
            (or (= a "--dir") (= a "-d")) (recur (if (seq tail) (subvec tail 1) [])
                                                 (assoc opts :dir (first tail)))
            (= a "--file") (recur (if (seq tail) (subvec tail 1) [])
                                  (assoc opts :file (first tail)))
            (= a "--has-audio") (recur (if (seq tail) (subvec tail 1) [])
                                       (assoc opts :has-audio? (= "true" (first tail))))
            (= a "--language") (recur (if (seq tail) (subvec tail 1) [])
                                      (assoc opts :language (first tail)))
            (= a "--speakers") (recur (if (seq tail) (subvec tail 1) [])
                                      (assoc opts :speakers (try (parse-long (first tail)) (catch _ nil))))
            :else (recur tail opts)))))))
