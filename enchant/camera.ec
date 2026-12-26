(ns camera (:require [camera-logic :as logic] [scene :as scene] [clojure.string :as s]))

;; Native Enchant Talking Head — circular mirrored Wayland layer-shell webcam
;; overlay using ec.wl + ffmpeg (zero GTK4, zero GStreamer).
;; Left-click drag places freely anywhere on screen; right-click opens camera,
;; size, corner/side, and hide menu via Cloncher.

(defn- runtime-dir []
  (or (ec.sys/env "XDG_RUNTIME_DIR") "/tmp"))

(defn- pid-file [] (str (runtime-dir) "/cloncher-camera.pid"))
(defn- ff-pid-file [] (str (runtime-dir) "/cloncher-camera-ff.pid"))
(defn- auto-flag-file [] (str (runtime-dir) "/cloncher-camera.auto"))

(defn- state-file []
  (let [xdg (ec.sys/env "XDG_CACHE_HOME")
        base (if (seq xdg) xdg (str (ec.sys/env "HOME") "/.cache"))]
    (str base "/cloncher-ec/camera.edn")))

(defn- load-state []
  (let [p (state-file)]
    (if (ec.io.files/file? p)
      (try (read-string (slurp p)) (catch _ {}))
      {})))

(defn- save-state! [m]
  (let [p (state-file)
        cut (s/last-index-of p "/")]
    (when (and cut (pos? cut)) (ec.io.files/mkdir-p (subs p 0 cut)))
    (ec.io.files/write p (pr-str m))))

(defn- read-pid [path]
  (when (ec.io.files/file? path)
    (try (parse-long (s/trim (slurp path))) (catch _ nil))))

(defn- pid-alive? [pid]
  (and (integer? pid) (ec.io.files/dir? (str "/proc/" pid))))

(defn- running? []
  (pid-alive? (read-pid (pid-file))))

(defn- stop-pid-cleanly! [pid]
  (when (pid-alive? pid)
    (ec.sys/cmd "kill" ["-TERM" (str pid)])
    (loop [i 0]
      (when (and (< i 20) (pid-alive? pid))
        (ec.sys/sleep-ms 25)
        (recur (inc i))))
    (when (pid-alive? pid)
      (ec.sys/cmd "kill" ["-KILL" (str pid)])
      (loop [i 0]
        (when (and (< i 12) (pid-alive? pid))
          (ec.sys/sleep-ms 25)
          (recur (inc i)))))))

(defn- stop-camera! []
  (when-let [fpid (read-pid (ff-pid-file))]
    (stop-pid-cleanly! fpid))
  (when-let [pid (read-pid (pid-file))]
    (stop-pid-cleanly! pid))
  (ec.sys/cmd "rm" ["-f" (pid-file) (ff-pid-file) (auto-flag-file)]))

(defn- notify! [msg]
  (when (ec.sys/find-exec "notify-send")
    (ec.sys/cmd "notify-send" ["-a" "Talking Head" "Talking head" msg])))

(defn- cloncher-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        local (when (seq root) (str root "/bin/cloncher-ec"))]
    (cond (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "bin/cloncher-ec") "bin/cloncher-ec"
          :else (str (ec.sys/env "HOME") "/.local/bin/cloncher"))))

(defn- self-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        installed (when (seq root) (str root "/camera"))
        local (when (seq root) (str root "/target/enchant/camera"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "target/enchant/camera") "target/enchant/camera"
          :else "camera")))

(defn discover-cameras []
  (let [[out rc] (ec.sys/cmd "sh" ["-c" "for d in /sys/class/video4linux/video*; do [ -d \"$d\" ] || continue; b=$(basename \"$d\"); printf '%s\\t%s\\t%s\\n' \"/dev/$b\" \"$(cat \"$d/index\" 2>/dev/null)\" \"$(cat \"$d/name\" 2>/dev/null)\"; done"])]
    (if-not (zero? rc)
      []
      (logic/filter-cameras
        (vec (keep (fn [line]
                     (let [parts (s/split line "\t")]
                       (when (>= (count parts) 3)
                         {:device (nth parts 0)
                          :index (nth parts 1)
                          :name (s/trim (nth parts 2))})))
                   (s/split-lines out)))))))

(defn- focused-output-size []
  (try
    (let [[out rc] (ec.sys/cmd "niri" ["msg" "--json" "focused-output"])]
      (when (zero? rc)
        (let [d (ec.data.json/decode out)
              l (get d "logical")
              w (get l "width")
              h (get l "height")]
          (when (and (integer? w) (integer? h) (pos? w) (pos? h))
            [w h]))))
    (catch _ nil)))

;; ---- Wayland helpers ----

(defn- signed [x]
  (if (>= x 2147483648) (- x 4294967296) x))

(defn- send! [c obj op words]
  (ec.wl/send (:fd @c) obj op words []))

(defn- allocate! [c]
  (let [id (:next-id @c)]
    (swap! c update :next-id inc)
    id))

(defn- connect-wl! []
  (let [sock (or (ec.sys/env "WAYLAND_DISPLAY") "wayland-0")
        path (if (s/starts-with? sock "/") sock (str (runtime-dir) "/" sock))]
    (atom {:fd (ec.wl/connect path) :next-id 2 :globals {} :scale 1.0})))

(defn- pump-once! [c timeout-ms]
  (let [fd (:fd @c)]
    (when (seq (:fds (ec.pty/poll [] [fd] timeout-ms)))
      (let [res (ec.wl/recv fd)]
        (if (= :eof res)
          (do (swap! c assoc :closed? true) nil)
          (do (doseq [f (:fds res)] (ec.unix/close f))
              (if (map? res) (:msgs res) res)))))))

(defn- discover-globals! [c]
  (let [registry (allocate! c)
        sync-id (allocate! c)]
    (send! c 1 1 [registry])
    (send! c 1 0 [sync-id])
    (loop [until (+ (ec.core.time/monotonic) 2000)]
      (when-not (:synced? @c)
        (when (> (ec.core.time/monotonic) until)
          (throw "Timed out waiting for Wayland globals"))
        (when-let [msgs (pump-once! c 100)]
          (doseq [{:keys [obj op words]} msgs]
            (cond
              (and (= obj 1) (zero? op))
              (throw (str "Wayland error: " (:str (ec.wl/unpack-str words 2))))

              (and (= obj registry) (zero? op))
              (let [gname (first words)
                    iface (:str (ec.wl/unpack-str words 1))
                    ver (last words)]
                (swap! c assoc-in [:globals iface] [gname ver]))

              (= obj sync-id)
              (swap! c assoc :synced? true)

              :else nil)))
        (recur until)))))

(defn- bind! [c iface max-ver]
  (when-let [[gname gver] (get-in @c [:globals iface])]
    (let [id (allocate! c)]
      (send! c 2 0 (vec (concat [gname] (ec.wl/pack-str iface) [(min gver max-ver) id])))
      id)))

(defn- upload-frame! [c raw d]
  (let [size (* d d 4)
        mem (ec.wl/create-shm size)
        pool (allocate! c)
        buffer (allocate! c)]
    (ec.unix/write (:fd mem) raw)
    (ec.wl/send (:fd @c) (:wl-shm @c) 0 [pool size] [(:fd mem)])
    (send! c pool 0 [buffer 0 d d (* d 4) 0])
    (send! c pool 1 [])
    (ec.wl/munmap-pool (:pool-id mem))
    buffer))

(defn- start-ffmpeg! [ff-args pid-path err-path]
  (let [cmd (into ["-f" "sh" "-c"
                   "echo $$ > \"$1\"; err=$2; shift 2; exec ffmpeg \"$@\" </dev/null >/dev/null 2>\"$err\""
                   "sh" pid-path err-path]
                  ff-args)]
    (ec.sys/cmd "setsid" cmd)))

(defn- pick-context-menu! [c]
  (let [st @c
        cams (discover-cameras)
        items (logic/context-menu-items cams (:device st) (:size st))
        input (s/join "\n" (map :label items))
        [out rc] (ec.sys/cmd (cloncher-bin) ["dmenu" "-p" "Talking head…"] {:stdin input})]
    (when (zero? rc)
      (let [chosen (s/trim (or (last (s/split-lines out)) ""))]
        (some #(when (= (:label %) chosen) %) items)))))

(defn- run-overlay! [{:keys [device size bounds corner test? auto?]}]
  (let [saved (load-state)
        base-sz (logic/normalize-size (or size (:size saved)))
        sz (logic/fit-size-to-bounds base-sz bounds)
        active-corner (logic/normalize-corner (or corner (:corner saved)))
        cams (when-not test? (discover-cameras))
        dev (if test? "testsrc2" (logic/pick-camera cams (or device (:device saved))))]
    (when (and (not test?) (not dev))
      (throw "No webcam found under /dev/video*"))
    (let [out-sz (focused-output-size)
          [out-w out-h] (or out-sz [1920 1080])
          [init-x init-y] (cond bounds
                                (logic/corner-pos bounds sz active-corner 16 out-w out-h)
                                (and (integer? (:x saved)) (integer? (:y saved)))
                                (logic/clamp-pos (:x saved) (:y saved) sz out-w out-h)
                                out-sz
                                (logic/corner-pos {:x 0 :y 0 :w out-w :h out-h} sz active-corner 36 out-w out-h)
                                :else [48 48])
          work (str (runtime-dir) "/cloncher-cam-" (ec.core.time/monotonic-time :nanosecond))
          ring-color (get scene/colors "primary" "#b9d65b")
          c (connect-wl!)]
      (ec.io.files/mkdir-p work)
      (ec.io.files/write (pid-file) (str (ec.sys/pid)))
      (if auto?
        (ec.io.files/write (auto-flag-file) "1")
        (ec.sys/cmd "rm" ["-f" (auto-flag-file)]))
      (when-not bounds
        (save-state! {:device dev :size sz :corner active-corner :x init-x :y init-y}))
      (try
        (discover-globals! c)
        (let [compositor (bind! c "wl_compositor" 6)
              shm (bind! c "wl_shm" 1)
              shell (bind! c "zwlr_layer_shell_v1" 1)
              seat (bind! c "wl_seat" 4)
              vp (bind! c "wp_viewporter" 1)
              cursor-mgr (bind! c "wp_cursor_shape_manager_v1" 1)
              surface (allocate! c)
              layer (allocate! c)
              viewport (allocate! c)]
          (when-not (and compositor shm shell seat vp)
            (throw "Compositor missing required layer-shell globals"))
          (swap! c merge {:compositor compositor :wl-shm shm :shell shell :seat seat
                          :surface surface :layer layer :vp viewport :cursor-mgr cursor-mgr
                          :device dev :mx init-x :my init-y :size sz :corner active-corner
                          :bounds bounds :out-w out-w :out-h out-h
                          :gen 0 :paths nil :stream-dev nil :phys-d nil :ff-started? false :live-bufs #{}})
          (send! c compositor 0 [surface])
          (send! c shell 0 (into [layer surface 0 3] (ec.wl/pack-str "cloncher-camera")))
          (send! c layer 1 [5])
          (send! c layer 0 [sz sz])
          (send! c layer 2 [-1])
          (send! c layer 3 [init-y 0 0 init-x])
          (send! c layer 4 [0])
          (send! c vp 1 [viewport surface])
          (when-let [fmgr (bind! c "wp_fractional_scale_manager_v1" 1)]
            (let [fid (allocate! c)]
              (send! c fmgr 1 [fid surface])
              (swap! c assoc :fraction fid)))
          (send! c surface 6 [])
          (let [boot-stream!
                (fn [sc cur-dev]
                  (let [d (logic/stream-diameter sc)
                        st @c]
                    (when (logic/needs-stream-restart? (:stream-dev st) (:phys-d st) cur-dev d)
                      (when-let [old-paths (:paths st)]
                        (when-let [fpid (read-pid (:pid old-paths))]
                          (stop-pid-cleanly! fpid)))
                      (when-let [fpid (read-pid (ff-pid-file))]
                        (stop-pid-cleanly! fpid))
                      (let [next-gen (inc (:gen st))
                            paths (logic/gen-paths work next-gen)]
                        (ec.sys/cmd "magick" (logic/mask-magick-args d (:mask paths)))
                        (ec.sys/cmd "magick" (logic/ring-magick-args d ring-color (:ring paths)))
                        (start-ffmpeg!
                          (logic/ffmpeg-stream-args {:device cur-dev :d d :fps 24
                                                     :mask-path (:mask paths) :ring-path (:ring paths)
                                                     :frame-path (:frame paths) :test? test?})
                          (:pid paths)
                          (:err paths))
                        ;; Mirror latest ffmpeg PID for external `camera stop`
                        (loop [i 0]
                          (if (ec.io.files/file? (:pid paths))
                            (ec.io.files/write (ff-pid-file) (slurp (:pid paths)))
                            (when (< i 20)
                              (ec.sys/sleep-ms 15)
                              (recur (inc i)))))
                        (swap! c assoc :gen next-gen :paths paths :stream-dev cur-dev
                                 :phys-d d :ff-started? true :ff-started-at (ec.core.time/monotonic))))))
                move-to!
                (fn [nx ny cur-sz cur-corner cur-dev]
                  ;; Invariant: wp_viewport destination always matches layer size on every commit
                  (send! c viewport 2 [cur-sz cur-sz])
                  (send! c layer 0 [cur-sz cur-sz])
                  (send! c layer 3 [ny 0 0 nx])
                  (send! c surface 6 [])
                  (swap! c assoc :mx nx :my ny :size cur-sz :corner cur-corner :device cur-dev)
                  (when-not (:bounds @c)
                    (save-state! {:device cur-dev :size cur-sz :corner cur-corner :x nx :y ny})))]
            (loop [last-frame 0]
              (let [st @c]
                (when-not (:closed? st)
                  (when (and (:configured? st) (not (:ff-started? st)))
                    (boot-stream! (:scale st) (:device st)))
                  (let [now (ec.core.time/monotonic)
                        st @c
                        d (:phys-d st)
                        paths (:paths st)
                        cur-sz (:size st)
                        fpid (when paths (read-pid (:pid paths)))
                        ff-dead? (and (:ff-started? st)
                                      (>= (- now (or (:ff-started-at st) now)) 800)
                                      (or (and fpid (not (pid-alive? fpid)))
                                          (and (not fpid) (>= (- now (or (:ff-started-at st) now)) 2000))))]
                    (if ff-dead?
                      (let [err-p (:err paths)
                            err-txt (if (and err-p (ec.io.files/file? err-p)) (try (slurp err-p) (catch _ "")) "")
                            msg (logic/diagnose-ffmpeg-error (:device st) err-txt)]
                        (notify! msg)
                        (println msg)
                        (swap! c assoc :closed? true))
                      (let [frame-p (:frame paths)
                            next-frame
                            (if (and d frame-p (>= (- now last-frame) 36) (ec.io.files/file? frame-p))
                              (let [raw (try (ec.io.files/read frame-p) (catch _ nil))]
                                (if (and raw (= (ec.data.bytes/size raw) (* d d 4)))
                                  (let [buf (upload-frame! c raw d)]
                                    (send! c viewport 2 [cur-sz cur-sz])
                                    (send! c surface 1 [buf 0 0])
                                    (send! c surface 2 [0 0 cur-sz cur-sz])
                                    (send! c surface 6 [])
                                    (swap! c update :live-bufs conj buf)
                                    now)
                                  last-frame))
                              last-frame)]
                        (when-let [msgs (pump-once! c 20)]
                          (doseq [{:keys [obj op words]} msgs]
                            (let [st @c]
                              (cond
                                (and (= obj 1) (zero? op))
                                (throw (str "Wayland error: " (:str (ec.wl/unpack-str words 2))))

                                (and (contains? (:live-bufs st) obj) (zero? op))
                                (do (send! c obj 0 [])
                                    (swap! c update :live-bufs disj obj))

                                (= obj (:layer st))
                                (if (= op 1)
                                  (swap! c assoc :closed? true)
                                  (let [[serial _ _] words]
                                    (send! c obj 6 [serial])
                                    (swap! c assoc :configured? true)))

                                (= obj (:fraction st))
                                (let [sc (/ (double (first words)) 120.0)]
                                  (swap! c assoc :scale sc)
                                  (when (:configured? @c)
                                    (boot-stream! sc (:device @c))))

                                (and (= obj (:seat st)) (zero? op))
                                (when (and (pos? (bit-and (first words) 1)) (not (:pointer st)))
                                  (let [id (allocate! c)]
                                    (send! c obj 0 [id])
                                    (swap! c assoc :pointer id)
                                    (when-let [cm (:cursor-mgr st)]
                                      (let [cd (allocate! c)]
                                        (send! c cm 1 [cd id])
                                        (swap! c assoc :cursor-dev cd)))))

                                (= obj (:pointer st))
                                (case op
                                  0 (let [serial (first words)
                                          px (quot (signed (nth words 2)) 256)
                                          py (quot (signed (nth words 3)) 256)]
                                      (when-let [cd (:cursor-dev st)]
                                        (send! c cd 1 [serial 9])) ;; 9 = grab cursor
                                      (swap! c assoc :ptr [px py]))
                                  2 (let [px (quot (signed (nth words 1)) 256)
                                          py (quot (signed (nth words 2)) 256)]
                                      (if-let [grab (:grab st)]
                                        (let [[nx ny] (logic/drag-pos (:origin grab) (:pt grab) [px py]
                                                                      (:size st) (:out-w st) (:out-h st))]
                                          (when (or (not= nx (:mx st)) (not= ny (:my st)))
                                            (send! c (:layer st) 3 [ny 0 0 nx])
                                            (send! c (:surface st) 6 [])
                                            (swap! c assoc :mx nx :my ny)))
                                        (swap! c assoc :ptr [px py])))
                                  3 (let [btn (nth words 2) down (nth words 3)]
                                      (cond
                                        ;; Right-click: open camera/size/corner/hide menu
                                        (and (= btn 273) (= down 1))
                                        (when-let [choice (pick-context-menu! c)]
                                          (let [s2 @c]
                                            (case (:action choice)
                                              :hide (swap! c assoc :closed? true)
                                              :corner (let [rect (or (:bounds s2) {:x 0 :y 0 :w (:out-w s2) :h (:out-h s2)})
                                                            pad (if (:bounds s2) 16 36)
                                                            [nx ny] (logic/corner-pos rect (:size s2) (:value choice) pad (:out-w s2) (:out-h s2))]
                                                        (move-to! nx ny (:size s2) (:value choice) (:device s2)))
                                              ;; Resize uses GPU viewport scaling — NEVER restarts ffmpeg or touches /dev/videoN!
                                              :size (let [nsz (:value choice)
                                                          [nx ny] (logic/clamp-pos (:mx s2) (:my s2) nsz (:out-w s2) (:out-h s2))]
                                                      (move-to! nx ny nsz (:corner s2) (:device s2)))
                                              :camera (let [ndev (:value choice)]
                                                        (move-to! (:mx s2) (:my s2) (:size s2) (:corner s2) ndev)
                                                        (boot-stream! (:scale s2) ndev))
                                              nil)))

                                        ;; Left-click drag anywhere (relative to grab origin)
                                        (and (= btn 272) (= down 1))
                                        (swap! c assoc :grab {:pt (or (:ptr st) [0 0])
                                                              :origin [(:mx st) (:my st)]})

                                        (and (= btn 272) (zero? down) (:grab st))
                                        (do (when-not (:bounds st)
                                              (save-state! {:device (:device st) :size (:size st)
                                                            :corner (:corner st) :x (:mx st) :y (:my st)}))
                                            (swap! c assoc :grab nil))))
                                  nil)

                                :else nil))))
                        (recur next-frame)))))))))
        (finally
          (when-let [fpid (read-pid (ff-pid-file))]
            (when (pid-alive? fpid) (ec.sys/cmd "kill" ["-TERM" (str fpid)])))
          (ec.sys/cmd "rm" ["-rf" work (pid-file) (ff-pid-file) (auto-flag-file)])
          (ec.wl/close-client (:fd @c)))))))

(defn run [args]
  (try
    (let [{:keys [cmd device size bounds corner edn? test? auto? arg]} (logic/parse-args args)]
      (case cmd
        "status"
        (let [st (load-state)
              up? (running?)]
          (if edn?
            (prn {:running up? :device (:device st) :size (or (:size st) logic/default-size)
                  :corner (or (:corner st) :bottom-right)})
            (println (if up? "Talking head is active" "Talking head is off")))
          0)

        "cameras"
        (do (println (ec.data.json/encode
                       (mapv (fn [c] {"device" (:device c) "name" (:name c)}) (discover-cameras))))
            0)

        "stop"
        (do (stop-camera!) 0)

        "stop-auto"
        (do (when (ec.io.files/file? (auto-flag-file)) (stop-camera!)) 0)

        "start"
        (do (when (running?) (stop-camera!) (ec.sys/sleep-ms 120))
            (run-overlay! {:device device :size size :bounds bounds :corner corner
                           :test? test? :auto? auto?})
            0)

        "toggle"
        (if (running?)
          (do (stop-camera!) 0)
          (do (ec.sys/cmd "setsid" ["-f" "sh" "-c" "exec \"$1\" start </dev/null >/dev/null 2>&1" "sh" (self-bin)]) 0))

        "resize"
        (let [sz (logic/normalize-size (or size arg))
              st (assoc (load-state) :size sz)
              was-up? (running?)]
          (save-state! st)
          (when was-up?
            (stop-camera!)
            (ec.sys/sleep-ms 120)
            (ec.sys/cmd "setsid" ["-f" "sh" "-c" "exec \"$1\" start </dev/null >/dev/null 2>&1" "sh" (self-bin)]))
          0)

        "select"
        (let [dev (or device arg)
              st (assoc (load-state) :device dev)
              was-up? (running?)]
          (when (seq dev)
            (save-state! st)
            (when was-up?
              (stop-camera!)
              (ec.sys/sleep-ms 120)
              (ec.sys/cmd "setsid" ["-f" "sh" "-c" "exec \"$1\" start </dev/null >/dev/null 2>&1" "sh" (self-bin)])))
          0)

        (do (println "Usage: camera [toggle|start|stop|stop-auto|status|cameras|resize|select]")
            2)))
    (catch e
      (let [msg (str "Talking head: " e)]
        (notify! msg)
        (println msg))
      1)))
