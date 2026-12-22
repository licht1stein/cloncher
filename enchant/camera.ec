(ns camera (:require [camera-logic :as logic] [scene :as scene] [ec.str :as s]))

;; Native Enchant Talking Head — circular mirrored Wayland layer-shell webcam
;; overlay using ec.wl + ffmpeg (zero GTK4, zero GStreamer).

(defn- runtime-dir []
  (or (ec.sys/env "XDG_RUNTIME_DIR") "/tmp"))

(defn- pid-file [] (str (runtime-dir) "/cloncher-camera.pid"))
(defn- ff-pid-file [] (str (runtime-dir) "/cloncher-camera-ff.pid"))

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

(defn- stop-camera! []
  (when-let [fpid (read-pid (ff-pid-file))]
    (when (pid-alive? fpid) (ec.sys/cmd "kill" ["-TERM" (str fpid)])))
  (when-let [pid (read-pid (pid-file))]
    (when (pid-alive? pid) (ec.sys/cmd "kill" ["-TERM" (str pid)])))
  (ec.sys/cmd "rm" ["-f" (pid-file) (ff-pid-file)]))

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

(defn- start-ffmpeg! [ff-args pid-path]
  (let [cmd (into ["-f" "sh" "-c"
                   "echo $$ > \"$1\"; shift; exec ffmpeg \"$@\" </dev/null >/dev/null 2>&1"
                   "sh" pid-path]
                  ff-args)]
    (ec.sys/cmd "setsid" cmd)))

(defn- run-overlay! [{:keys [device size test?]}]
  (let [saved (load-state)
        sz (logic/normalize-size (or size (:size saved)))
        cams (when-not test? (discover-cameras))
        dev (if test? "testsrc2" (logic/pick-camera cams (or device (:device saved))))]
    (when (and (not test?) (not dev))
      (throw "No webcam found under /dev/video*"))
    (let [out-sz (focused-output-size)
          [out-w out-h] (or out-sz [1920 1080])
          [init-x init-y] (cond (and (integer? (:x saved)) (integer? (:y saved)))
                                (logic/clamp-pos (:x saved) (:y saved) sz out-w out-h)
                                out-sz
                                (logic/default-pos sz out-w out-h)
                                :else [48 48])
          work (str (runtime-dir) "/cloncher-cam-" (ec.core.time/monotonic-time :nanosecond))
          mask-path (str work "/mask.png")
          ring-path (str work "/ring.png")
          frame-path (str work "/frame.bgra")
          ring-color (get scene/colors "primary" "#b9d65b")
          c (connect-wl!)]
      (ec.io.files/mkdir-p work)
      (ec.io.files/write (pid-file) (str (ec.sys/pid)))
      (save-state! {:device dev :size sz :x init-x :y init-y})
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
                          :mx init-x :my init-y :size sz :out-w out-w :out-h out-h
                          :phys-d nil :ff-started? false :live-bufs #{}})
          (send! c compositor 0 [surface])
          (send! c shell 0 (into [layer surface 0 3] (ec.wl/pack-str "cloncher-camera")))
          ;; Anchor TOP|LEFT (5), fixed logical size, float over everything, no keyboard steal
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
                (fn [sc]
                  (let [d (max 64 (int (+ 0.5 (* (double sc) (double sz)))))]
                    (when (not= d (:phys-d @c))
                      (when-let [fpid (read-pid (ff-pid-file))]
                        (when (pid-alive? fpid) (ec.sys/cmd "kill" ["-TERM" (str fpid)])))
                      (ec.sys/cmd "magick" (logic/mask-magick-args d mask-path))
                      (ec.sys/cmd "magick" (logic/ring-magick-args d ring-color ring-path))
                      (start-ffmpeg!
                        (logic/ffmpeg-stream-args {:device dev :d d :fps 24
                                                   :mask-path mask-path :ring-path ring-path
                                                   :frame-path frame-path :test? test?})
                        (ff-pid-file))
                      (swap! c assoc :phys-d d :ff-started? true))))]
            (loop [last-frame 0]
              (let [st @c]
                (when-not (:closed? st)
                  (when (and (:configured? st) (not (:ff-started? st)))
                    (boot-stream! (:scale st)))
                  (let [now (ec.core.time/monotonic)
                        d (:phys-d @c)
                        next-frame
                        (if (and d (>= (- now last-frame) 36) (ec.io.files/file? frame-path))
                          (let [raw (try (ec.io.files/read frame-path) (catch _ nil))]
                            (if (and raw (= (ec.data.bytes/size raw) (* d d 4)))
                              (let [buf (upload-frame! c raw d)]
                                (send! c viewport 2 [sz sz])
                                (send! c surface 1 [buf 0 0])
                                (send! c surface 2 [0 0 sz sz])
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
                              (when (:configured? @c) (boot-stream! sc)))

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
                                    (let [[nx ny] (logic/drag-pos [(:mx st) (:my st)] grab [px py]
                                                                  (:size st) (:out-w st) (:out-h st))]
                                      (send! c (:layer st) 3 [ny 0 0 nx])
                                      (send! c (:surface st) 6 [])
                                      (swap! c assoc :mx nx :my ny :ptr [px py]))
                                    (swap! c assoc :ptr [px py])))
                              3 (let [btn (nth words 2) down (nth words 3)]
                                  (cond
                                    (and (= btn 273) (= down 1))
                                    (swap! c assoc :closed? true)

                                    (and (= btn 272) (= down 1))
                                    (swap! c assoc :grab (or (:ptr st) [0 0]))

                                    (and (= btn 272) (zero? down) (:grab st))
                                    (do (save-state! {:device dev :size sz :x (:mx st) :y (:my st)})
                                        (swap! c assoc :grab nil))))
                              nil)

                            :else nil))))
                    (recur next-frame)))))))
        (finally
          (when-let [fpid (read-pid (ff-pid-file))]
            (when (pid-alive? fpid) (ec.sys/cmd "kill" ["-TERM" (str fpid)])))
          (ec.sys/cmd "rm" ["-rf" work (pid-file) (ff-pid-file)])
          (ec.wl/close-client (:fd @c)))))))

(defn- self-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        installed (when (seq root) (str root "/camera"))
        local (when (seq root) (str root "/target/enchant/camera"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "target/enchant/camera") "target/enchant/camera"
          :else "camera")))

(defn run [args]
  (try
    (let [{:keys [cmd device size edn? test? arg]} (logic/parse-args args)]
      (case cmd
        "status"
        (let [st (load-state)
              up? (running?)]
          (if edn?
            (prn {:running up? :device (:device st) :size (or (:size st) logic/default-size)})
            (println (if up? "Talking head is active" "Talking head is off")))
          0)

        "cameras"
        (do (println (ec.data.json/encode
                       (mapv (fn [c] {"device" (:device c) "name" (:name c)}) (discover-cameras))))
            0)

        "stop"
        (do (stop-camera!) 0)

        "start"
        (do (when (running?) (stop-camera!) (ec.sys/sleep-ms 120))
            (run-overlay! {:device device :size size :test? test?})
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

        (do (println "Usage: camera [toggle|start|stop|status|cameras|resize <S|M|L|px>|select </dev/videoN>]")
            2)))
    (catch e
      (println (str "camera: " e))
      1)))
