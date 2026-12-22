(ns screenshot (:require [screenshot-logic :as logic] [surface.gpu.wayland :as wl]
                         [ec.str :as s]))

;; Pure-Enchant Wayland screenshot tool:
;; - Fullscreen transparent layer-shell region selector (replaces slurp)
;; - zwlr_screencopy_manager_v1 capture into wl_shm (replaces grim)
;; - Lossless PNG encoding via ffmpeg

(defn- send! [c obj op words]
  (ec.wl/send (:fd @c) obj op words []))

(defn- allocate! [c]
  (let [id (:next-id @c)]
    (swap! c update :next-id inc)
    id))

(defn- bind-global! [c name iface max-ver advertised-ver]
  (let [id (allocate! c)
        ver (min advertised-ver max-ver)]
    (send! c 2 0 (vec (concat [name] (ec.wl/pack-str iface) [ver id])))
    [id ver]))

(defn- bind! [c iface max-ver]
  (when-let [[name ver] (get-in @c [:globals iface])]
    (first (bind-global! c name iface max-ver ver))))

(defn- signed [x]
  (if (>= x 2147483648) (- x 4294967296) x))

(defn- pump-once! [c timeout]
  (let [fd (:fd @c)]
    (when (seq (:fds (ec.pty/poll [] [fd] timeout)))
      (let [res (ec.wl/recv fd)]
        (if (= :eof res)
          (swap! c assoc :closed? true)
          (do (doseq [f (:fds res)] (ec.unix/close f))
              (if (map? res) (:msgs res) res)))))))

(defn- connect-wl! []
  (let [fd (ec.wl/connect (wl/socket-path))]
    (when-not (and (integer? fd) (>= fd 0))
      (throw (str "Cannot connect to Wayland: " fd)))
    (atom {:fd fd :next-id 4 :globals {} :outputs [] :scale 1.0})))

(defn- discover-globals! [c]
  (send! c 1 1 [2])
  (send! c 1 0 [3])
  (loop [until (+ (ec.core.time/monotonic) 3000)]
    (when-not (:synced? @c)
      (when (> (ec.core.time/monotonic) until)
        (throw "Wayland registry sync timed out"))
      (when-let [msgs (pump-once! c 100)]
        (doseq [{:keys [obj op words]} msgs]
          (cond
            (and (= obj 1) (zero? op))
            (throw (str "Wayland error: " (:str (ec.wl/unpack-str words 2))))
            (and (= obj 2) (zero? op))
            (let [u (ec.wl/unpack-str words 1)
                  iface (:str u)
                  ver (nth words (:next u))
                  gname (first words)]
              (if (= iface "wl_output")
                (swap! c update :outputs conj {:global-name gname :version ver})
                (swap! c assoc-in [:globals iface] [gname ver])))
            (= obj 3)
            (swap! c assoc :synced? true))))
      (recur until))))

;; ---- Interactive region selector (replaces slurp) ----
;; Uses 1x1 ARGB8888 SHM buffers scaled via wp_viewporter on synchronized
;; subsurfaces: 12 bytes of SHM total, sub-millisecond updates at any DPI.

(defn- solid-buffer! [c argb]
  (let [mem (ec.wl/create-shm 4)
        pool (allocate! c)
        buffer (allocate! c)
        {:keys [fd wl-shm]} @c]
    (when-not (zero? argb)
      (let [fb (ec.gfx/create 1 1)]
        (ec.gfx/fill-rect fb 0 0 1 1 argb)
        (ec.wl/copy-fb-to-shm fb (:pool-id mem) 0)))
    (ec.wl/send fd wl-shm 0 [pool 4] [(:fd mem)])
    (send! c pool 0 [buffer 0 1 1 4 0]) ;; ARGB8888
    (send! c pool 1 [])
    (ec.wl/munmap-pool (:pool-id mem))
    buffer))

(defn- make-rect-layer! [c]
  (let [{:keys [compositor sub viewporter surface]} @c
        s (allocate! c)
        child (allocate! c)
        svp (allocate! c)
        region (allocate! c)]
    (send! c compositor 0 [s])
    (send! c sub 1 [child s surface])
    (send! c viewporter 1 [svp s])
    ;; Empty input region so pointer events stay on the parent surface.
    (send! c compositor 1 [region])
    (send! c s 5 [region])
    (send! c region 0 [])
    {:surface s :child child :vp svp}))

(defn- place-rect! [c {:keys [surface child vp]} buffer x y w h]
  (if (and (pos? w) (pos? h))
    (do (send! c child 1 [x y])
        (send! c vp 2 [w h])
        (send! c surface 1 [buffer 0 0])
        (send! c surface 2 [0 0 w h])
        (send! c surface 6 []))
    (do (send! c surface 1 [0 0 0])
        (send! c surface 6 []))))

(defn- draw-selection! [c]
  (let [{:keys [canvas anchor current surface vp clear-buf dim-buf border-buf masks borders]} @c
        [cw ch] canvas]
    (if (and anchor current)
      (let [{:keys [x y w h]} (logic/normalize-box anchor current cw ch)
            bw 2]
        ;; Parent becomes transparent; 4 dim masks frame the clear cutout
        (send! c vp 2 [cw ch])
        (send! c surface 1 [clear-buf 0 0])
        (send! c surface 2 [0 0 cw ch])
        (place-rect! c (nth masks 0) dim-buf 0 0 cw y)
        (place-rect! c (nth masks 1) dim-buf 0 (+ y h) cw (- ch (+ y h)))
        (place-rect! c (nth masks 2) dim-buf 0 y x h)
        (place-rect! c (nth masks 3) dim-buf (+ x w) y (- cw (+ x w)) h)
        (if (and (>= w 4) (>= h 4))
          (do (place-rect! c (nth borders 0) border-buf x y w bw)
              (place-rect! c (nth borders 1) border-buf x (- (+ y h) bw) w bw)
              (place-rect! c (nth borders 2) border-buf x y bw h)
              (place-rect! c (nth borders 3) border-buf (- (+ x w) bw) y bw h))
          (doseq [b borders] (place-rect! c b 0 0 0 0 0)))
        (send! c surface 6 []))
      (do
        ;; Idle: dim the whole output with one 1x1 scaled buffer
        (doseq [r (concat masks borders)] (place-rect! c r 0 0 0 0 0))
        (send! c vp 2 [cw ch])
        (send! c surface 1 [dim-buf 0 0])
        (send! c surface 2 [0 0 cw ch])
        (send! c surface 6 [])))
    (swap! c assoc :dirty false :last-draw (ec.core.time/monotonic))))

(defn select-region! []
  (let [c (connect-wl!)]
    (try
      (discover-globals! c)
      (let [compositor (bind! c "wl_compositor" 6)
            shm (bind! c "wl_shm" 1)
            sub (bind! c "wl_subcompositor" 1)
            shell (bind! c "zwlr_layer_shell_v1" 1)
            seat (bind! c "wl_seat" 4)
            vp (bind! c "wp_viewporter" 1)
            cursor-mgr (bind! c "wp_cursor_shape_manager_v1" 1)
            surface (allocate! c)
            layer (allocate! c)
            viewport (allocate! c)]
        (when-not (and compositor shm sub shell seat vp)
          (throw "Compositor missing required layer-shell globals"))
        (swap! c merge {:compositor compositor :wl-shm shm :sub sub :shell shell :seat seat
                        :surface surface :layer layer :viewporter vp :vp viewport
                        :cursor-mgr cursor-mgr :last-draw 0})
        (send! c compositor 0 [surface])
        (send! c shell 0 (into [layer surface 0 3] (ec.wl/pack-str "cloncher-screenshot")))
        (send! c layer 1 [15]) ;; anchor all edges
        (send! c layer 0 [0 0])
        (send! c layer 2 [-1]) ;; exclusive zone -1
        (send! c layer 4 [1])  ;; exclusive keyboard
        (send! c vp 1 [viewport surface])
        (let [clear-buf (solid-buffer! c 0)
              dim-buf (solid-buffer! c 0x58000000)
              border-buf (solid-buffer! c 0xffb9d65b)
              masks (vec (repeatedly 4 #(make-rect-layer! c)))
              borders (vec (repeatedly 4 #(make-rect-layer! c)))]
          (swap! c merge {:clear-buf clear-buf :dim-buf dim-buf :border-buf border-buf
                          :masks masks :borders borders}))
        (send! c surface 6 [])
        (loop []
          (let [st @c]
            (cond
              (:done st) (:result st)
              (:closed? st) nil
              :else
              (do
                (when (and (:canvas st) (:dirty st)
                           (>= (- (ec.core.time/monotonic) (:last-draw st)) 8))
                  (draw-selection! c))
                (when-let [msgs (pump-once! c 16)]
                  (doseq [{:keys [obj op words]} msgs]
                    (let [st @c]
                      (cond
                        (and (= obj 1) (zero? op))
                        (throw (str "Wayland error: " (:str (ec.wl/unpack-str words 2))))

                        (= obj (:layer st))
                        (if (= op 1)
                          (swap! c assoc :closed? true)
                          (let [[serial w h] words]
                            (send! c obj 6 [serial])
                            (swap! c assoc :canvas [w h] :dirty true)))

                        (and (= obj (:seat st)) (zero? op))
                        (do (when (and (pos? (bit-and (first words) 2)) (not (:keyboard st)))
                              (let [id (allocate! c)]
                                (send! c obj 1 [id])
                                (swap! c assoc :keyboard id)))
                            (when (and (pos? (bit-and (first words) 1)) (not (:pointer st)))
                              (let [id (allocate! c)]
                                (send! c obj 0 [id])
                                (swap! c assoc :pointer id)
                                (when-let [cm (:cursor-mgr st)]
                                  (let [cd (allocate! c)]
                                    (send! c cm 1 [cd id])
                                    (swap! c assoc :cursor-dev cd))))))

                        (and (= obj (:keyboard st)) (= op 3))
                        (let [code (nth words 2) down (nth words 3)]
                          (when (and (= 1 down) (= 1 code)) ;; Escape
                            (swap! c assoc :done true :result nil)))

                        (= obj (:pointer st))
                        (case op
                          0 (let [serial (first words)
                                  x (quot (signed (nth words 2)) 256)
                                  y (quot (signed (nth words 3)) 256)]
                              (when-let [cd (:cursor-dev st)]
                                (send! c cd 1 [serial 9])) ;; 9 = crosshair
                              (swap! c assoc :current [x y]))
                          2 (let [x (quot (signed (nth words 1)) 256)
                                  y (quot (signed (nth words 2)) 256)]
                              (swap! c assoc :current [x y] :dirty (boolean (:anchor st))))
                          3 (let [btn (nth words 2) down (nth words 3)]
                              (cond
                                (and (= btn 273) (= down 1))
                                (swap! c assoc :done true :result nil)

                                (and (= btn 272) (= down 1))
                                (swap! c assoc :anchor (or (:current st) [0 0]) :dirty true)

                                (and (= btn 272) (zero? down) (:anchor st))
                                (let [[cw ch] (:canvas st)
                                      box (logic/normalize-box (:anchor st) (or (:current st) (:anchor st)) cw ch)]
                                  (swap! c assoc :done true
                                         :result (when (logic/valid-box? box) box)))))
                          nil)

                        :else nil))))
                (recur))))))
      (finally
        (ec.wl/close-client (:fd @c))))))

;; ---- Wayland zwlr_screencopy_manager_v1 capture (replaces grim) ----

(defn- focused-output-name []
  (try
    (let [[out rc] (ec.sys/cmd "niri" ["msg" "--json" "focused-output"])]
      (when (zero? rc) (get (ec.data.json/decode out) "name")))
    (catch _ nil)))

(defn- bind-outputs! [c]
  (let [bound (mapv (fn [{:keys [global-name version]}]
                      (let [[id _] (bind-global! c global-name "wl_output" 4 version)]
                        {:id id :name nil :done? false}))
                    (:outputs @c))
        sync-id (allocate! c)]
    (swap! c assoc :bound-outputs bound :outputs-synced? false)
    (send! c 1 0 [sync-id])
    (loop [until (+ (ec.core.time/monotonic) 2000)]
      (when-not (:outputs-synced? @c)
        (when (> (ec.core.time/monotonic) until)
          (throw "Timed out reading wl_output metadata"))
        (when-let [msgs (pump-once! c 100)]
          (doseq [{:keys [obj op words]} msgs]
            (cond
              (= obj sync-id)
              (swap! c assoc :outputs-synced? true)
              (= op 4) ;; wl_output.name (v4)
              (let [oname (:str (ec.wl/unpack-str words 0))]
                (swap! c update :bound-outputs
                       (fn [xs] (mapv #(if (= (:id %) obj) (assoc % :name oname) %) xs))))
              :else nil)))
        (recur until)))
    (:bound-outputs @c)))

(defn- encode-png! [raw w h stride wl-format y-invert? out-path]
  (let [fmt (or (logic/pix-fmt wl-format) (throw (str "Unsupported SHM format: " wl-format)))
        row-pixels (quot stride 4)
        filters (vec (remove nil?
                             [(when (> row-pixels w) (str "crop=" w ":" h ":0:0"))
                              (when y-invert? "vflip")]))
        args (vec (concat ["-v" "error" "-y" "-f" "rawvideo" "-pix_fmt" fmt
                           "-s" (str row-pixels "x" h) "-i" "pipe:0"]
                          (when (seq filters) ["-vf" (s/join "," filters)])
                          ["-frames:v" "1" out-path]))
        [err rc] (ec.sys/cmd "ffmpeg" args {:stdin raw})]
    (when-not (zero? rc)
      (throw (str "PNG encode failed: " err)))
    out-path))

(defn capture-output! [region out-path]
  (let [c (connect-wl!)]
    (try
      (discover-globals! c)
      (let [shm (bind! c "wl_shm" 1)
            [sc-gname sc-gver] (get-in @c [:globals "zwlr_screencopy_manager_v1"])]
        (when-not (and shm sc-gname)
          (throw "Compositor does not advertise zwlr_screencopy_manager_v1"))
        (let [[sc-mgr sc-ver] (bind-global! c sc-gname "zwlr_screencopy_manager_v1" 3 sc-gver)
              outputs (bind-outputs! c)
              target (logic/select-output outputs (focused-output-name))]
          (when-not target (throw "No Wayland output found"))
          (let [frame (allocate! c)]
            (swap! c assoc :wl-shm shm :frame frame :buffers [] :y-invert? false
                   :copy-sent? false :ready? false :failed? false)
            (if region
              (send! c sc-mgr 1 [frame 0 (:id target) (:x region) (:y region) (:w region) (:h region)])
              (send! c sc-mgr 0 [frame 0 (:id target)]))
            (let [start-copy!
                  (fn []
                    (when-not (:copy-sent? @c)
                      (let [chosen (or (logic/pick-buffer (:buffers @c))
                                       (throw "No supported SHM format offered by compositor"))
                            {:keys [format width height stride]} chosen
                            size (* stride height)
                            mem (ec.wl/create-shm size)
                            pool (allocate! c)
                            buffer (allocate! c)]
                        (ec.wl/send (:fd @c) shm 0 [pool size] [(:fd mem)])
                        (send! c pool 0 [buffer 0 width height stride format])
                        (send! c pool 1 [])
                        (send! c frame 0 [buffer])
                        (swap! c assoc :copy-sent? true :chosen chosen :mem mem))))]
              (loop [until (+ (ec.core.time/monotonic) 5000)]
                (let [st @c]
                  (cond
                    (:ready? st)
                    (let [{:keys [format width height stride]} (:chosen st)
                          mem (:mem st)
                          raw (ec.io.files/read (str "/proc/self/fd/" (:fd mem)))]
                      (ec.wl/munmap-pool (:pool-id mem))
                      (encode-png! raw width height stride format (:y-invert? st) out-path))

                    (:failed? st)
                    (do (when-let [mem (:mem st)] (ec.wl/munmap-pool (:pool-id mem)))
                        (throw "Screencopy failed"))

                    (> (ec.core.time/monotonic) until)
                    (do (when-let [mem (:mem st)] (ec.wl/munmap-pool (:pool-id mem)))
                        (throw "Screencopy timed out"))

                    :else
                    (do
                      (when-let [msgs (pump-once! c 100)]
                        (doseq [{:keys [obj op words]} msgs]
                          (cond
                            (and (= obj 1) (zero? op))
                            (throw (str "Wayland error: " (:str (ec.wl/unpack-str words 2))))

                            (= obj frame)
                            (case op
                              0 (let [[fmt w h stride] words]
                                  (swap! c update :buffers conj {:format fmt :width w :height h :stride stride})
                                  (when (< sc-ver 3) (start-copy!)))
                              1 (swap! c assoc :y-invert? (pos? (bit-and (first words) 1)))
                              2 (swap! c assoc :ready? true)
                              3 (swap! c assoc :failed? true)
                              6 (start-copy!)
                              nil)

                            :else nil)))
                      (recur until)))))))))
      (finally
        (ec.wl/close-client (:fd @c))))))

(defn- capture-window! [out-path]
  (let [[_ rc] (ec.sys/cmd "niri" ["msg" "action" "screenshot-window"
                                   "--write-to-disk" "true" "--path" out-path])]
    (when-not (zero? rc) (throw "Window screenshot failed"))
    (loop [i 0]
      (if (ec.io.files/file? out-path)
        out-path
        (if (>= i 50)
          (throw "Window screenshot timed out")
          (do (ec.sys/sleep-ms 50) (recur (inc i))))))))

(defn- timestamp []
  (let [[out rc] (ec.sys/cmd "date" ["+%Y%m%d-%H%M%S"])]
    (if (zero? rc) (s/trim out) (str (ec.core.time/system-time :second)))))

(defn- copy-clipboard! [path]
  (when (ec.sys/find-exec "wl-copy")
    (let [raw (ec.io.files/read path)]
      (ec.sys/cmd "wl-copy" ["--type" "image/png"] {:stdin raw}))))

(defn- notify! [path]
  (when (ec.sys/find-exec "notify-send")
    (ec.sys/cmd "notify-send" ["-a" "Screenshot" "-i" path "Screenshot saved" path])))

(defn- ensure-parent! [path]
  (when-let [cut (s/last-index-of path "/")]
    (when (pos? cut)
      (ec.io.files/mkdir-p (subs path 0 cut)))))

(defn run [args]
  (try
    (let [{:keys [mode output copy? notify? delay-ms]} (logic/parse-args args)]
      (when (pos? delay-ms) (ec.sys/sleep-ms delay-ms))
      (if (= mode "select")
        (if-let [box (select-region!)]
          (do (println (logic/format-slurp box)) 0)
          1)
        (let [path (or output (logic/default-output-path (ec.sys/env "HOME") (timestamp)))]
          (ensure-parent! path)
          (case mode
            "region"
            (if-let [box (select-region!)]
              (do
                ;; Brief settle so compositor finishes unmapping the selection overlay
                (ec.sys/sleep-ms 40)
                (capture-output! box path)
                (when copy? (copy-clipboard! path))
                (when notify? (notify! path))
                (println path)
                0)
              1)

            "screen"
            (do
              (capture-output! nil path)
              (when copy? (copy-clipboard! path))
              (when notify? (notify! path))
              (println path)
              0)

            "window"
            (do
              (capture-window! path)
              (when copy? (copy-clipboard! path))
              (when notify? (notify! path))
              (println path)
              0)

            (do (println "Usage: screenshot [region|screen|window|select] [--output PATH] [--no-copy] [--no-notify] [--delay MS]")
                2)))))
    (catch e
      (println (str "screenshot: " e))
      1)))
