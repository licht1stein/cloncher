(ns screenshot (:require [screenshot-logic :as logic] [surface.gpu.wayland :as wl]
                         [ec.str :as s]))

;; Pure-Enchant Wayland screenshot & annotation tool:
;; - Translucent fullscreen layer-shell region selector (replaces slurp)
;; - zwlr_screencopy_manager_v1 capture into wl_shm (replaces grim)
;; - Native Wayland preview & annotation overlay (replaces satty)
;; - Lossless PNG compositing & encoding via ffmpeg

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

;; ---- 1x1 SHM buffers & synchronized rect subsurfaces ----

(defn- raw-1x1-buffer!
  "Create a 1x1 ARGB8888 wl_buffer from a 4-byte ASCII/NUL premultiplied BGRA string."
  [c bytes4]
  (let [mem (ec.wl/create-shm 4)
        pool (allocate! c)
        buffer (allocate! c)
        {:keys [fd wl-shm]} @c]
    (when bytes4 (ec.unix/write (:fd mem) bytes4))
    (ec.wl/send fd wl-shm 0 [pool 4] [(:fd mem)])
    (send! c pool 0 [buffer 0 1 1 4 0]) ;; ARGB8888
    (send! c pool 1 [])
    (ec.wl/munmap-pool (:pool-id mem))
    buffer))

(defn- opaque-1x1-buffer!
  "Create a 1x1 opaque ARGB8888 wl_buffer from a 0xffRRGGBB integer."
  [c argb]
  (let [mem (ec.wl/create-shm 4)
        pool (allocate! c)
        buffer (allocate! c)
        fb (ec.gfx/create 1 1)
        {:keys [fd wl-shm]} @c]
    (ec.gfx/fill-rect fb 0 0 1 1 argb)
    (ec.wl/copy-fb-to-shm fb (:pool-id mem) 0)
    (ec.wl/send fd wl-shm 0 [pool 4] [(:fd mem)])
    (send! c pool 0 [buffer 0 1 1 4 0])
    (send! c pool 1 [])
    (ec.wl/munmap-pool (:pool-id mem))
    buffer))

(defn- make-rect-layer! [c parent-surface]
  (let [{:keys [compositor sub viewporter]} @c
        s (allocate! c)
        child (allocate! c)
        svp (allocate! c)
        region (allocate! c)]
    (send! c compositor 0 [s])
    (send! c sub 1 [child s parent-surface])
    (send! c viewporter 1 [svp s])
    (send! c compositor 1 [region])
    (send! c s 5 [region])
    (send! c region 0 [])
    {:surface s :child child :vp svp}))

(defn- place-rect! [c {:keys [surface child vp]} buffer x y w h]
  (if (and (pos? w) (pos? h) (pos? buffer))
    (do (send! c child 1 [x y])
        (send! c vp 2 [w h])
        (send! c surface 1 [buffer 0 0])
        (send! c surface 2 [0 0 w h])
        (send! c surface 6 []))
    (do (send! c surface 1 [0 0 0])
        (send! c surface 6 []))))

(defn- upload-raw-buffer!
  "Upload raw pixel bytes into a wl_buffer of (w, h, stride, format)."
  [c raw w h stride wl-format]
  (let [size (* stride h)
        mem (ec.wl/create-shm size)
        pool (allocate! c)
        buffer (allocate! c)
        {:keys [fd wl-shm]} @c]
    (ec.unix/write (:fd mem) raw)
    (ec.wl/send fd wl-shm 0 [pool size] [(:fd mem)])
    (send! c pool 0 [buffer 0 w h stride wl-format])
    (send! c pool 1 [])
    (ec.wl/munmap-pool (:pool-id mem))
    buffer))

(defn- upload-fb-buffer!
  "Upload an ec.gfx framebuffer (w x h) into an opaque XRGB8888 wl_buffer."
  [c fb w h]
  (let [stride (* w 4)
        size (* stride h)
        mem (ec.wl/create-shm size)
        pool (allocate! c)
        buffer (allocate! c)
        {:keys [fd wl-shm]} @c]
    (ec.wl/copy-fb-to-shm fb (:pool-id mem) 0)
    (ec.wl/send fd wl-shm 0 [pool size] [(:fd mem)])
    (send! c pool 0 [buffer 0 w h stride 1]) ;; XRGB8888
    (send! c pool 1 [])
    (ec.wl/munmap-pool (:pool-id mem))
    buffer))

;; ---- Interactive region selector (replaces slurp) ----

(defn- draw-selection! [c]
  (let [{:keys [canvas anchor current surface vp clear-buf dim-buf border-buf masks borders]} @c
        [cw ch] canvas]
    (if (and anchor current)
      (let [{:keys [x y w h]} (logic/normalize-box anchor current cw ch)
            bw 2]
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
        (let [clear-buf (raw-1x1-buffer! c nil)
              dim-buf (raw-1x1-buffer! c "\u0000\u0000\u0000X") ;; 35% translucent black
              border-buf (opaque-1x1-buffer! c 0xffb9d65b)
              masks (vec (repeatedly 4 #(make-rect-layer! c surface)))
              borders (vec (repeatedly 4 #(make-rect-layer! c surface)))]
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

(defn capture-raw!
  "Capture output (or region) via zwlr_screencopy_manager_v1.
   Returns {:raw bytes :width w :height h :stride stride :format fmt :y-invert? bool}."
  [region]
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
                      {:raw raw :width width :height height :stride stride
                       :format format :y-invert? (:y-invert? st)})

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

(defn- decode-png-raw! [png-path]
  (let [[probe rc] (ec.sys/cmd "ffprobe" ["-v" "quiet" "-print_format" "json" "-show_streams" png-path])]
    (when-not (zero? rc) (throw "Could not probe captured window PNG"))
    (let [stream (first (get (ec.data.json/decode probe) "streams"))
          w (get stream "width")
          h (get stream "height")
          [raw rc2] (ec.sys/cmd "ffmpeg" ["-v" "error" "-i" png-path "-frames:v" "1"
                                          "-pix_fmt" "bgra" "-f" "rawvideo" "pipe:1"])]
      (when-not (zero? rc2) (throw "Could not decode window PNG"))
      {:raw raw :width w :height h :stride (* w 4) :format 0 :y-invert? false})))

(defn encode-png!
  "Composite optional annotations onto captured raw pixels and write PNG to out-path."
  [{:keys [raw width height stride format y-invert?]} annotations out-path]
  (let [fmt (or (logic/pix-fmt format) (throw (str "Unsupported SHM format: " format)))
        row-pixels (quot stride 4)
        filters (vec (concat
                       (remove nil?
                               [(when (> row-pixels width) (str "crop=" width ":" height ":0:0"))
                                (when y-invert? "vflip")])
                       (logic/annotation-filters annotations width height)))
        args (vec (concat ["-v" "error" "-y" "-f" "rawvideo" "-pix_fmt" fmt
                           "-s" (str row-pixels "x" height) "-i" "pipe:0"]
                          (when (seq filters) ["-vf" (s/join "," filters)])
                          ["-frames:v" "1" out-path]))
        [err rc] (ec.sys/cmd "ffmpeg" args {:stdin raw})]
    (when-not (zero? rc)
      (throw (str "PNG encode failed: " err)))
    out-path))

;; ---- Native Wayland Preview & Annotation Overlay (replaces satty) ----

(def toolbar-w 620)
(def toolbar-h 32)

(defn- render-toolbar! [c]
  (let [{:keys [tool color-idx items toolbar-fb toolbar-layer canvas]} @c
        [cw ch] canvas
        fb (or toolbar-fb (ec.gfx/create toolbar-w toolbar-h))
        col (nth logic/palette color-idx)
        t-label (case tool :rect "RECT" :highlight "HIGHLIGHT" :redact "REDACT" "RECT")
        txt (str "[" t-label "]  R:Rect H:Hi B:Redact  1-4:" (:name col)
                 "  ^Z:Undo(" (count items) ")  ^C:Copy  Enter:Save  Esc")]
    (ec.gfx/fill-rect fb 0 0 toolbar-w toolbar-h 0xff0a1512)
    ;; Outer 1px border
    (ec.gfx/fill-rect fb 0 0 toolbar-w 1 0xff344c42)
    (ec.gfx/fill-rect fb 0 (- toolbar-h 1) toolbar-w 1 0xff344c42)
    (ec.gfx/fill-rect fb 0 0 1 toolbar-h 0xff344c42)
    (ec.gfx/fill-rect fb (- toolbar-w 1) 0 1 toolbar-h 0xff344c42)
    ;; Color swatch
    (ec.gfx/fill-rect fb 10 8 14 16 (:argb col))
    ;; Text
    (ec.gfx/draw-text-aa fb 32 9 txt 0xffdae5df "mono" 12)
    (let [buf (upload-fb-buffer! c fb toolbar-w toolbar-h)
          tx (quot (- cw toolbar-w) 2)
          ty (- ch toolbar-h 12)]
      (swap! c assoc :toolbar-fb fb)
      (place-rect! c toolbar-layer buf tx ty toolbar-w toolbar-h))))

(defn- ensure-pool-layers! [c needed]
  (let [have (count (:ann-layers @c))]
    (when (> needed have)
      (let [parent (:surface @c)
            extra (vec (repeatedly (- needed have) #(make-rect-layer! c parent)))]
        (swap! c update :ann-layers into extra)))))

(defn- draw-annotations! [c]
  (let [{:keys [canvas img-rect img-buf img-layer items anchor current tool color-idx
                surface vp dim-buf color-bufs hl-bufs redact-buf]} @c
        [cw ch] canvas
        {:keys [x y w h]} img-rect
        preview-item (when (and anchor current)
                       (let [box (logic/normalize-box anchor current w h)]
                         (when (logic/valid-box? box)
                           (assoc box :tool tool :color-idx color-idx))))
        all-items (if preview-item (conj items preview-item) items)
        ;; Each rect needs 4 layers; highlight/redact needs 1 layer
        rects (reduce (fn [acc item]
                        (let [ix (+ x (:x item)) iy (+ y (:y item))
                              iw (:w item) ih (:h item)
                              ci (:color-idx item)]
                          (case (:tool item)
                            :highlight (conj acc [(nth hl-bufs ci) ix iy iw ih])
                            :redact    (conj acc [redact-buf ix iy iw ih])
                            (let [buf (nth color-bufs ci) bw 2]
                              (into acc [[buf ix iy iw bw]
                                         [buf ix (- (+ iy ih) bw) iw bw]
                                         [buf ix iy bw ih]
                                         [buf (- (+ ix iw) bw) iy bw ih]])))))
                      [] all-items)]
    (ensure-pool-layers! c (count rects))
    (let [layers (:ann-layers @c)]
      (send! c vp 2 [cw ch])
      (send! c surface 1 [dim-buf 0 0])
      (send! c surface 2 [0 0 cw ch])
      (place-rect! c img-layer img-buf x y w h)
      (doseq [i (range (count layers))]
        (if (< i (count rects))
          (let [[buf rx ry rw rh] (nth rects i)]
            (place-rect! c (nth layers i) buf rx ry rw rh))
          (place-rect! c (nth layers i) 0 0 0 0 0)))
      (render-toolbar! c)
      (send! c surface 6 [])
      (swap! c assoc :dirty false :last-draw (ec.core.time/monotonic)))))

(defn annotate!
  "Display captured image in a fullscreen Wayland overlay with live annotation.
   Returns {:action :copy|:save :annotations [...]} or nil if cancelled."
  [{:keys [raw width height stride format] :as capture}]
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
                        :cursor-mgr cursor-mgr :last-draw 0
                        :tool :rect :color-idx 0 :items [] :ann-layers [] :ctrl? false})
        (send! c compositor 0 [surface])
        (send! c shell 0 (into [layer surface 0 3] (ec.wl/pack-str "cloncher-annotate")))
        (send! c layer 1 [15])
        (send! c layer 0 [0 0])
        (send! c layer 2 [-1])
        (send! c layer 4 [1])
        (send! c vp 1 [viewport surface])
        (let [dim-buf (raw-1x1-buffer! c "\u0000\u0000\u0000\u0070") ;; dark backdrop
              redact-buf (opaque-1x1-buffer! c 0xff0a1512)
              color-bufs (mapv #(opaque-1x1-buffer! c (:argb %)) logic/palette)
              hl-bufs (mapv #(raw-1x1-buffer! c (:hl %)) logic/palette)
              img-buf (upload-raw-buffer! c raw width height stride format)
              img-layer (make-rect-layer! c surface)
              toolbar-layer (make-rect-layer! c surface)]
          (swap! c merge {:dim-buf dim-buf :redact-buf redact-buf
                          :color-bufs color-bufs :hl-bufs hl-bufs
                          :img-buf img-buf :img-layer img-layer
                          :toolbar-layer toolbar-layer}))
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
                  (draw-annotations! c))
                (when-let [msgs (pump-once! c 16)]
                  (doseq [{:keys [obj op words]} msgs]
                    (let [st @c]
                      (cond
                        (and (= obj 1) (zero? op))
                        (throw (str "Wayland error: " (:str (ec.wl/unpack-str words 2))))

                        (= obj (:layer st))
                        (if (= op 1)
                          (swap! c assoc :closed? true)
                          (let [[serial w h] words
                                rect (logic/fit-image width height w h)]
                            (send! c obj 6 [serial])
                            (swap! c assoc :canvas [w h] :img-rect rect :dirty true)))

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

                        (and (= obj (:keyboard st)) (= op 4)) ;; modifiers
                        (let [mods (bit-or (nth words 1) (nth words 2))]
                          (swap! c assoc :ctrl? (pos? (bit-and mods 4))))

                        (and (= obj (:keyboard st)) (= op 3)) ;; key
                        (let [code (nth words 2) down (nth words 3) ctrl? (:ctrl? st)
                              finish! (fn [action]
                                        (let [{:keys [w h]} (:img-rect st)
                                              mapped (mapv (fn [it]
                                                             (let [b (logic/display->image-box it w h width height)]
                                                               (assoc b :tool (:tool it)
                                                                        :color (:hex (nth logic/palette (:color-idx it))))))
                                                           (:items st))]
                                          (swap! c assoc :done true :result {:action action :annotations mapped})))]
                          (when (= 1 down)
                            (cond
                              (= code 1)  (swap! c assoc :done true :result nil)               ;; Escape
                              (= code 28) (finish! :save)                                      ;; Enter
                              (and ctrl? (= code 46)) (finish! :copy)                          ;; Ctrl+C
                              (and ctrl? (= code 31)) (finish! :save)                          ;; Ctrl+S
                              (or (and ctrl? (= code 44)) (= code 22))                         ;; Ctrl+Z or U
                              (swap! c (fn [s] (assoc s :items (if (seq (:items s)) (pop (:items s)) []) :dirty true)))
                              (= code 19) (swap! c assoc :tool :rect :dirty true)              ;; R
                              (= code 35) (swap! c assoc :tool :highlight :dirty true)         ;; H
                              (= code 48) (swap! c assoc :tool :redact :dirty true)            ;; B
                              (= code 2)  (swap! c assoc :color-idx 0 :dirty true)             ;; 1 Red
                              (= code 3)  (swap! c assoc :color-idx 1 :dirty true)             ;; 2 Green
                              (= code 4)  (swap! c assoc :color-idx 2 :dirty true)             ;; 3 Yellow
                              (= code 5)  (swap! c assoc :color-idx 3 :dirty true)             ;; 4 Blue
                              :else nil)))

                        (= obj (:pointer st))
                        (let [{:keys [x y w h]} (or (:img-rect st) {:x 0 :y 0 :w 1 :h 1})]
                          (case op
                            0 (let [serial (first words)
                                    px (quot (signed (nth words 2)) 256)
                                    py (quot (signed (nth words 3)) 256)]
                                (when-let [cd (:cursor-dev st)]
                                  (send! c cd 1 [serial 9]))
                                (swap! c assoc :current [(- px x) (- py y)]))
                            2 (let [px (quot (signed (nth words 1)) 256)
                                    py (quot (signed (nth words 2)) 256)]
                                (swap! c assoc :current [(- px x) (- py y)] :dirty (boolean (:anchor st))))
                            3 (let [btn (nth words 2) down (nth words 3)]
                                (cond
                                  (and (= btn 273) (= down 1))
                                  (swap! c (fn [s] (assoc s :items (if (seq (:items s)) (pop (:items s)) [])
                                                            :anchor nil :dirty true)))

                                  (and (= btn 272) (= down 1))
                                  (swap! c assoc :anchor (or (:current st) [0 0]) :dirty true)

                                  (and (= btn 272) (zero? down) (:anchor st))
                                  (let [box (logic/normalize-box (:anchor st) (or (:current st) (:anchor st)) w h)]
                                    (swap! c (fn [s]
                                               (assoc s :anchor nil :dirty true
                                                        :items (if (logic/valid-box? box)
                                                                 (conj (:items s) (assoc box :tool (:tool s)
                                                                                           :color-idx (:color-idx s)))
                                                                 (:items s))))))))
                            nil))

                        :else nil))))
                (recur))))))
      (finally
        (ec.wl/close-client (:fd @c))))))

;; ---- Window capture & post-capture actions ----

(defn- capture-window-raw! []
  (let [tmp (str (or (ec.sys/env "XDG_RUNTIME_DIR") "/tmp")
                 "/cloncher-win-" (ec.core.time/monotonic-time :nanosecond) ".png")
        [_ rc] (ec.sys/cmd "niri" ["msg" "action" "screenshot-window"
                                   "--write-to-disk" "true" "--path" tmp])]
    (when-not (zero? rc) (throw "Window screenshot failed"))
    (try
      (loop [i 0]
        (if (ec.io.files/file? tmp)
          (decode-png-raw! tmp)
          (if (>= i 50)
            (throw "Window screenshot timed out")
            (do (ec.sys/sleep-ms 50) (recur (inc i))))))
      (finally
        (ec.sys/cmd "rm" ["-f" tmp])))))

(defn- timestamp []
  (let [[out rc] (ec.sys/cmd "date" ["+%Y%m%d-%H%M%S"])]
    (if (zero? rc) (s/trim out) (str (ec.core.time/system-time :second)))))

(defn- copy-clipboard! [path]
  (when (ec.sys/find-exec "wl-copy")
    (let [raw (ec.io.files/read path)]
      (ec.sys/cmd "wl-copy" ["--type" "image/png"] {:stdin raw}))))

(defn- notify! [title body icon-path]
  (when (ec.sys/find-exec "notify-send")
    (ec.sys/cmd "notify-send" ["-a" "Screenshot" "-i" icon-path title body])))

(defn- ensure-parent! [path]
  (when-let [cut (s/last-index-of path "/")]
    (when (pos? cut)
      (ec.io.files/mkdir-p (subs path 0 cut)))))

(defn- deliver! [capture {:keys [output copy? notify? annotate?]}]
  (let [decision (if annotate?
                   (annotate! capture)
                   {:action :save :annotations []})]
    (if-not decision
      1
      (let [{:keys [action annotations]} decision]
        (if (= action :copy)
          (let [tmp (str (or (ec.sys/env "XDG_RUNTIME_DIR") "/tmp")
                         "/cloncher-copy-" (ec.core.time/monotonic-time :nanosecond) ".png")]
            (try
              (encode-png! capture annotations tmp)
              (copy-clipboard! tmp)
              (when notify? (notify! "Screenshot copied" "Copied to clipboard" tmp))
              0
              (finally
                (ec.sys/cmd "rm" ["-f" tmp]))))
          (let [path (or output (logic/default-output-path (ec.sys/env "HOME") (timestamp)))]
            (ensure-parent! path)
            (encode-png! capture annotations path)
            (when copy? (copy-clipboard! path))
            (when notify? (notify! "Screenshot saved" path path))
            (println path)
            0))))))

(defn run [args]
  (try
    (let [{:keys [mode delay-ms] :as opts} (logic/parse-args args)]
      (when (pos? delay-ms) (ec.sys/sleep-ms delay-ms))
      (case mode
        "select"
        (if-let [box (select-region!)]
          (do (println (logic/format-slurp box)) 0)
          1)

        "region"
        (if-let [box (select-region!)]
          (do (ec.sys/sleep-ms 40)
              (deliver! (capture-raw! box) opts))
          1)

        "screen"
        (deliver! (capture-raw! nil) opts)

        "window"
        (deliver! (capture-window-raw!) opts)

        (do (println "Usage: screenshot [region|screen|window|select] [--output PATH] [--no-annotate] [--no-copy] [--no-notify] [--delay MS]")
            2)))
    (catch e
      (println (str "screenshot: " e))
      1)))
