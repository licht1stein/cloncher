(ns screenshot (:require [screenshot-logic :as logic] [scene :as scene]
                         [surface.gpu.wayland :as wl] [clojure.string :as s]))

;; Pure-Enchant Wayland screenshot & annotation tool:
;; - Translucent fullscreen layer-shell region selector with arrow cursor & size badge
;; - zwlr_screencopy_manager_v1 capture into wl_shm (replaces grim)
;; - Native Wayland preview & annotation overlay with arrows, auto-increment
;;   numbered stamps, rectangles, highlights, Gaussian blur, and clickable toolbar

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

;; ---- SHM buffers & synchronized rect subsurfaces ----

(defn- raw-1x1-buffer! [c bytes4]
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

(defn- opaque-1x1-buffer! [c argb]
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

(defn- upload-raw-buffer! [c raw w h stride wl-format]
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

(def ui-font
  (let [[out rc] (ec.sys/cmd "fc-match" ["-f" "%{file}" "JetBrainsMono Nerd Font"])]
    (if (and (zero? rc) (seq (s/trim out))) (s/trim out) "DejaVu-Sans-Mono")))

(defn- px [scale n]
  (int (+ 0.5 (* (double scale) (double n)))))

;; ---- Interactive region selector (replaces slurp) ----

(def badge-w 108)
(def badge-h 28)

(defn- draw-size-badge! [c x y w h cw]
  (let [{:keys [badge-layer badge-buf badge-at scale]} @c
        now (ec.core.time/monotonic)
        bx (min (max 4 (- cw badge-w 4)) x)
        by (if (>= y (+ badge-h 8)) (- y badge-h 6) (+ y 6))]
    ;; Reposition existing badge at 120fps; only re-render text via magick every ~90ms
    (if (and badge-buf (< (- now (or badge-at 0)) 90))
      (place-rect! c badge-layer badge-buf bx by badge-w badge-h)
      (let [sc (max 1.0 (double (or scale 1.0)))
            pw (px sc badge-w)
            ph (px sc badge-h)
            bg (str (get scene/colors "terminal_background" "#0a1512") "ee")
            primary (get scene/colors "primary" "#b9d65b")
            fg (get scene/colors "terminal_foreground" "#dae5df")
            label (str w "×" h)
            [raw rc] (ec.sys/cmd "magick"
                                 ["-size" (str pw "x" ph) "xc:none"
                                  "-fill" bg "-stroke" primary "-strokewidth" (str (max 1 (px sc 1)))
                                  "-draw" (str "roundrectangle 1,1 " (- pw 2) "," (- ph 2) " " (px sc 7) "," (px sc 7))
                                  "-font" ui-font "-pointsize" (str (max 11 (px sc 12)))
                                  "-fill" fg "-stroke" "none" "-gravity" "Center"
                                  "-annotate" "+0+0" label
                                  "-depth" "8" "bgra:-"])]
        (when (and (zero? rc) (= (ec.data.bytes/size raw) (* pw ph 4)))
          (let [buf (upload-raw-buffer! c raw pw ph (* pw 4) 0)]
            (swap! c assoc :badge-buf buf :badge-at now)
            (place-rect! c badge-layer buf bx by badge-w badge-h)))))))

(defn- draw-selection! [c]
  (let [{:keys [canvas anchor current surface vp clear-buf dim-buf border-buf masks borders badge-layer]} @c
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
              (place-rect! c (nth borders 3) border-buf (- (+ x w) bw) y bw h)
              (draw-size-badge! c x y w h cw))
          (do (doseq [b borders] (place-rect! c b 0 0 0 0 0))
              (place-rect! c badge-layer 0 0 0 0 0)))
        (send! c surface 6 []))
      (do
        (doseq [r (concat masks borders [badge-layer])] (place-rect! c r 0 0 0 0 0))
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
        (send! c layer 1 [15])
        (send! c layer 0 [0 0])
        (send! c layer 2 [-1])
        (send! c layer 4 [1])
        (send! c vp 1 [viewport surface])
        (when-let [fmgr (bind! c "wp_fractional_scale_manager_v1" 1)]
          (let [fid (allocate! c)]
            (send! c fmgr 1 [fid surface])
            (swap! c assoc :fraction fid)))
        (let [clear-buf (raw-1x1-buffer! c nil)
              dim-buf (raw-1x1-buffer! c "\u0000\u0000\u0000X") ;; 35% translucent black
              border-buf (opaque-1x1-buffer! c 0xffb9d65b)
              masks (vec (repeatedly 4 #(make-rect-layer! c surface)))
              borders (vec (repeatedly 4 #(make-rect-layer! c surface)))
              badge-layer (make-rect-layer! c surface)]
          (swap! c merge {:clear-buf clear-buf :dim-buf dim-buf :border-buf border-buf
                          :masks masks :borders borders :badge-layer badge-layer}))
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

                        (= obj (:fraction st))
                        (swap! c assoc :scale (/ (double (first words)) 120.0) :dirty true)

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
                                (send! c cd 1 [serial 8])) ;; 8 = crosshair cursor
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

;; ---- Wayland zwlr_screencopy_manager_v1 capture ----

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
              (= op 4)
              (let [oname (:str (ec.wl/unpack-str words 0))]
                (swap! c update :bound-outputs
                       (fn [xs] (mapv #(if (= (:id %) obj) (assoc % :name oname) %) xs))))
              :else nil)))
        (recur until)))
    (:bound-outputs @c)))

(defn- normalize-to-bgra!
  "Normalize any SHM format / stride / y-invert capture into tightly packed BGRA."
  [{:keys [raw width height stride format y-invert?]}]
  (if (and (zero? format) (= stride (* width 4)) (not y-invert?))
    {:raw raw :width width :height height :stride stride :format 0}
    (let [fmt (or (logic/pix-fmt format) (throw (str "Unsupported SHM format: " format)))
          row-pixels (quot stride 4)
          filters (vec (remove nil?
                               [(when (> row-pixels width) (str "crop=" width ":" height ":0:0"))
                                (when y-invert? "vflip")]))
          args (vec (concat ["-v" "error" "-f" "rawvideo" "-pix_fmt" fmt
                             "-s" (str row-pixels "x" height) "-i" "pipe:0"]
                            (when (seq filters) ["-vf" (s/join "," filters)])
                            ["-frames:v" "1" "-pix_fmt" "bgra" "-f" "rawvideo" "pipe:1"]))
          [out rc] (ec.sys/cmd "ffmpeg" args {:stdin raw})]
      (when-not (zero? rc) (throw "Could not normalize captured buffer"))
      {:raw out :width width :height height :stride (* width 4) :format 0})))

(defn capture-raw! [region]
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
                          raw (ec.io.files/read (str "/proc/self/fd/" (:fd mem)))
                          cap {:raw raw :width width :height height :stride stride
                               :format format :y-invert? (:y-invert? st)}]
                      (ec.wl/munmap-pool (:pool-id mem))
                      ;; Skip ffmpeg on open if already tightly-packed ARGB/XRGB
                      (if (and (or (= format 0) (= format 1))
                               (= stride (* width 4))
                               (not (:y-invert? st)))
                        cap
                        (normalize-to-bgra! cap)))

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
      {:raw raw :width w :height h :stride (* w 4) :format 0})))

(defn encode-png!
  "Composite annotations onto captured pixels and write lossless PNG to out-path."
  [capture annotations out-path]
  (let [{:keys [raw width height]} (normalize-to-bgra! capture)
        draw-args (logic/magick-annotation-args annotations width height nil)
        args (vec (concat ["-size" (str width "x" height) "-depth" "8" "bgra:-"]
                          draw-args
                          ["-depth" "8" (str "png:" out-path)]))
        [err rc] (ec.sys/cmd "magick" args {:stdin raw})]
    (when-not (zero? rc)
      (throw (str "PNG encode failed: " err)))
    out-path))

;; ---- Native Wayland Preview & Annotation Overlay ----

(defn- render-toolbar! [c]
  (let [{:keys [tool color-idx items toolbar-layer canvas scale]} @c
        [cw ch] canvas
        sc (max 1.0 (double (or scale 1.0)))
        pw (px sc logic/toolbar-w)
        ph (px sc logic/toolbar-h)
        args (conj (logic/toolbar-magick-args tool color-idx items sc ui-font scene/colors)
                   "-depth" "8" "bgra:-")
        [raw rc] (ec.sys/cmd "magick" args)]
    (when (and (zero? rc) (= (ec.data.bytes/size raw) (* pw ph 4)))
      (let [buf (upload-raw-buffer! c raw pw ph (* pw 4) 0)
            tr (logic/toolbar-rect cw ch)]
        (place-rect! c toolbar-layer buf (:x tr) (:y tr) logic/toolbar-w logic/toolbar-h)
        (swap! c assoc :toolbar-dirty? false)))))

(defn- ensure-drag-layers! [c needed]
  (let [have (count (:drag-layers @c))]
    (when (> needed have)
      (let [parent (:surface @c)
            extra (vec (repeatedly (- needed have) #(make-rect-layer! c parent)))]
        (swap! c update :drag-layers into extra)))))

(defn- rebuild-ann-overlay! [c]
  ;; HiDPI physical-resolution transparent overlay; :blur reads cropped regions from tmpfs capture.
  (let [{:keys [items img-rect ann-layer scale src-cap]} @c
        {:keys [x y w h]} img-rect
        sc (max 1.0 (double (or scale 1.0)))
        pw (px sc w)
        ph (px sc h)]
    (if (empty? items)
      (do (place-rect! c ann-layer 0 0 0 0 0)
          (swap! c assoc :needs-bake? false))
      (let [mapped (mapv #(logic/map-item-to-image % w h pw ph) items)
            draw-args (logic/magick-annotation-args mapped pw ph src-cap)
            args (vec (concat ["-size" (str pw "x" ph) "xc:none"]
                              draw-args
                              ["-depth" "8" "bgra:-"]))
            [raw rc] (ec.sys/cmd "magick" args)]
        (when (and (zero? rc) (= (ec.data.bytes/size raw) (* pw ph 4)))
          (let [buf (upload-raw-buffer! c raw pw ph (* pw 4) 0)]
            (place-rect! c ann-layer buf x y w h)))
        (swap! c assoc :needs-bake? false)))))

(defn- unscale [n sc]
  (let [d (double sc)]
    (if (not= d 0) (int (+ 0.5 (/ (double n) d))) n)))

(defn- render-text-edit! [c]
  (let [{:keys [text-edit text-layer img-rect scale]} @c]
    (if-not text-edit
      (do (place-rect! c text-layer 0 0 0 0 0)
          (swap! c assoc :text-dirty? false))
      (let [{:keys [x y w h]} img-rect
            sc (max 1.0 (double (or scale 1.0)))
            dim (max (px sc w) (px sc h))
            color (:hex (nth logic/palette (:color-idx text-edit)))
            {:keys [args pad] bw :w bh :h} (logic/text-edit-magick-args (:text text-edit) color dim)
            [raw rc] (ec.sys/cmd "magick" args)]
        (when (and (zero? rc) (= (ec.data.bytes/size raw) (* bw bh 4)))
          (let [buf (upload-raw-buffer! c raw bw bh (* bw 4) 0)
                lw (max 1 (unscale bw sc))
                lh (max 1 (unscale bh sc))
                lpad (unscale pad sc)]
            (place-rect! c text-layer buf (- (+ x (:x text-edit)) lpad) (- (+ y (:y text-edit)) lpad) lw lh)))
        (swap! c assoc :text-dirty? false)))))

(defn- draw-annotate! [c]
  (when (:needs-bake? @c)
    (rebuild-ann-overlay! c))
  (when (:text-dirty? @c)
    (render-text-edit! c))
  (let [{:keys [canvas img-rect img-buf img-layer frame-layers anchor current tool color-idx
                surface vp dim-buf frame-buf color-bufs hl-bufs blur-buf
                base-dirty? toolbar-dirty?]} @c
        [cw ch] canvas
        {:keys [x y w h]} img-rect
        ;; Live 120fps drag rubber-band preview (zero magick during drag!)
        drag-rects
        (if (and anchor current)
          (case tool
            :arrow
            (let [pts (logic/arrow-preview-dots anchor current 16)
                  buf (nth color-bufs color-idx)]
              (mapv (fn [[px py]] [buf (+ x px -2) (+ y py -2) 5 5]) pts))

            :highlight
            (let [b (logic/normalize-box anchor current w h)]
              (if (logic/valid-box? b)
                [[(nth hl-bufs color-idx) (+ x (:x b)) (+ y (:y b)) (:w b) (:h b)]]
                []))

            :blur
            (let [b (logic/normalize-box anchor current w h)]
              (if (logic/valid-box? b)
                [[blur-buf (+ x (:x b)) (+ y (:y b)) (:w b) (:h b)]]
                []))

            :rect
            (let [b (logic/normalize-box anchor current w h)
                  buf (nth color-bufs color-idx) bw 2]
              (if (logic/valid-box? b)
                (let [rx (+ x (:x b)) ry (+ y (:y b)) rw (:w b) rh (:h b)]
                  [[buf rx ry rw bw]
                   [buf rx (- (+ ry rh) bw) rw bw]
                   [buf rx ry bw rh]
                   [buf (- (+ rx rw) bw) ry bw rh]])
                []))

            [])
          [])]
    (ensure-drag-layers! c (count drag-rects))
    (let [layers (:drag-layers @c)]
      (when base-dirty?
        (send! c vp 2 [cw ch])
        (send! c surface 1 [dim-buf 0 0])
        (send! c surface 2 [0 0 cw ch])
        (place-rect! c (nth frame-layers 0) frame-buf (- x 1) (- y 1) (+ w 2) 1)
        (place-rect! c (nth frame-layers 1) frame-buf (- x 1) (+ y h) (+ w 2) 1)
        (place-rect! c (nth frame-layers 2) frame-buf (- x 1) y 1 h)
        (place-rect! c (nth frame-layers 3) frame-buf (+ x w) y 1 h)
        (place-rect! c img-layer img-buf x y w h))
      ;; Active drag overlay
      (doseq [i (range (count layers))]
        (if (< i (count drag-rects))
          (let [[buf rx ry rw rh] (nth drag-rects i)]
            (place-rect! c (nth layers i) buf rx ry rw rh))
          (place-rect! c (nth layers i) 0 0 0 0 0)))
      (when toolbar-dirty? (render-toolbar! c))
      (send! c surface 6 [])
      (swap! c assoc :dirty false :base-dirty? false :last-draw (ec.core.time/monotonic)))))

(defn annotate!
  "Display captured BGRA image in a fullscreen Wayland overlay with live annotation.
   Returns {:action :copy|:save :annotations [...]} or nil if cancelled."
  [{:keys [raw width height stride format] :as capture}]
  (let [c (connect-wl!)
        cap-path (str (or (ec.sys/env "XDG_RUNTIME_DIR") "/tmp")
                      "/cloncher-cap-" (ec.core.time/monotonic-time :nanosecond) ".bgra")]
    (try
      (ec.io.files/write cap-path raw)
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
                        :src-cap {:path cap-path :w width :h height}
                        :tool :arrow :color-idx 0 :items [] :drag-layers []
                        :text-edit nil :text-dirty? false
                        :ctrl? false :shift? false
                        :needs-bake? false :base-dirty? true :toolbar-dirty? true})
        (send! c compositor 0 [surface])
        (send! c shell 0 (into [layer surface 0 3] (ec.wl/pack-str "cloncher-annotate")))
        (send! c layer 1 [15])
        (send! c layer 0 [0 0])
        (send! c layer 2 [-1])
        (send! c layer 4 [1])
        (send! c vp 1 [viewport surface])
        (when-let [fmgr (bind! c "wp_fractional_scale_manager_v1" 1)]
          (let [fid (allocate! c)]
            (send! c fmgr 1 [fid surface])
            (swap! c assoc :fraction fid)))
        (let [bg-hex (get scene/colors "terminal_background" "#0a1512")
              outline-hex (get scene/colors "outline_variant" "#344c42")
              dim-buf (opaque-1x1-buffer! c (read-string (str "0xff" (subs bg-hex 1 7))))
              frame-buf (opaque-1x1-buffer! c (read-string (str "0xff" (subs outline-hex 1 7))))
              blur-buf (raw-1x1-buffer! c "\u0018\u0020\u0018\u0068")
              color-bufs (mapv #(opaque-1x1-buffer! c (:argb %)) logic/palette)
              hl-bufs (mapv #(raw-1x1-buffer! c (:hl %)) logic/palette)
              img-buf (upload-raw-buffer! c raw width height stride format)
              frame-layers (vec (repeatedly 4 #(make-rect-layer! c surface)))
              img-layer (make-rect-layer! c surface)
              ann-layer (make-rect-layer! c surface)
              text-layer (make-rect-layer! c surface)
              toolbar-layer (make-rect-layer! c surface)]
          (swap! c merge {:dim-buf dim-buf :frame-buf frame-buf :blur-buf blur-buf
                          :color-bufs color-bufs :hl-bufs hl-bufs
                          :img-buf img-buf :frame-layers frame-layers
                          :img-layer img-layer :ann-layer ann-layer
                          :text-layer text-layer :toolbar-layer toolbar-layer}))
        (send! c surface 6 [])
        (let [commit-text! (fn []
                             (swap! c (fn [s]
                                        (if-let [te (:text-edit s)]
                                          (if (seq (s/trim (:text te)))
                                            (assoc s :text-edit nil :text-dirty? true
                                                     :items (conj (:items s)
                                                                  {:tool :text :x (:x te) :y (:y te)
                                                                   :text (:text te) :color-idx (:color-idx te)})
                                                     :needs-bake? true :toolbar-dirty? true :dirty true)
                                            (assoc s :text-edit nil :text-dirty? true :dirty true))
                                          s))))
              finish! (fn [action]
                        (commit-text!)
                        (let [st @c
                              {:keys [w h]} (:img-rect st)
                              mapped (mapv #(logic/map-item-to-image % w h width height) (:items st))]
                          (swap! c assoc :done true :result {:action action :annotations mapped})))
              undo! (fn []
                      (swap! c (fn [s]
                                 (cond
                                   (:text-edit s)
                                   (assoc s :text-edit nil :text-dirty? true :dirty true)

                                   (seq (:items s))
                                   (assoc s :items (pop (:items s)) :anchor nil
                                            :needs-bake? true :toolbar-dirty? true :dirty true)

                                   :else
                                   (assoc s :anchor nil :dirty true)))))]
          (loop []
            (let [st @c]
              (cond
                (:done st) (:result st)
                (:closed? st) nil
                :else
                (do
                  (when (and (:canvas st) (:dirty st)
                             (>= (- (ec.core.time/monotonic) (:last-draw st)) 8))
                    (draw-annotate! c))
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
                              (swap! c assoc :canvas [w h] :img-rect rect
                                       :base-dirty? true :toolbar-dirty? true
                                       :needs-bake? (boolean (seq (:items st)))
                                       :text-dirty? (boolean (:text-edit st))
                                       :dirty true)))

                          (= obj (:fraction st))
                          (swap! c assoc :scale (/ (double (first words)) 120.0)
                                   :toolbar-dirty? true
                                   :needs-bake? (boolean (seq (:items st)))
                                   :text-dirty? (boolean (:text-edit st))
                                   :dirty true)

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

                          (and (= obj (:keyboard st)) (= op 4))
                          (let [mods (bit-or (nth words 1) (nth words 2))]
                            (swap! c assoc
                                     :shift? (pos? (bit-and mods 1))
                                     :ctrl? (pos? (bit-and mods 4))))

                          (and (= obj (:keyboard st)) (= op 3))
                          (let [code (nth words 2) down (nth words 3)
                                ctrl? (:ctrl? st) shift? (:shift? st)]
                            (when (= 1 down)
                              (if (:text-edit st)
                                (cond
                                  (= code 1) (swap! c assoc :text-edit nil :text-dirty? true :dirty true) ;; Esc cancels edit
                                  (and ctrl? (= code 46)) (finish! :copy)                                 ;; Ctrl+C
                                  (and ctrl? (= code 31)) (finish! :save)                                 ;; Ctrl+S
                                  (and (= code 28) shift?)
                                  (swap! c (fn [s]
                                             (assoc (update-in s [:text-edit :text] str "\n")
                                                    :text-dirty? true :dirty true)))
                                  (= code 28) (commit-text!)                                              ;; Enter commits
                                  (= code 14)                                                             ;; Backspace
                                  (swap! c (fn [s]
                                             (let [t (get-in s [:text-edit :text] "")]
                                               (if (pos? (count t))
                                                 (assoc (assoc-in s [:text-edit :text] (subs t 0 (dec (count t))))
                                                        :text-dirty? true :dirty true)
                                                 s))))
                                  (not ctrl?)
                                  (when-let [ch (logic/evdev->char code shift?)]
                                    (swap! c (fn [s]
                                               (assoc (update-in s [:text-edit :text] str ch)
                                                      :text-dirty? true :dirty true))))
                                  :else nil)
                                (cond
                                  (= code 1)  (swap! c assoc :done true :result nil)               ;; Escape
                                  (= code 28) (finish! :save)                                      ;; Enter
                                  (and ctrl? (= code 46)) (finish! :copy)                          ;; Ctrl+C
                                  (and ctrl? (= code 31)) (finish! :save)                          ;; Ctrl+S
                                  (or (and ctrl? (= code 44)) (= code 22)) (undo!)                 ;; Ctrl+Z / U
                                  (= code 30) (swap! c assoc :tool :arrow :toolbar-dirty? true :dirty true)     ;; A
                                  (= code 19) (swap! c assoc :tool :rect :toolbar-dirty? true :dirty true)      ;; R
                                  (= code 49) (swap! c assoc :tool :stamp :toolbar-dirty? true :dirty true)     ;; N
                                  (= code 35) (swap! c assoc :tool :highlight :toolbar-dirty? true :dirty true) ;; H
                                  (= code 48) (swap! c assoc :tool :blur :toolbar-dirty? true :dirty true)      ;; B
                                  (= code 20) (swap! c assoc :tool :text :toolbar-dirty? true :dirty true)      ;; T
                                  (= code 2)  (swap! c assoc :color-idx 0 :toolbar-dirty? true :dirty true)     ;; 1 Red
                                  (= code 3)  (swap! c assoc :color-idx 1 :toolbar-dirty? true :dirty true)     ;; 2 Green
                                  (= code 4)  (swap! c assoc :color-idx 2 :toolbar-dirty? true :dirty true)     ;; 3 Yellow
                                  (= code 5)  (swap! c assoc :color-idx 3 :toolbar-dirty? true :dirty true)     ;; 4 Blue
                                  :else nil))))

                          (= obj (:pointer st))
                          (let [{:keys [x y w h]} (or (:img-rect st) {:x 0 :y 0 :w 1 :h 1})
                                [cw ch] (or (:canvas st) [1 1])]
                            (case op
                              0 (let [serial (first words)
                                      px (quot (signed (nth words 2)) 256)
                                      py (quot (signed (nth words 3)) 256)]
                                  (when-let [cd (:cursor-dev st)]
                                    (send! c cd 1 [serial 1])) ;; 1 = default arrow pointer
                                  (swap! c assoc :raw-ptr [px py] :current [(- px x) (- py y)]))
                              2 (let [px (quot (signed (nth words 1)) 256)
                                      py (quot (signed (nth words 2)) 256)]
                                  (swap! c assoc :raw-ptr [px py] :current [(- px x) (- py y)]
                                         :dirty (boolean (:anchor st))))
                              3 (let [btn (nth words 2) down (nth words 3)
                                      [px py] (or (:raw-ptr st) [0 0])
                                      [rx ry] (or (:current st) [0 0])]
                                  (cond
                                    (and (= btn 273) (= down 1)) (undo!)

                                    (and (= btn 272) (= down 1))
                                    (if-let [hit (logic/toolbar-hit px py cw ch)]
                                      (case (:kind hit)
                                        :tool   (do (commit-text!)
                                                    (swap! c assoc :tool (:tool hit) :toolbar-dirty? true :dirty true))
                                        :color  (swap! c (fn [s]
                                                           (let [s2 (assoc s :color-idx (:idx hit) :toolbar-dirty? true :dirty true)]
                                                             (if (:text-edit s2)
                                                               (assoc (assoc-in s2 [:text-edit :color-idx] (:idx hit))
                                                                      :text-dirty? true)
                                                               s2))))
                                        :action (case (:action hit)
                                                  :undo   (undo!)
                                                  :copy   (finish! :copy)
                                                  :save   (finish! :save)
                                                  :cancel (swap! c assoc :done true :result nil)
                                                  nil)
                                        nil)
                                      (do
                                        (when (:text-edit st) (commit-text!))
                                        (case (:tool st)
                                          :stamp
                                          (when (and (>= rx 0) (<= rx w) (>= ry 0) (<= ry h))
                                            (swap! c (fn [s]
                                                       (let [n (logic/next-stamp-number (:items s))]
                                                         (assoc s :items (conj (:items s)
                                                                               {:tool :stamp :x rx :y ry
                                                                                :n n :color-idx (:color-idx s)})
                                                                  :needs-bake? true :toolbar-dirty? true :dirty true)))))

                                          :text
                                          (when (and (>= rx 0) (<= rx w) (>= ry 0) (<= ry h))
                                            (swap! c (fn [s]
                                                       (assoc s :text-edit {:x rx :y ry :text "" :color-idx (:color-idx s)}
                                                                :text-dirty? true :dirty true))))

                                          (swap! c assoc :anchor [rx ry] :dirty true))))

                                    (and (= btn 272) (zero? down) (:anchor st))
                                    (let [a (:anchor st) cur [rx ry]]
                                      (if (= :arrow (:tool st))
                                        (swap! c (fn [s]
                                                   (if (logic/valid-arrow? a cur)
                                                     (assoc s :anchor nil
                                                              :items (conj (:items s)
                                                                           {:tool :arrow :from a :to cur
                                                                            :color-idx (:color-idx s)})
                                                              :needs-bake? true :toolbar-dirty? true :dirty true)
                                                     (assoc s :anchor nil :dirty true))))
                                        (let [box (logic/normalize-box a cur w h)]
                                          (swap! c (fn [s]
                                                     (if (logic/valid-box? box)
                                                       (assoc s :anchor nil
                                                                :items (conj (:items s)
                                                                             (assoc box :tool (:tool s)
                                                                                        :color-idx (:color-idx s)))
                                                                :needs-bake? true :toolbar-dirty? true :dirty true)
                                                       (assoc s :anchor nil :dirty true)))))))))
                              nil))

                          :else nil))))
                  (recur)))))))
      (finally
        (ec.sys/cmd "rm" ["-f" cap-path])
        (ec.wl/close-client (:fd @c))))))

;; ---- Window capture & post-capture delivery ----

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
  (let [[out rc] (ec.sys/cmd "date" ["+%Y-%m-%d_%H-%M-%S"])]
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

(defn- deliver! [capture {:keys [output dir copy? notify? annotate?]}]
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
          (let [save-dir (or dir (ec.sys/env "CLONCHER_SCREENSHOTS_DIR"))
                path (or output (logic/default-output-path (ec.sys/env "HOME") save-dir (timestamp)))]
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

        (do (println "Usage: screenshot [region|screen|window|select] [--output PATH] [--dir DIR] [--no-annotate] [--no-copy] [--no-notify] [--delay MS]")
            2)))
    (catch e
      (println (str "screenshot: " e))
      1)))
