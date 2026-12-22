(ns overlay (:require [surface.gpu.wayland :as wl]))

;; Surface's normal window has an xdg_toplevel role. A launcher needs a
;; layer-shell role instead. Give that role to a transparent input surface;
;; Surface presents the much smaller menu on its synchronized subsurface.
(defn- send! [c obj op words]
  (ec.wl/send (:fd @c) obj op words []))

(defn- allocate! [c]
  (let [id (:next-id @c)] (swap! c update :next-id inc) id))

(defn- bind! [c iface max-version]
  (let [[name version] (get-in @c [:globals iface])]
    (when-not name (throw (str "Compositor does not advertise " iface)))
    (let [id (allocate! c)]
      (send! c 2 0 (vec (concat [name] (ec.wl/pack-str iface) [(min version max-version) id])))
      id)))

(defn- setup! [c]
  (let [ver (min 6 (get-in @c [:globals "wl_compositor" 1]))
        compositor (bind! c "wl_compositor" ver)
        shm (bind! c "wl_shm" 1)
        sub (bind! c "wl_subcompositor" 1)
        shell (bind! c "zwlr_layer_shell_v1" 1)
        seat (bind! c "wl_seat" 4)
        vp (bind! c "wp_viewporter" 1)
        parent (allocate! c) layer (allocate! c) parent-vp (allocate! c)
        panel (allocate! c) child (allocate! c) panel-vp (allocate! c)]
    (swap! c merge {:parent parent :layer layer :seat seat :child child
                    :parent-vp parent-vp :wp-viewport panel-vp :wl-shm shm
                    :wl-surface panel :compositor-ver ver :compositor compositor :sub sub
                    :sprites [] :textures {}})
    (send! c compositor 0 [parent])
    (send! c shell 0 (into [layer parent 0 3] (ec.wl/pack-str "cloncher-surface")))
    (send! c layer 1 [15]) ;; all four edges
    (send! c layer 0 [0 0])
    (send! c layer 2 [-1])
    (send! c layer 4 [1]) ;; exclusive keyboard
    (send! c vp 1 [parent-vp parent])
    (send! c compositor 0 [panel])
    (send! c sub 1 [child panel parent])
    (send! c vp 1 [panel-vp panel])
    (when (get-in @c [:globals "wp_fractional_scale_manager_v1"])
      (let [mgr (bind! c "wp_fractional_scale_manager_v1" 1) id (allocate! c)]
        (send! c mgr 1 [id parent])
        (swap! c assoc :fraction id)))
    ;; An empty input region routes every click to the parent in logical coordinates.
    (let [region (allocate! c)]
      (send! c compositor 1 [region])
      (send! c panel 5 [region])
      (send! c region 0 []))
    (send! c parent 6 [])))

(defn- attach-parent! [c]
  ;; Newly allocated SHM is zeroed, i.e. transparent in ARGB8888.
  (let [mem (ec.wl/create-shm 4) pool (allocate! c) buffer (allocate! c)
        {:keys [fd wl-shm parent]} @c]
    (ec.wl/send fd wl-shm 0 [pool 4] [(:fd mem)])
    (send! c pool 0 [buffer 0 1 1 4 0])
    (send! c pool 1 [])
    (send! c parent 1 [buffer 0 0])
    (send! c parent 2 [0 0 1 1])
    (swap! c assoc :parent-pool (:pool-id mem))))

(def key-names
  {:esc "Escape" :enter "Return" :tab "Tab" :shift-tab "ISO_Left_Tab"
   :backspace "BackSpace" :delete "Delete" :up "Up" :down "Down" :left "Left"
   :right "Right" :pgup "Page_Up" :pgdn "Page_Down" :home "Home" :end "End"})

(defn key-event [{:keys [key ch ctrl? alt? shift? repeat?]}]
  [(if (= key :char) (if (= ch ";") "semicolon" ch) (get key-names key ""))
   (or ch "") (boolean ctrl?) (boolean alt?) (boolean shift?) (boolean repeat?)])

(defn- push! [c event]
  (swap! c update :events conj event))

(defn- translate [st code]
  (wl/evdev->key-event code (:shift? st) (:ctrl? st) (:alt? st)))

(defn- keyboard! [c op words]
  (case op
    2 (swap! c assoc :closed? true :held-key nil)
    3 (let [code (nth words 2) down (nth words 3) st @c]
        (if (zero? down)
          (when (= code (get-in st [:held-key :code])) (swap! c assoc :held-key nil))
          (when-let [event (translate st code)]
            (push! c (key-event event))
            (swap! c assoc :held-key
                   (when (and (pos? (:repeat-rate st)) (not (contains? #{:esc :enter} (:key event))))
                     {:code code :ev event :next-at (+ (ec.core.time/monotonic) (:repeat-delay st))})))))
    4 (let [mods (bit-or (nth words 1) (nth words 2))]
        (swap! c assoc :shift? (pos? (bit-and mods 1)) :ctrl? (pos? (bit-and mods 4)) :alt? (pos? (bit-and mods 8)))
        (when-let [code (get-in @c [:held-key :code])]
          (swap! c assoc-in [:held-key :ev] (translate @c code))))
    5 (swap! c assoc :repeat-rate (first words) :repeat-delay (second words) :held-key nil)
    nil))

(defn- signed [x] (if (>= x 2147483648) (- x 4294967296) x))

(defn- pointer! [c op words]
  (case op
    0 (swap! c assoc :pointer [(nth words 2) (nth words 3)])
    1 (swap! c dissoc :pointer)
    2 (swap! c assoc :pointer [(nth words 1) (nth words 2)])
    3 (when (and (:pointer @c) (:bounds @c) (= 1 (nth words 3)))
        (let [[left top w h] (:bounds @c) [px py] (:pointer @c)
              x (- (quot (signed px) 256) left) y (- (quot (signed py) 256) top)]
          (if (and (<= 0 x) (< x w) (<= 0 y) (< y h))
            (when (= 272 (nth words 2)) (push! c ["Click" x y]))
            (swap! c assoc :closed? true))))
    4 (when (and (zero? (second words)) (not (zero? (nth words 2))))
        (push! c [(if (pos? (signed (nth words 2))) "Down" "Up") "" false false]))
    nil))

(defn- dispatch! [c {:keys [obj op words]}]
  (let [st @c]
    (cond
      (and (= obj 1) (zero? op)) (throw (str "Wayland: " (:str (ec.wl/unpack-str words 2))))
      (and (= obj 2) (zero? op))
      (let [iface (ec.wl/unpack-str words 1)]
        (swap! c assoc-in [:globals (:str iface)] [(first words) (nth words (:next iface))]))
      (= obj 3) (setup! c)
      (= obj (:layer st))
      (if (= op 1) (swap! c assoc :closed? true)
        (let [[serial w h] words]
          (send! c obj 6 [serial])
          (send! c (:parent-vp st) 2 [w h])
          (when-not (:parent-pool st) (attach-parent! c))
          (swap! c assoc :canvas [w h] :dirty true)))
      (= obj (:fraction st)) (swap! c assoc :scale (/ (double (first words)) 120.0) :dirty true)
      (and (= obj (:parent st)) (= op 2) (not (:fraction st)))
      (swap! c assoc :scale (double (first words)) :dirty true)
      (and (= obj (:seat st)) (zero? op))
      (do (when (and (pos? (bit-and (first words) 2)) (not (:keyboard st)))
            (let [id (allocate! c)] (send! c obj 1 [id]) (swap! c assoc :keyboard id)))
          (when (and (pos? (bit-and (first words) 1)) (not (:mouse st)))
            (let [id (allocate! c)] (send! c obj 0 [id]) (swap! c assoc :mouse id))))
      (= obj (:keyboard st)) (keyboard! c op words)
      (= obj (:mouse st)) (pointer! c op words)
      ;; We own the event loop, so deliver wl_buffer.release to Surface's
      ;; slot tracker before reusing either side of the double buffer.
      (and (zero? op) (contains? (:busy-buffers st) obj))
      (swap! c update :busy-buffers disj obj))))

(defn pump! [c timeout]
  (let [fd (:fd @c)
        wait (min timeout (or (wl/next-repeat-wait-ms c) timeout))]
    (when (seq (:fds (ec.pty/poll [] [fd] wait)))
      (let [res (ec.wl/recv fd)]
        (if (= :eof res) (swap! c assoc :closed? true)
          (do (doseq [f (:fds res)] (ec.unix/close f))
              (doseq [msg (if (map? res) (:msgs res) res)] (dispatch! c msg))))))
    (when-let [event (last (wl/poll-repeat-events! c))]
      (when (empty? (:events @c)) (push! c (key-event event))))
    (when (:closed? @c) (ec.sys/exit 1))))

(defn connect! []
  (let [fd (ec.wl/connect (wl/socket-path))
        c (atom {:fd fd :next-id 4 :events [] :busy-buffers #{} :scale 1.0 :repeat-rate 25 :repeat-delay 400})]
    (when-not (and (integer? fd) (>= fd 0)) (throw (str "Cannot connect to Wayland: " fd)))
    (send! c 1 1 [2])
    (send! c 1 0 [3])
    (loop [until (+ (ec.core.time/monotonic) 3000)]
      (when-not (:canvas @c)
        (when (> (ec.core.time/monotonic) until) (throw "Wayland configure timed out"))
        (pump! c 100)
        (recur until)))
    c))

(defn bounds [[cw ch] w h extra]
  [(quot (- cw w) 2) (max 0 (- (quot (- ch (- h extra)) 2) extra)) w h])

;; Each visible icon has a synchronized child of the menu. Uploaded
;; textures are immutable, so the compositor may reuse them across frames.
(defn- sprite! [c]
  (let [{:keys [compositor sub wl-surface]} @c
        surface (allocate! c) child (allocate! c) region (allocate! c)]
    (send! c compositor 0 [surface])
    (send! c sub 1 [child surface wl-surface])
    (send! c compositor 1 [region])
    (send! c surface 5 [region])
    (send! c region 0 [])
    (swap! c update :sprites conj [surface child])
    [surface child]))

(defn- texture! [c key render]
  (or (get-in @c [:textures key])
      (let [fb (render) mem (ec.wl/create-shm 1600)
            pool (allocate! c) buffer (allocate! c)]
        (ec.wl/copy-fb-to-shm fb (:pool-id mem) 0)
        (ec.wl/send (:fd @c) (:wl-shm @c) 0 [pool 1600] [(:fd mem)])
        (send! c pool 0 [buffer 0 20 20 80 1])
        (send! c pool 1 [])
        (ec.wl/munmap-pool (:pool-id mem))
        (swap! c assoc-in [:textures key] buffer)
        buffer)))

(defn icons! [c icons render]
  (doseq [i (range (max (count icons) (count (:sprites @c))))]
    (let [[surface child] (or (get (:sprites @c) i) (sprite! c))
          [_ x y _ _ bg [name spans]] (get icons i)
          buffer (if name (texture! c [name bg] #(render bg spans)) 0)]
      (when name (send! c child 1 [x y]))
      (send! c surface 1 [buffer 0 0])
      (send! c surface 2 [0 0 20 20])
      (send! c surface 6 []))))

(defn present! [c fb w h pw ph extra]
  (loop []
    (let [st @c slot (if (= 1 (:buf-slot st)) :wl-buffer-1 :wl-buffer-0)]
      (when (contains? (:busy-buffers st) (get st slot)) (pump! c 16) (recur))))
  (let [st @c [x y :as box] (bounds (:canvas st) w h extra)]
    (send! c (:child st) 1 [x y])
    (when-not (wl/present-fb! c fb pw ph w h (:scale st)) (throw "Surface submission failed"))
    (send! c (:parent st) 6 [])
    (swap! c assoc :bounds box :dirty false)))

(defn disconnect! [c]
  (when-let [pool (:parent-pool @c)] (ec.wl/munmap-pool pool))
  (wl/disconnect! c))
