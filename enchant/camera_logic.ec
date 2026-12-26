(ns camera-logic (:require [clojure.string :as s]))

;; Pure logic for native Enchant Talking Head circular webcam overlay:
;; free placement, corner snapping (screen or recorded window/region bounds),
;; right-click menu options, camera discovery, and ffmpeg circular stream args.

(def size-presets
  {"s" 140 "small" 140
   "l" 280 "large" 280})

(def default-size 140)
(def min-size 96)
(def max-size 480)

(def corners
  {"bottom-right" :bottom-right
   "bottom-left"  :bottom-left
   "top-right"    :top-right
   "top-left"     :top-left})

(defn normalize-size [v]
  (let [n (cond (integer? v) v
                (string? v) (or (get size-presets (s/lower-case (s/trim v)))
                                (try (parse-long (s/trim v)) (catch _ nil)))
                :else nil)]
    (if (integer? n)
      (max min-size (min max-size n))
      default-size)))

(defn normalize-corner [v]
  (cond (contains? #{:bottom-right :bottom-left :top-right :top-left} v) v
        (string? v) (get corners (s/lower-case (s/trim v)) :bottom-right)
        :else :bottom-right))

(defn clamp-pos [x y size max-w max-h]
  (let [hi-x (max 0 (- max-w size))
        hi-y (max 0 (- max-h size))]
    [(max 0 (min hi-x x))
     (max 0 (min hi-y y))]))

(defn corner-pos
  "Place a bubble of `size` inside a bounding rect {:x :y :w :h} at `corner`
   with `inset` padding, clamped to screen bounds [out-w out-h]."
  [{:keys [x y w h]} size corner inset out-w out-h]
  (let [pad (max 0 (min inset (quot (max 0 (- w size)) 2) (quot (max 0 (- h size)) 2)))
        cx (case (normalize-corner corner)
             (:top-left :bottom-left) (+ x pad)
             (+ x (- w size pad)))
        cy (case (normalize-corner corner)
             (:top-left :top-right) (+ y pad)
             (+ y (- h size pad)))]
    (clamp-pos cx cy size out-w out-h)))

(defn default-pos [size out-w out-h]
  (corner-pos {:x 0 :y 0 :w out-w :h out-h} size :bottom-right 36 out-w out-h))

(defn parse-bounds
  "Parse \"x,y WxH\" or \"x,y,w,h\" into {:x :y :w :h}, or nil."
  [text]
  (when (and (string? text) (not (s/blank? text)))
    (if-let [m (re-matches #"\s*(-?\d+)\s*,\s*(-?\d+)\s+(\d+)x(\d+)\s*" text)]
      {:x (parse-long (nth m 1)) :y (parse-long (nth m 2))
       :w (parse-long (nth m 3)) :h (parse-long (nth m 4))}
      (when-let [m2 (re-matches #"\s*(-?\d+)\s*,\s*(-?\d+)\s*,\s*(\d+)\s*,\s*(\d+)\s*" text)]
        {:x (parse-long (nth m2 1)) :y (parse-long (nth m2 2))
         :w (parse-long (nth m2 3)) :h (parse-long (nth m2 4))}))))

(defn fit-size-to-bounds
  "Ensure bubble diameter fits comfortably inside a window/region recording."
  [size bounds]
  (if bounds
    (let [cap (max min-size (quot (min (:w bounds) (:h bounds)) 3))]
      (min size cap))
    size))

(defn drag-pos
  "Given current surface margin [mx my], pointer grab offset [gx gy], and
   pointer surface-local coords [px py], compute the new clamped margin."
  [[mx my] [gx gy] [px py] size max-w max-h]
  (clamp-pos (+ mx (- px gx)) (+ my (- py gy)) size max-w max-h))

(defn filter-cameras
  "Keep only primary capture nodes (index == 0) sorted by device path."
  [entries]
  (vec (sort-by :device
                (filter #(= "0" (s/trim (str (or (:index %) "")))) entries))))

(defn pick-camera [cameras preferred]
  (or (when (seq preferred)
        (some #(when (= (:device %) preferred) (:device %)) cameras))
      (:device (first cameras))))

(defn context-menu-items
  "Build right-click picker entries [{:label :action :value}] for Talking Head."
  [cameras active-device active-size]
  (let [cam-items (mapv (fn [{:keys [device name]}]
                          (let [mark (if (= device active-device) " ✓" "")]
                            {:label (str "Camera: " (if (seq name) name device) mark)
                             :action :camera :value device}))
                        cameras)
        size-items (mapv (fn [[lbl px]]
                           (let [mark (if (= px active-size) " ✓" "")]
                             {:label (str "Size: " lbl " (" px "px)" mark)
                              :action :size :value px}))
                         [["Small" 140] ["Large" 280]])
        corner-items [{:label "Move: Bottom-Right" :action :corner :value :bottom-right}
                      {:label "Move: Bottom-Left"  :action :corner :value :bottom-left}
                      {:label "Move: Top-Right"    :action :corner :value :top-right}
                      {:label "Move: Top-Left"     :action :corner :value :top-left}]
        hide-item [{:label "Hide talking head" :action :hide :value nil}]]
    (vec (concat cam-items size-items corner-items hide-item))))

(defn mask-magick-args
  "Build ImageMagick args to render a D×D white-on-black circular alpha mask PNG."
  [d out-path]
  (let [c (quot d 2)
        r (max 2 (- c 2))]
    ["-size" (str d "x" d) "xc:black"
     "-fill" "white" "-stroke" "none"
     "-draw" (str "circle " c "," c " " c "," (- c r))
     out-path]))

(defn ring-magick-args
  "Build ImageMagick args to render a D×D transparent circular ring border PNG."
  [d color-hex out-path]
  (let [c (quot d 2)
        stroke (max 2 (quot d 72))
        r (max 2 (- c (+ 2 (quot stroke 2))))]
    ["-size" (str d "x" d) "xc:none"
     "-fill" "none" "-stroke" color-hex "-strokewidth" (str stroke)
     "-draw" (str "circle " c "," c " " c "," (- c r))
     out-path]))

(defn ffmpeg-stream-args
  "Build ffmpeg CLI args that stream mirrored, circular, ring-bordered,
   premultiplied BGRA frames atomically to frame-path."
  [{:keys [device d fps mask-path ring-path frame-path test?]}]
  (let [rate (str (or fps 24))
        input (if test?
                ["-f" "lavfi" "-i" (str "testsrc2=size=320x240:rate=" rate)]
                ["-f" "v4l2" "-framerate" rate "-video_size" "640x480" "-i" device])
        fg (str "[0:v]hflip,crop=min(iw\\,ih):min(iw\\,ih),scale=" d ":" d ",format=bgra[v];"
                "[1:v]format=gray[m];"
                "[v][m]alphamerge[circ];"
                "[circ][2:v]overlay=0:0,premultiply=inplace=1[out]")]
    (vec (concat ["-nostdin" "-v" "error"]
                 input
                 ["-loop" "1" "-i" mask-path
                  "-loop" "1" "-i" ring-path
                  "-filter_complex" fg
                  "-map" "[out]"
                  "-vcodec" "rawvideo" "-pix_fmt" "bgra"
                  "-f" "image2" "-update" "1" "-atomic_writing" "1" "-y"
                  frame-path]))))

(defn stream-diameter
  "Fixed physical capture diameter for the display scale (sized for Large = 280px).
   Independent of Small/Large logical size so resizing uses zero-restart GPU scaling."
  [scale]
  (let [sc (max 1.0 (double (or scale 1.0)))]
    (max 280 (min 560 (int (+ 0.5 (* sc 280.0)))))))

(defn needs-stream-restart?
  "A stream restart is only needed when the camera device or capture diameter changes,
   never when toggling logical Small/Large size."
  [cur-dev cur-d next-dev next-d]
  (or (not= cur-dev next-dev) (not= cur-d next-d)))

(defn gen-paths
  "Unique per-generation paths so a dying ffmpeg can never clobber a newer generation."
  [work gen]
  {:mask  (str work "/mask-" gen ".png")
   :ring  (str work "/ring-" gen ".png")
   :frame (str work "/frame-" gen ".bgra")
   :pid   (str work "/ff-" gen ".pid")
   :err   (str work "/err-" gen ".log")})

(defn diagnose-ffmpeg-error
  "Return a clear human-readable message when ffmpeg fails to open a camera."
  [device err-text]
  (let [low (s/lower-case (or err-text ""))
        first-line (first (filter #(not (s/blank? %)) (s/split-lines (or err-text ""))))]
    (cond
      (s/includes? low "device or resource busy")
      (str "Camera " device " is busy (in use by another app).")

      (s/includes? low "permission denied")
      (str "Permission denied opening camera " device ".")

      (s/includes? low "no such file or directory")
      (str "Camera " device " is not connected.")

      (seq first-line)
      (str "Camera " device " error: " first-line)

      :else
      (str "Could not open camera " device "."))))

(defn parse-args [args]
  (let [xs (vec args)
        cmd (or (first xs) "toggle")
        more (if (seq xs) (subvec xs 1) [])]
    (loop [rs more
           opts {:cmd cmd :device nil :size nil :bounds nil :corner nil
                 :edn? false :test? false :auto? false :arg nil}]
      (if (empty? rs)
        opts
        (let [a (first rs) tail (subvec rs 1)]
          (cond
            (= a "--edn") (recur tail (assoc opts :edn? true))
            (= a "--test") (recur tail (assoc opts :test? true))
            (= a "--auto") (recur tail (assoc opts :auto? true))
            (or (= a "--device") (= a "-d"))
            (recur (if (seq tail) (subvec tail 1) []) (assoc opts :device (first tail)))
            (or (= a "--size") (= a "-s"))
            (recur (if (seq tail) (subvec tail 1) []) (assoc opts :size (normalize-size (first tail))))
            (= a "--bounds")
            (recur (if (seq tail) (subvec tail 1) []) (assoc opts :bounds (parse-bounds (first tail))))
            (= a "--corner")
            (recur (if (seq tail) (subvec tail 1) []) (assoc opts :corner (normalize-corner (first tail))))
            :else
            (recur tail (if (nil? (:arg opts)) (assoc opts :arg a) opts))))))))
