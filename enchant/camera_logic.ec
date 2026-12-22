(ns camera-logic (:require [ec.str :as s]))

;; Pure logic for native Enchant Talking Head circular webcam overlay.

(def size-presets
  {"s" 180 "small" 180
   "m" 240 "medium" 240
   "l" 320 "large" 320})

(def default-size 240)
(def min-size 120)
(def max-size 480)

(defn normalize-size [v]
  (let [n (cond (integer? v) v
                (string? v) (or (get size-presets (s/lower-case (s/trim v)))
                                (try (parse-long (s/trim v)) (catch _ nil)))
                :else nil)]
    (if (integer? n)
      (max min-size (min max-size n))
      default-size)))

(defn clamp-pos [x y size max-w max-h]
  (let [hi-x (max 0 (- max-w size))
        hi-y (max 0 (- max-h size))]
    [(max 0 (min hi-x x))
     (max 0 (min hi-y y))]))

(defn default-pos [size out-w out-h]
  (clamp-pos (- out-w size 36) (- out-h size 48) size out-w out-h))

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

(defn parse-args [args]
  (let [xs (vec args)
        cmd (or (first xs) "toggle")
        more (if (seq xs) (subvec xs 1) [])]
    (loop [rs more
           opts {:cmd cmd :device nil :size nil :edn? false :test? false :arg nil}]
      (if (empty? rs)
        opts
        (let [a (first rs) tail (subvec rs 1)]
          (cond
            (= a "--edn") (recur tail (assoc opts :edn? true))
            (= a "--test") (recur tail (assoc opts :test? true))
            (or (= a "--device") (= a "-d"))
            (recur (if (seq tail) (subvec tail 1) []) (assoc opts :device (first tail)))
            (or (= a "--size") (= a "-s"))
            (recur (if (seq tail) (subvec tail 1) []) (assoc opts :size (normalize-size (first tail))))
            :else
            (recur tail (if (nil? (:arg opts)) (assoc opts :arg a) opts))))))))
