(ns screenshot-logic (:require [ec.str :as s]))

;; Pure geometry, SHM format mapping, annotation filter generation,
;; and CLI parsing for native Enchant screenshots.

(def shm-formats
  {0 "bgra"           ;; WL_SHM_FORMAT_ARGB8888
   1 "bgr0"           ;; WL_SHM_FORMAT_XRGB8888
   875708993 "rgba"   ;; WL_SHM_FORMAT_ABGR8888 ('AB24')
   875709016 "rgb0"}) ;; WL_SHM_FORMAT_XBGR8888 ('XB24')

(def palette
  [{:key :red    :name "Red"    :hex "#ff5555" :argb 0xffff5555 :hl "\u0022\u0022\u0066\u0066"}
   {:key :green  :name "Green"  :hex "#b9d65b" :argb 0xffb9d65b :hl "\u0024\u0055\u004a\u0066"}
   {:key :yellow :name "Yellow" :hex "#f1fa8c" :argb 0xfff1fa8c :hl "\u0038\u0064\u0060\u0066"}
   {:key :blue   :name "Blue"   :hex "#8be9fd" :argb 0xff8be9fd :hl "\u0065\u005d\u0037\u0066"}])

(defn pix-fmt [wl-format]
  (get shm-formats wl-format))

(defn pick-buffer [buffers]
  (or (first (filter #(contains? shm-formats (:format %)) buffers))
      nil))

(defn normalize-box [[x1 y1] [x2 y2] max-w max-h]
  (let [clamp (fn [v hi] (max 0 (min hi v)))
        ax (clamp x1 max-w) ay (clamp y1 max-h)
        bx (clamp x2 max-w) by (clamp y2 max-h)
        x (min ax bx) y (min ay by)
        w (- (max ax bx) x) h (- (max ay by) y)]
    {:x x :y y :w w :h h}))

(defn valid-box? [{:keys [w h]}]
  (and (integer? w) (integer? h) (>= w 4) (>= h 4)))

(defn format-slurp [{:keys [x y w h]}]
  (str x "," y " " w "x" h))

(defn- safe-ratio [num den]
  (let [d (double den)]
    (if (not= d 0) (/ (double num) d) 1.0)))

(defn fit-image
  "Compute centered display rectangle {:x :y :w :h} for an image of size
   (img-w, img-h) inside a logical canvas (cw, ch) with margin and bottom toolbar."
  [img-w img-h cw ch]
  (let [pad 24
        bar 56
        avail-w (max 64 (- cw (* 2 pad)))
        avail-h (max 64 (- ch pad bar))
        ;; Never upscale small captures more than 2x so they stay crisp.
        scale (min 2.0 (safe-ratio avail-w img-w) (safe-ratio avail-h img-h))
        dw (max 1 (int (+ 0.5 (* img-w scale))))
        dh (max 1 (int (+ 0.5 (* img-h scale))))
        dx (quot (- cw dw) 2)
        dy (+ pad (quot (- avail-h dh) 2))]
    {:x dx :y dy :w dw :h dh}))

(defn display->image-box
  "Map a logical box relative to the displayed image rect back to image pixels."
  [{:keys [x y w h]} disp-w disp-h img-w img-h]
  (let [sx (safe-ratio img-w disp-w)
        sy (safe-ratio img-h disp-h)
        ix (max 0 (min img-w (int (+ 0.5 (* x sx)))))
        iy (max 0 (min img-h (int (+ 0.5 (* y sy)))))
        iw (max 1 (min (- img-w ix) (int (+ 0.5 (* w sx)))))
        ih (max 1 (min (- img-h iy) (int (+ 0.5 (* h sy)))))]
    {:x ix :y iy :w iw :h ih}))

(defn annotation-filters
  "Build ffmpeg drawbox filter strings for a list of annotations in image pixels."
  [annotations img-w img-h]
  (let [thick (max 2 (quot (max img-w img-h) 380))]
    (mapv (fn [{:keys [tool color x y w h]}]
            (case tool
              :highlight (str "drawbox=x=" x ":y=" y ":w=" w ":h=" h ":color=" color "@0.38:t=fill")
              :redact    (str "drawbox=x=" x ":y=" y ":w=" w ":h=" h ":color=#0a1512:t=fill")
              (str "drawbox=x=" x ":y=" y ":w=" w ":h=" h ":color=" color ":t=" thick)))
          annotations)))

(defn select-output [outputs preferred-name]
  (or (when (seq preferred-name)
        (first (filter #(= preferred-name (:name %)) outputs)))
      (first outputs)))

(defn default-output-path [home stamp]
  (str home "/Pictures/Screenshots/screenshot-" stamp ".png"))

(defn parse-args [args]
  (loop [xs (vec args)
         opts {:mode "region" :output nil :copy? true :notify? true
               :annotate? true :delay-ms 0}]
    (if (empty? xs)
      opts
      (let [arg (first xs) more (subvec xs 1)]
        (cond
          (contains? #{"region" "screen" "window" "select"} arg)
          (recur more (assoc opts :mode arg))

          (or (= arg "--output") (= arg "-o"))
          (recur (if (seq more) (subvec more 1) [])
                 (assoc opts :output (first more)))

          (= arg "--no-copy")
          (recur more (assoc opts :copy? false))

          (= arg "--no-notify")
          (recur more (assoc opts :notify? false))

          (= arg "--no-annotate")
          (recur more (assoc opts :annotate? false))

          (= arg "--delay")
          (recur (if (seq more) (subvec more 1) [])
                 (assoc opts :delay-ms (or (try (parse-long (first more)) (catch _ 0)) 0)))

          :else
          (recur more opts))))))
