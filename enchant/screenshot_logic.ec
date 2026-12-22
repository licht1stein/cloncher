(ns screenshot-logic (:require [ec.str :as s]))

;; Pure geometry, SHM format mapping, and CLI parsing for native Enchant screenshots.

(def shm-formats
  {0 "bgra"           ;; WL_SHM_FORMAT_ARGB8888
   1 "bgr0"           ;; WL_SHM_FORMAT_XRGB8888
   875708993 "rgba"   ;; WL_SHM_FORMAT_ABGR8888 ('AB24')
   875709016 "rgb0"}) ;; WL_SHM_FORMAT_XBGR8888 ('XB24')

(defn pix-fmt [wl-format]
  (get shm-formats wl-format))

(defn pick-buffer [buffers]
  ;; Prefer opaque XRGB/XBGR or ARGB/ABGR formats supported by ffmpeg.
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

(defn select-output [outputs preferred-name]
  (or (when (seq preferred-name)
        (first (filter #(= preferred-name (:name %)) outputs)))
      (first outputs)))

(defn default-output-path [home stamp]
  (str home "/Pictures/Screenshots/screenshot-" stamp ".png"))

(defn parse-args [args]
  (loop [xs (vec args)
         opts {:mode "region" :output nil :copy? true :notify? true :delay-ms 0}]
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

          (= arg "--delay")
          (recur (if (seq more) (subvec more 1) [])
                 (assoc opts :delay-ms (or (try (parse-long (first more)) (catch _ 0)) 0)))

          :else
          (recur more opts))))))
