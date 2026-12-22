(ns camera-test (:require [camera-logic :as logic] [ec.str :as s]))

;; Size presets & clamping
(assert (= 180 (logic/normalize-size "s")))
(assert (= 240 (logic/normalize-size "Medium")))
(assert (= 320 (logic/normalize-size "L")))
(assert (= 120 (logic/normalize-size 40)))
(assert (= 480 (logic/normalize-size 900)))
(assert (= 240 (logic/normalize-size nil)))

;; Position clamping & drag math
(assert (= [1644 792] (logic/default-pos 240 1920 1080)))
(assert (= [150 220] (logic/drag-pos [100 200] [20 20] [70 40] 240 1920 1080)))
(assert (= [0 0] (logic/drag-pos [10 10] [50 50] [0 0] 240 1920 1080)))

;; Camera filtering (skip metadata index != 0)
(let [cams (logic/filter-cameras [{:device "/dev/video2" :index "0" :name "MX Brio"}
                                  {:device "/dev/video3" :index "1" :name "MX Brio"}
                                  {:device "/dev/video0" :index "0" :name "Laptop"}
                                  {:device "/dev/video1" :index "1" :name "Laptop"}])]
  (assert (= ["/dev/video0" "/dev/video2"] (mapv :device cams)))
  (assert (= "/dev/video2" (logic/pick-camera cams "/dev/video2")))
  (assert (= "/dev/video0" (logic/pick-camera cams "/dev/video9"))))

;; Filtergraph & ImageMagick args
(let [ff (s/join " " (logic/ffmpeg-stream-args {:device "/dev/video0" :d 360 :fps 24
                                                :mask-path "/tmp/m.png" :ring-path "/tmp/r.png"
                                                :frame-path "/tmp/f.bgra" :test? false}))]
  (assert (s/includes? ff "-f v4l2"))
  (assert (s/includes? ff "hflip,crop="))
  (assert (s/includes? ff "alphamerge"))
  (assert (s/includes? ff "premultiply=inplace=1"))
  (assert (s/includes? ff "-atomic_writing 1")))

(let [m (s/join " " (logic/mask-magick-args 240 "/tmp/m.png"))
      r (s/join " " (logic/ring-magick-args 240 "#b9d65b" "/tmp/r.png"))]
  (assert (s/includes? m "circle 120,120 120,2"))
  (assert (s/includes? r "#b9d65b")))

;; CLI parsing
(assert (= {:cmd "start" :device "/dev/video2" :size 320 :edn? false :test? true :arg nil}
           (logic/parse-args ["start" "-d" "/dev/video2" "--size" "L" "--test"])))
(assert (= {:cmd "resize" :device nil :size nil :edn? false :test? false :arg "L"}
           (logic/parse-args ["resize" "L"])))

(println "camera tests passed")
