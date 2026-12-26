(ns camera-test (:require [camera-logic :as logic] [clojure.string :as s]))

;; Size presets & clamping
(assert (= 140 (logic/normalize-size "s")))
(assert (= 140 (logic/normalize-size "Small")))
(assert (= 280 (logic/normalize-size "L")))
(assert (= 96 (logic/normalize-size 40)))
(assert (= 480 (logic/normalize-size 900)))
(assert (= 140 (logic/normalize-size nil)))

;; Position clamping, window-corner snapping & drag math
(assert (= [1644 804] (logic/default-pos 240 1920 1080)))
(assert (= {:x 100 :y 50 :w 800 :h 600} (logic/parse-bounds "100,50 800x600")))
(assert (= {:x 10 :y 20 :w 400 :h 300} (logic/parse-bounds "10,20,400,300")))
(assert (= [684 434] (logic/corner-pos {:x 100 :y 50 :w 800 :h 600} 200 :bottom-right 16 1920 1080)))
(assert (= [116 66] (logic/corner-pos {:x 100 :y 50 :w 800 :h 600} 200 :top-left 16 1920 1080)))
(assert (= 160 (logic/fit-size-to-bounds 240 {:x 0 :y 0 :w 480 :h 600})))
(assert (= [150 220] (logic/drag-pos [100 200] [20 20] [70 40] 240 1920 1080)))
(assert (= [0 0] (logic/drag-pos [10 10] [50 50] [0 0] 240 1920 1080)))

;; Right-click context menu items
(let [menu (logic/context-menu-items [{:device "/dev/video0" :name "Laptop"}
                                      {:device "/dev/video2" :name "MX Brio"}]
                                     "/dev/video2" 140)
      labels (mapv :label menu)]
  (assert (some #(= "Camera: MX Brio ✓" %) labels))
  (assert (some #(= "Size: Small (140px) ✓" %) labels))
  (assert (some #(= "Size: Large (280px)" %) labels))
  (assert (not-any? #(s/includes? % "Medium") labels))
  (assert (some #(= "Move: Bottom-Left" %) labels))
  (assert (some #(= "Hide talking head" %) labels)))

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
(assert (= {:cmd "start" :device "/dev/video2" :size 280 :bounds {:x 10 :y 20 :w 600 :h 400}
            :corner :top-right :edn? false :test? true :auto? true :arg nil}
           (logic/parse-args ["start" "-d" "/dev/video2" "--size" "L" "--bounds" "10,20 600x400"
                              "--corner" "top-right" "--test" "--auto"])))
(assert (= {:cmd "resize" :device nil :size nil :bounds nil :corner nil
            :edn? false :test? false :auto? false :arg "L"}
           (logic/parse-args ["resize" "L"])))

;; Stream diameter & zero-restart resize invariants
(assert (= 280 (logic/stream-diameter 1.0)))
(assert (= 420 (logic/stream-diameter 1.5)))
(assert (= 560 (logic/stream-diameter 2.0)))
(assert (= 560 (logic/stream-diameter 3.0)))
(assert (not (logic/needs-stream-restart? "/dev/video0" 420 "/dev/video0" 420)))
(assert (logic/needs-stream-restart? "/dev/video0" 420 "/dev/video2" 420))
(assert (logic/needs-stream-restart? "/dev/video0" 420 "/dev/video0" 560))
(let [p1 (logic/gen-paths "/tmp/w" 1)
      p2 (logic/gen-paths "/tmp/w" 2)]
  (assert (not= (:frame p1) (:frame p2)))
  (assert (not= (:pid p1) (:pid p2)))
  (assert (not= (:err p1) (:err p2))))

;; Camera error diagnostics (busy / permission / disconnected)
(assert (= "Camera /dev/video0 is busy (in use by another app)."
           (logic/diagnose-ffmpeg-error "/dev/video0" "[video4linux2,v4l2] Cannot open video device /dev/video0: Device or resource busy")))
(assert (= "Permission denied opening camera /dev/video0."
           (logic/diagnose-ffmpeg-error "/dev/video0" "/dev/video0: Permission denied")))
(assert (= "Camera /dev/video2 is not connected."
           (logic/diagnose-ffmpeg-error "/dev/video2" "/dev/video2: No such file or directory")))

(println "camera tests passed")
