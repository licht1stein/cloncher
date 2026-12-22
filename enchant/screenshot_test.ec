(ns screenshot-test (:require [screenshot-logic :as logic]))

;; SHM format mapping
(assert (= "bgra" (logic/pix-fmt 0)))
(assert (= "bgr0" (logic/pix-fmt 1)))
(assert (= "rgba" (logic/pix-fmt 875708993)))
(assert (= "rgb0" (logic/pix-fmt 875709016)))
(assert (nil? (logic/pix-fmt 99999)))

;; Buffer selection picks first supported SHM format
(assert (= {:format 1 :width 1920 :height 1080 :stride 7680}
           (logic/pick-buffer [{:format 999 :width 1920 :height 1080 :stride 7680}
                               {:format 1 :width 1920 :height 1080 :stride 7680}
                               {:format 0 :width 1920 :height 1080 :stride 7680}])))
(assert (nil? (logic/pick-buffer [{:format 999 :width 10 :height 10 :stride 40}])))

;; Drag normalization (any direction + clamping to output bounds)
(assert (= {:x 100 :y 50 :w 200 :h 150}
           (logic/normalize-box [300 200] [100 50] 1920 1080)))
(assert (= {:x 0 :y 0 :w 1920 :h 1080}
           (logic/normalize-box [-50 -20] [2500 1200] 1920 1080)))
(assert (logic/valid-box? {:x 10 :y 10 :w 4 :h 4}))
(assert (not (logic/valid-box? {:x 10 :y 10 :w 3 :h 20})))
(assert (= "100,50 200x150" (logic/format-slurp {:x 100 :y 50 :w 200 :h 150})))

;; Preview fit-image & display->image coordinate mapping
(let [fit (logic/fit-image 1920 1080 1280 800)]
  (assert (= 1232 (:w fit)))
  (assert (= 693 (:h fit)))
  (assert (= 24 (:x fit))))
(let [small (logic/fit-image 100 50 1280 800)]
  ;; Capped at 2x upscale
  (assert (= 200 (:w small)))
  (assert (= 100 (:h small))))
(assert (= {:x 200 :y 100 :w 400 :h 200}
           (logic/display->image-box {:x 100 :y 50 :w 200 :h 100} 600 400 1200 800)))

;; ffmpeg annotation filters
(assert (= ["drawbox=x=10:y=20:w=100:h=50:color=#ff5555:t=5"
            "drawbox=x=30:y=40:w=80:h=20:color=#f1fa8c@0.38:t=fill"
            "drawbox=x=5:y=5:w=50:h=30:color=#0a1512:t=fill"]
           (logic/annotation-filters
             [{:tool :rect :color "#ff5555" :x 10 :y 20 :w 100 :h 50}
              {:tool :highlight :color "#f1fa8c" :x 30 :y 40 :w 80 :h 20}
              {:tool :redact :color "#ff5555" :x 5 :y 5 :w 50 :h 30}]
             1920 1080)))

;; Output selection
(let [outs [{:id 10 :name "DP-1"} {:id 11 :name "eDP-1"}]]
  (assert (= {:id 11 :name "eDP-1"} (logic/select-output outs "eDP-1")))
  (assert (= {:id 10 :name "DP-1"} (logic/select-output outs "HDMI-1")))
  (assert (= {:id 10 :name "DP-1"} (logic/select-output outs nil))))

;; Default path
(assert (= "/home/me/Pictures/Screenshots/screenshot-20261222-104500.png"
           (logic/default-output-path "/home/me" "20261222-104500")))

;; CLI argument parsing
(assert (= {:mode "region" :output nil :copy? true :notify? true :annotate? true :delay-ms 0}
           (logic/parse-args [])))
(assert (= {:mode "screen" :output "/tmp/a.png" :copy? false :notify? false :annotate? false :delay-ms 150}
           (logic/parse-args ["screen" "-o" "/tmp/a.png" "--no-copy" "--no-notify" "--no-annotate" "--delay" "150"])))
(assert (= {:mode "select" :output nil :copy? true :notify? true :annotate? true :delay-ms 0}
           (logic/parse-args ["select"])))

(println "screenshot tests passed")
