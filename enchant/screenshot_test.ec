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

;; Output selection
(let [outs [{:id 10 :name "DP-1"} {:id 11 :name "eDP-1"}]]
  (assert (= {:id 11 :name "eDP-1"} (logic/select-output outs "eDP-1")))
  (assert (= {:id 10 :name "DP-1"} (logic/select-output outs "HDMI-1")))
  (assert (= {:id 10 :name "DP-1"} (logic/select-output outs nil))))

;; Default path
(assert (= "/home/me/Pictures/Screenshots/screenshot-20261222-104500.png"
           (logic/default-output-path "/home/me" "20261222-104500")))

;; CLI argument parsing
(assert (= {:mode "region" :output nil :copy? true :notify? true :delay-ms 0}
           (logic/parse-args [])))
(assert (= {:mode "screen" :output "/tmp/a.png" :copy? false :notify? false :delay-ms 150}
           (logic/parse-args ["screen" "-o" "/tmp/a.png" "--no-copy" "--no-notify" "--delay" "150"])))
(assert (= {:mode "select" :output nil :copy? true :notify? true :delay-ms 0}
           (logic/parse-args ["select"])))

(println "screenshot tests passed")
