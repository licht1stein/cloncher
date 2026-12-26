(ns screenshot-test (:require [screenshot-logic :as logic] [clojure.string :as s]))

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

;; Drag normalization & validation
(assert (= {:x 100 :y 50 :w 200 :h 150}
           (logic/normalize-box [300 200] [100 50] 1920 1080)))
(assert (= {:x 0 :y 0 :w 1920 :h 1080}
           (logic/normalize-box [-50 -20] [2500 1200] 1920 1080)))
(assert (logic/valid-box? {:x 10 :y 10 :w 4 :h 4}))
(assert (not (logic/valid-box? {:x 10 :y 10 :w 3 :h 20})))
(assert (logic/valid-arrow? [10 10] [30 10]))
(assert (not (logic/valid-arrow? [10 10] [12 12])))
(assert (= "100,50 200x150" (logic/format-slurp {:x 100 :y 50 :w 200 :h 150})))

;; Auto-increment stamp numbering (undo restores count)
(assert (= 1 (logic/next-stamp-number [])))
(assert (= 2 (logic/next-stamp-number [{:tool :stamp :n 1} {:tool :arrow}])))
(assert (= 3 (logic/next-stamp-number [{:tool :stamp :n 1} {:tool :stamp :n 2}])))

;; Toolbar hit-testing (compact icon-only toolbar)
(let [tr (logic/toolbar-rect 1280 800)]
  (assert (= :tool-arrow (:id (logic/toolbar-hit (+ (:x tr) 20) (+ (:y tr) 20) 1280 800))))
  (assert (= :tool-stamp (:id (logic/toolbar-hit (+ (:x tr) 110) (+ (:y tr) 20) 1280 800))))
  (assert (= :tool-text (:id (logic/toolbar-hit (+ (:x tr) 245) (+ (:y tr) 20) 1280 800))))
  (assert (= :act-save (:id (logic/toolbar-hit (+ (:x tr) 525) (+ (:y tr) 20) 1280 800))))
  (assert (nil? (logic/toolbar-hit 10 10 1280 800))))

;; Preview fit-image & coordinate mapping
(let [fit (logic/fit-image 1920 1080 1280 800)]
  (assert (= 1232 (:w fit)))
  (assert (= 693 (:h fit)))
  (assert (= 24 (:x fit))))
(let [small (logic/fit-image 100 50 1280 800)]
  (assert (= 200 (:w small)))
  (assert (= 100 (:h small))))
(assert (= {:x 200 :y 100 :w 400 :h 200}
           (logic/display->image-box {:x 100 :y 50 :w 200 :h 100} 600 400 1200 800)))
(assert (= [200 100] (logic/display->image-pt [100 50] 600 400 1200 800)))

;; Arrow geometry & preview dots (barbed chevron head)
(let [g (logic/arrow-geometry 100 100 200 100 20 10)]
  (assert (= [200 100] (:tip g)))
  (assert (= 184 (:shaft-x2 g)))
  (assert (= 100 (:shaft-y2 g)))
  (assert (= [180 110] (:left g)))
  (assert (= [184 100] (:notch g)))
  (assert (= [180 90] (:right g))))
(assert (= 5 (count (logic/arrow-preview-dots [0 0] [100 100] 4))))

;; Evdev key mapping & text escaping / metrics
(assert (= "a" (logic/evdev->char 30 false)))
(assert (= "A" (logic/evdev->char 30 true)))
(assert (= "!" (logic/evdev->char 2 true)))
(assert (= " " (logic/evdev->char 57 false)))
(assert (nil? (logic/evdev->char 999 false)))
(assert (= "\\@100%%\\\\ok" (logic/escape-magick-text "@100%\\ok")))
(let [m (logic/text-box-metrics "Hello\nWorld!" 1920)]
  (assert (= 2 (count (:lines m))))
  (assert (> (:w m) 100))
  (assert (> (:h m) 60)))
(let [ed (logic/text-edit-magick-args "Hi" "#ff5555" 1920)]
  (assert (pos? (:w ed)))
  (assert (pos? (:h ed)))
  (assert (s/includes? (s/join " " (:args ed)) "Hi|")))

;; Magick args for rect, highlight, smooth blur (export + live extract), arrow, stamp, text
(let [args (logic/magick-annotation-args
             [{:tool :rect :color "#ff5555" :x 10 :y 20 :w 100 :h 50}
              {:tool :highlight :color "#f1fa8c" :x 30 :y 40 :w 80 :h 20}
              {:tool :blur :color "#ff5555" :x 5 :y 5 :w 50 :h 30}
              {:tool :arrow :color "#8be9fd" :x1 10 :y1 10 :x2 110 :y2 10}
              {:tool :stamp :color "#b9d65b" :x 80 :y 80 :n 1}
              {:tool :text :color "#ff5555" :x 120 :y 150 :text "Note 100%"}]
             1920 1080)
      joined (s/join " " args)
      live-args (logic/magick-annotation-args
                  [{:tool :blur :color "#ff5555" :x 100 :y 50 :w 200 :h 100}]
                  1920 1080 {:path "/tmp/cap.bgra" :w 3840 :h 2160})
      live-joined (s/join " " live-args)]
  (assert (s/includes? joined "roundrectangle 10,20 110,70"))
  (assert (s/includes? joined "#f1fa8c4a"))
  (assert (s/includes? joined "-scale 18% -blur 0x5"))
  (assert (s/includes? joined "polygon 110,10"))
  (assert (s/includes? joined "DejaVu-Sans-Bold"))
  (assert (s/includes? joined "-gravity Center"))
  (assert (s/includes? joined "Note 100%%"))
  (assert (s/includes? live-joined "-extract 400x200+200+100 bgra:/tmp/cap.bgra -alpha opaque -scale 18% -blur 0x5")))

;; Output selection & CLI parsing
(let [outs [{:id 10 :name "DP-1"} {:id 11 :name "eDP-1"}]]
  (assert (= {:id 11 :name "eDP-1"} (logic/select-output outs "eDP-1")))
  (assert (= {:id 10 :name "DP-1"} (logic/select-output outs "HDMI-1")))
  (assert (= {:id 10 :name "DP-1"} (logic/select-output outs nil))))
(assert (= "/home/me/Screenshots/2026-12-22_10-45-00.png"
           (logic/default-output-path "/home/me" "2026-12-22_10-45-00")))
(assert (= "/home/me/Pictures/Shots/2026-12-22_10-45-00.png"
           (logic/default-output-path "/home/me" "~/Pictures/Shots/" "2026-12-22_10-45-00")))
(assert (= "/tmp/shots/2026-12-22_10-45-00.png"
           (logic/default-output-path "/home/me" "/tmp/shots" "2026-12-22_10-45-00")))
(assert (= {:mode "region" :output nil :dir nil :copy? true :notify? true :annotate? true :delay-ms 0}
           (logic/parse-args [])))
(assert (= {:mode "screen" :output "/tmp/a.png" :dir "/tmp/d" :copy? false :notify? false :annotate? false :delay-ms 150}
           (logic/parse-args ["screen" "-o" "/tmp/a.png" "--dir" "/tmp/d" "--no-copy" "--no-notify" "--no-annotate" "--delay" "150"])))

(println "screenshot tests passed")
