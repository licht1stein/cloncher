(ns surface-main (:require [clojure.string :as s] [overlay :as overlay] [surface.gpu.wayland :as wl]
                           [display :as display] [window :as window] [providers :as providers]))

(def client (atom nil))
(def framebuffer (atom nil))
(def probes (atom nil))

(defn px [scale n] (int (+ 0.5 (* scale n))))

(def icon-fb (atom nil))
(defn icon! [bg spans]
  (let [fb (or @icon-fb (reset! icon-fb (ec.gfx/create 20 20)))]
    (ec.gfx/fill-rect fb 0 0 20 20 (read-string (str "0xff" (subs bg 1))))
    (doseq [[x y w ink] spans]
      (let [alpha (if (= 9 (count ink)) (subs ink 7) "ff")]
        (ec.gfx/fill-rect fb x y w 1 (read-string (str "0x" alpha (subs ink 1 7))))))
    fb))

;; Surface's SHM slots use XRGB. Render opaque theme colors, using whole
;; scanlines for the panel and row bands instead of per-pixel blending.
(defn draw! [fb scale pw ph [op x y w size a b]]
  (let [left (px scale x) top (px scale y)
        width (- (px scale (+ x w)) left)
        height (- (px scale (+ y size)) top)
        color (read-string (str "0xff" (subs (if (= op "text") a b) 1 7)))]
    (case op
      "text" (let [cell-width (* 8 (count (seq b)))]
               (when (and (pos? cell-width) (pos? width))
               (ec.gfx/draw-text-aa fb left top
                                    (cond (= b "❯") ">" (and (= w 32) (>= size 16)) "*" :else b)
                                    ;; Short badges must fit whole 8px bitmap cells.
                                    color "mono" (if (<= w 96)
                                                   (min (px scale size) (max 10 (* 10 (quot width cell-width))))
                                                   (px scale size))
                                    left top width (- ph top))))
      "spinner" (ec.gfx/draw-text-aa fb left top "*" color "mono" (px scale 13))
      "box" (cond (>= w 600) (ec.gfx/fill-rect fb 0 top pw height color)
                  (zero? a) (ec.gfx/fill-rect fb left top width height color)
                  :else (ec.gfx/rounded-rect fb left top width height (px scale a) color 0 0 0 0 pw ph))
      nil)))

(defn render! [c [_ w h commands extra]]
  (let [scale (:scale @c)
        [pw ph] (wl/phys-dims w h scale true)
        [old ow oh] @framebuffer
        fb (or old (ec.gfx/create pw ph))]
    (when (and old (or (not= pw ow) (not= ph oh))) (ec.gfx/resize! fb pw ph))
    (reset! framebuffer [fb pw ph])
    (let [background (nth (second commands) 6)]
      (ec.gfx/fill-rect fb 0 0 pw ph (read-string (str "0xff" (subs background 1 7)))))
    (doseq [cmd (drop 2 commands)]
      (when-not (= "icon" (first cmd)) (draw! fb scale pw ph cmd)))
    (overlay/icons! c (filterv #(= "icon" (first %)) commands) icon!)
    (overlay/present! c fb w h pw ph (or extra 0))))

(defn batch [commands]
  (let [jobs (mapv (fn [argv]
                     (ec.sys/spawn-thread
                       (fn [] (try ((:run providers/desktop) argv) (catch _ "")))))
                   commands)]
    (mapv ec.sys/join-thread jobs)))

(defn start! [commands]
  (let [done (atom false)
        job (ec.sys/spawn-thread (fn []
                                   (let [results (batch commands)]
                                     (reset! done true)
                                     results)))]
    (reset! probes {:done done :job job})))

(defn collect! []
  (let [job (:job @probes)]
    (reset! probes nil)
    (when job (ec.sys/join-thread job))))

(defn event! [c frame]
  (loop []
    (when (:dirty @c) (render! c frame))
    (cond
      (seq (:events @c))
      (let [event (first (:events @c))]
        (swap! c update :events #(vec (rest %)))
        event)
      (and (get frame 5) @probes @(:done @probes)) ["Status" (collect!)]
      :else (do (overlay/pump! c (if (and (get frame 5) @probes) 16 1000)) (recur)))))

(defn close! []
  (when-let [c @client] (overlay/disconnect! c) (reset! client nil))
  true)

(defn typeahead! [c]
  ;; Only consume consecutive plain characters. Leave editing, shortcut
  ;; and activation events in order for the picker.
  (overlay/pump! c 0)
  (let [chars (take-while (fn [[key text ctrl alt]]
                            (and (string? text) (seq text) (not ctrl) (not alt)
                                 (not= key "semicolon")))
                          (:events @c))]
    (swap! c update :events #(vec (drop (count chars) %)))
    (s/join "" (mapv second chars))))

(defn exchange [frame]
  (case (first frame)
    "hide" (close!)
    "collect" (collect!)
    "typeahead" (typeahead! @client)
    (let [c (or @client (reset! client (overlay/connect!)))]
      (render! c frame)
      (when (and (get frame 6) (not @probes)) (start! (get frame 6)))
      (if (= "frame" (first frame)) (event! c frame) true))))

(reset! window/transport exchange)
(reset! providers/batch-runner batch)
(let [result (display/run (ec.sys/argv))]
  (close!)
  (ec.sys/exit result))
