(ns display-main (:require [display :as display] [window :as window]))

;; The legacy adapter accepts rectangles, not Surface textures.
(defn- expand-icon [[op x y _ _ _ asset :as command]]
  (if (= "icon" op)
    (mapv (fn [[dx dy w ink]] ["box" (+ x dx) (+ y dy) w 1 0 ink]) (second asset))
    [command]))

(reset! window/transport
        (fn [msg]
          (window/pipe (if (and (vector? (get msg 3)) (some #(= "icon" (first %)) (get msg 3)))
                         (update msg 3 #(vec (mapcat expand-icon %))) msg))))
(ec.sys/exit (display/run (ec.sys/argv)))
