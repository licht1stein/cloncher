(ns bench-search (:require [browse :as browse] [expressions :as expressions]
                           [window :as window] [picker :as picker]))

;; Deterministic, in-memory traces. These do not launch providers or render.
(def paths
  (mapv (fn [n]
          (let [name (str (if (zero? (mod n 51)) "search" "config") n ".ec")
                path (str "src/launcher/" (mod n 12) "/" name)]
            [n path path name false]))
        (range 1500)))
(def history (mapv (fn [n] [(str "git log --oneline repo" n) "/work"]) (range 1000)))
(def msg
  (window/message {:mode :apps}
                  (mapv (fn [n] {:label (str "Application " n) :search "desktop launcher test"})
                        (range 400)) nil false))

(defn now [] (ec.core.time/monotonic-time :microsecond))
(defn sample []
  (let [t (now)
        narrow (browse/rank paths "sear" false)
        a (now)
        broad (browse/rank paths "conf" false)
        b (now)
        commands (expressions/rows-with {:atuin (fn [] history)} ">>git repo999")
        c (now)
        edited (reduce (fn [state ch] (picker/step state [ch ch false false]))
                       (picker/start msg) ["a" "p" "p" "BackSpace" "BackSpace" "BackSpace" "t" "e"])
        d (now)]
    (assert (= [30 80 1 "te"] [(count narrow) (count broad) (count commands) (:query edited)]))
    [(- a t) (- b a) (- c b) (- d c)]))

(sample)
(let [runs (mapv (fn [_] (sample)) (range 9))]
  (println "median microseconds over 9 runs")
  (doseq [[i label] (map-indexed vector ["files sear" "files conf" "history" "8 picker edits"])]
    (println label (nth (sort (mapv #(nth % i) runs)) 4))))
