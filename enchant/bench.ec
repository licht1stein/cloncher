(ns bench (:require [catalog :as c] [window :as w] [picker :as p] [scene :as scene]))

;; Run from the checkout with `ec run -I enchant enchant/bench.ec`.
;; No display adapter, desktop probes, subprocesses or saved user data.
;; Times stop at the scene commands, before rasterization and presentation.
(def cfg (c/load-config "resources/cloncher/default.edn"))
(def root (c/menu cfg :main))
(def items (:items root))
(def sample
  (into (into items (c/searchable cfg))
        (mapv (fn [n]
                {:label (str (nth ["Windows" "Network" "Editor" "Emacs Client"
                                    "Terminal" "Wi-Fi" "Browser"] (mod n 7)) " " n)
                 :subtitle "Applications" :search "Desktop utility"})
              (range 129))))

(defn now [] (ec.core.time/monotonic-time :microsecond))

(defn trace [menu query]
  (loop [state menu keys (seq query) times []]
    (if-let [ch (first keys)]
      (let [t (now)
            next (p/step state [ch ch false false])
            frame (scene/frame next)
            elapsed (- (now) t)]
        (assert (= "frame" (first frame)))
        (recur next (rest keys) (conj times elapsed)))
      times)))

(defn sample-times []
  (let [t (now)
        msg (w/message root sample (count items) false)
        projected (now)
        menu (p/start msg)
        frame (scene/frame menu)
        opened (now)]
    (assert (= "frame" (first frame)))
    (loop [i 0 state menu]
      (when (< i 20)
        (let [next (p/step state [(if (< i 10) "Down" "Up") "" false false])]
          (scene/frame next)
          (recur (inc i) next))))
    (let [step (quot (- (now) opened) 20)]
      (vec (concat [(- projected t) (- opened projected) step]
                   (trace menu "wifi") (trace menu "emacs"))))))

(sample-times)
(let [runs (mapv (fn [_] (sample-times)) (range 9))]
  (println (count sample) "rows; median microseconds over 9 runs")
  (doseq [[i label] (map-indexed vector ["projection" "initial scene" "arrow + scene"
                                         "w" "wi" "wif" "wifi" "e" "em" "ema" "emac" "emacs"])]
    (println label (nth (sort (mapv #(nth % i) runs)) 4))))
