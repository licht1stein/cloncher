(ns shortcuts (:require [clojure.string :as s]))

(def home ["a" "s" "d" "f" "g" "h" "j" "k" "l"])
(def fallback
  ["b" "c" "e" "i" "m" "n" "o" "p" "q" "r" "t" "u" "v" "w" "x" "y" "z"
   "0" "1" "2" "3" "4" "5" "6" "7" "8" "9"])

(defn- reserve [fixed]
  (loop [i 0 assigned {} used #{} prefixes #{}]
    (if (= i (count fixed))
      [assigned used prefixes]
      (let [code (s/lower-case (nth fixed i))
            parts (mapv #(subs code 0 %) (range 1 (inc (count code))))]
        (if (or (empty? code) (contains? prefixes code)
                (some #(contains? used %) parts))
          (recur (inc i) assigned used prefixes)
          (recur (inc i) (assoc assigned i code) (conj used code) (into prefixes parts)))))))

;; Walk the product in keyboard order. A reserved key blocks its entire
;; subtree, while a prefix of one only blocks the leaf at this width.
(defn- collect [letters used prefixes needed depth stem out]
  (if (zero? depth)
    (if (contains? prefixes stem) out (conj out stem))
    (loop [i 0 result out]
      (if (or (= i (count letters)) (= needed (count result)))
        result
        (let [code (str stem (nth letters i))]
          (recur (inc i) (if (contains? used code)
                           result
                           (collect letters used prefixes needed (dec depth) code result))))))))

(defn- pool [used prefixes needed]
  (let [letters (if (every? #(contains? used %) home)
                  (filterv #(not (contains? used %)) fallback)
                  home)]
    (loop [width 1]
      (let [available (collect letters used prefixes needed width "" [])]
        (if (or (= needed (count available)) (= width 5))
          available
          (recur (inc width)))))))

(defn- allocate [fixed]
  (let [[assigned used prefixes] (reserve fixed)
        available (pool used prefixes (- (count fixed) (count assigned)))]
    (loop [i 0 j 0 result []]
      (if (= i (count fixed))
        result
        (if-let [code (get assigned i)]
          (recur (inc i) j (conj result code))
          (recur (inc i) (inc j) (conj result (get available j ""))))))))

(def pairs (collect home #{} #{} 81 2 "" []))

(defn codes [fixed live-count]
  ;; Pin the regular menu before allocating shortcuts for transient rows.
  (cond
    (pos? live-count)
    (allocate (into (vec (take live-count fixed))
                    (allocate (vec (drop live-count fixed)))))
    (and (<= (count fixed) 81) (not (some seq fixed)))
    (subvec (if (<= (count fixed) 9) home pairs) 0 (count fixed))
    :else (allocate fixed)))
