(ns shortcuts-test
  (:require [shortcuts :as shortcuts] [clojure.string :as s] [logic :as l]))

;; In sorted order every proper prefix precedes its descendants. Equality
;; also counts as a conflict, so checking neighbours covers both cases.
(defn- checked [fixed live]
  (let [result (shortcuts/codes fixed live)
        ordered (sort result)]
    (assert (and (vector? result) (= (count fixed) (count result))))
    (doseq [[a b] (partition 2 1 (filter seq ordered))]
      (assert (not (s/starts-with? b a)) (str "Conflict: " a " " b)))
    result))

(def home (mapv str "asdfghjkl"))
(defn- blanks [n] (vec (repeat n "")))

;; Enumerate ordered requests so both directions of prefix conflicts,
;; duplicates and case folding occur before the generated keys.
(let [domain ["" "a" "A" "as" "asd" "s" "9"]
      cases (vec (for [a domain b domain c domain] [a b c]))
      answers (l/run* 344 (fn [q] (l/disj* (mapv #(l/=== q %) cases))))]
  (assert (= 343 (count (distinct answers))))
  (doseq [requests answers]
    (let [result (checked (into requests (blanks 9)) 0)]
      (assert (every? seq result))
      (when (seq (first requests))
        (assert (= (s/lower-case (first requests)) (first result)))))))

(doseq [n [0 1 9 10 80 81 82 730 2000]]
  (let [regular (checked (blanks n) 0)]
    (assert (every? seq regular))
    (let [with-live (checked (blanks (+ n 2)) 2)]
      (assert (= regular (vec (drop 2 with-live))))
      ;; All 81 home pairs pinned leave no descendants for live keys.
      (if (= n 81)
        (assert (= ["" ""] (vec (take 2 with-live))))
        (assert (every? seq with-live))))
    (when (>= n 9)
      (assert (every? seq (checked (into home (blanks (- n 9))) 0))))))

(assert (= ["as" "s" "d" "f"] (checked ["AS" "a" "as" ""] 0)))
(assert (= ["a" "s" "d"] (checked ["a" "as" ""] 0)))
(assert (= ["aa" "as" "ad" "af" "ag" "ah" "aj" "ak" "al" "sa"]
           (checked (blanks 10) 0)))
(assert (= (into ["b" "c"] home) (checked (blanks 11) 2)))
(assert (= ["s" "a" "d"] (checked ["" "" "D"] 1)))
(assert (= ["a" "d" "s"] (checked ["A" "" ""] 1)))
(println "shortcuts: fixed conflicts, prefix freedom and live stability passed")
