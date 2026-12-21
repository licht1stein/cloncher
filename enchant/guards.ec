(ns guards)

;; Integer predicates in the SMT fragment. guards_test reads these exact
;; bodies; keep type checks at the boundaries before calling these functions.
(defn selectable? [index size]
  (and (>= index 0) (< index size)))

(defn fresh? [saved now ttl]
  (and (<= saved now) (< now (+ saved ttl))))

(defn nested? [depth]
  (> depth 1))

(defn current? [issued generation]
  (= issued generation))

(defn counters? [focus generation]
  (and (>= focus 0) (>= generation focus)))

(defn newer-or-tied? [age cutoff]
  (<= age cutoff))
