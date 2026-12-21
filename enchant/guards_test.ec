(ns guards-test (:require [dev.verify.smt :as smt] [dev.verify.kernel :as kernel]))

;; Read the actual pure guard expressions, not another copy of their code.
;; Prove both directions: rejecting every request is not a valid solution.
;; The kernel deals in mathematical integers, not machine overflow or types.
(def contracts
  {'selectable? ['[index size] '(and (> index -1) (<= (+ index 1) size))]
   'fresh? ['[saved now ttl] '(and (>= (- now saved) 0) (< (- now saved) ttl))]
   'nested? ['[depth] '(>= (- depth 1) 1)]
   'current? ['[issued generation] '(and (<= issued generation) (<= generation issued))]
   'counters? ['[focus generation] '(and (>= focus 0) (>= (- generation focus) 0))]
   'newer-or-tied? ['[age cutoff] '(not (> age cutoff))]})

(defn prove! [name assumption conclusion]
  (let [result (smt/prove [assumption] conclusion {:no-cache true})
        cert (:certificate result)]
    (assert (= :proven (:modality result)) (str name " " (:modality result) " " (:witness result)))
    (assert (:proved (kernel/check-unsat (:problem cert) (:proof cert)))
            (str "Kernel rejected " name))))

(let [forms (rest (read-string (str "[\n" (slurp "enchant/guards.ec") "\n]")))]
  (assert (= (set (keys contracts)) (set (map second forms))))
  (doseq [form forms]
    (let [[op name params body] form [signature property] (get contracts name)]
      (assert (and (= 'defn op) (= 4 (count form)) (= signature params)))
      (prove! name body property)
      (prove! name property body))))
(println "12 kernel-checked implications from the 6 executable guard bodies")
