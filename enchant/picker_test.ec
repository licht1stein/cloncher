(ns picker-test
  (:require [picker :as p] [window :as w] [logic :as l] [scene :as scene]
            [dev.verify.smt :as smt] [dev.verify.kernel :as kernel]))

;; Translate the actual branches into their graph over mathematical integers.
;; A page with zero rows must NOT be admitted to the selection proof.
(let [forms (read-string (str "[" (slurp "enchant/picker.ec") "]"))
      [_ _ args body] (first (filter #(= 'clamp (second %)) forms))
      [op low small tail] body
      [op2 high large middle] tail]
  (assert (= ['[x n] 'if '(neg? x) 'if '(dec n)] [args op low op2 large]))
  (let [graph (list 'or
                    (list 'and '(< x 0) (list '= 'y small))
                    (list 'and '(>= x 0) high '(= y (- n 1)))
                    (list 'and '(>= x 0) (list 'not high) (list '= 'y middle)))
        claim '(and (>= y 0) (< y n))
        proof (smt/prove ['(> n 0) graph] claim {:no-cache true})
        cert (:certificate proof)
        bad (smt/prove ['(= n 0) graph] claim {:no-cache true})]
    (assert (= :proven (:modality proof)))
    (assert (:proved (kernel/check-unsat (:problem cert) (:proof cert))))
    (assert (and (= :refuted (:modality bad)) (map? (:witness bad))))))

(def rows [{:label "Alpha"} {:label "Beta"} {:label "Alpha"}])
;; Wayland scale is in 120ths. Given the quotient used by the adapter,
;; the physical edge must land within half a pixel of the logical edge.
(let [result (smt/prove ['(>= pixels 0) '(<= (* 120 pixels) (+ scaled 60))
                         '(< (+ scaled 60) (* 120 (+ pixels 1)))]
                        '(and (>= (- (* 120 pixels) scaled) -59)
                              (<= (- (* 120 pixels) scaled) 60)) {:no-cache true})
      cert (:certificate result)]
  (assert (= :proven (:modality result)))
  (assert (:proved (kernel/check-unsat (:problem cert) (:proof cert)))))
(def msg (w/message {:prompt "Test"} rows nil true))
(def page (p/start msg))
(assert (= 1 (p/source (p/step page ["Click" 18 64]))))
(assert (= page (p/step page ["Click" 18 39])))
(defn press [state key] (p/step state [key "" false false false]))
(defn type-char [state ch] (p/step state [ch ch false false false]))

(defn held [state key text] (p/step state [key text false false false true]))
(let [typed (held (type-char page "β") "β" "β")
      left (held typed "Left" "")
      deleted (held left "Delete" "")
      cleared (held deleted "BackSpace" "")
      jumping (press page "semicolon")]
  (assert (= "ββ" (:query typed)))
  (assert (= 1 (:cursor left)))
  (assert (= "β" (:query deleted)))
  (assert (= "" (:query cleared)))
  (assert (= cleared (held cleared "BackSpace" "")))
  (assert (= {:reply nil} (press cleared "BackSpace")))
  (assert (= jumping (held jumping "a" "a")))
  (assert (= page (held page "Return" "")))
  (assert (= 2 (:pos (held (press page "Down") "Down" "")))))

;; Generate navigation traces with empty, filtered and reordered pages.
(let [motions ["Up" "Down" "Page_Up" "Page_Down"]
      cases (vec (for [m [[] [2] [2 0] [1 2 0]] a motions b motions] [m a b]))
      answers (l/run* 65 (fn [q] (l/disj* (mapv #(l/=== q %) cases))))]
  (assert (= 64 (count (set answers))))
  (doseq [[m a b] answers]
    (let [end (press (press (assoc page :matches m) a) b)
          reply (:reply (press end "Return"))]
      (if (seq m)
        (do (assert (w/valid-choice? reply 3))
            (assert (= (nth m (:pos end)) (first reply))))
        (assert (nil? reply))))))

(let [filtered (type-char page "b")]
  (assert (= [1] (:matches filtered)))
  (assert (= [1 "b" true] (:reply (p/step filtered ["Return" "" true false]))))
  (assert (= [1 "b" false] (:reply (type-char (p/step filtered ["semicolon" ";" false false]) "a"))))
  (assert (= [2 "" false] (:reply (p/step page ["d" "d" false true]))))
  (assert (= {:reply nil} (press page "BackSpace")))
  (assert (= {:reply nil} (press filtered "Escape"))))

(let [input (p/start ["input" "Prompt"])
      edit (press (type-char (type-char input "🙂") "λ") "Left")
      note (type-char (press (p/start ["note" "Before" ""]) "Return") "β")]
  (assert (= "λ" (:query (press edit "BackSpace"))))
  (assert (= "🙂" (:query (press edit "Delete"))))
  (assert (= "Before\nβ" (:reply (p/step note ["Return" "" true false])))))

(let [root (press (p/start (w/message {:mode :initial} rows 3 false)) "Down")]
  (doseq [ch ["/" "@" "=" ">" "(" "a"]]
    (assert (= ["query" ch false ["" 1]] (:reply (type-char root ch))))))

;; All main rows stay put even when selection reaches the bottom and
;; there are more live actions than fit above the search field.
(let [items (mapv #(hash-map :label (str "Regular " %)) (range 14))
      page-at (fn [n i]
                (let [all (into (mapv #(hash-map :label (str "Live " %) :live true) (range n)) items)]
                  (p/start (w/message {:mode :initial :selected (+ i n)} all (count all) false))))
      regular (fn [state]
                (let [[_ _ h commands extra] (scene/frame state)
                      dy (or extra 0)]
                  [(- h dy)
                   (mapv (fn [cmd] (update cmd 2 - dy))
                         (filter #(and (= "text" (first %)) (>= (nth % 2) dy)) commands))]))]
  (doseq [i [0 5 13]]
    (let [base (page-at 0 i)]
      (assert (= 398 (nth (scene/frame base) 2)))
      (assert (= 0 (scene/hit base 53 51)))
      (assert (= 13 (scene/hit base 53 363)))
      (assert (= 398 (nth (scene/frame (assoc base :query "a" :pending true)) 2)))
      (doseq [n [1 2 5]]
        (let [updated (page-at n i) dy (nth (scene/frame updated) 4)]
          (assert (= (regular base) (regular updated)))
          (assert (= dy (if (= n 1) 36 60)))
          (assert (= (+ n (scene/hit base 53 51)) (scene/hit updated 53 (+ dy 51))))
          (assert (= (+ n 13) (scene/hit updated 53 (+ dy 363))))
          (assert (= (dec n) (scene/hit updated 53 (- dy 18))))))))
  (let [first-live (press (page-at 5 0) "Page_Up")]
    (assert (= 0 (scene/hit first-live 53 18)))
    (assert (= [0 "" false] (:reply (press first-live "Return"))))))
(println "Picker: kernel-checked navigation and scale bounds, empty-page refutation and 64 traces passed")
