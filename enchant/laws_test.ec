(ns laws-test
  (:require [dev.verify.smt :as smt] [dev.verify.kernel :as kernel]
            [logic :as l] [session :as session] [browse :as browse]))

;; These are integer models of the guards, not a proof of the whole runtime.
;; Check the solver certificates independently; unknown is not a pass.
(def laws
  [[:generation-dominates-focus
    ['(>= gen focus) '(>= focus 0) '(>= moved 0) '(<= moved 1)
     '(= next-gen (+ gen 1)) '(= next-focus (+ focus moved))]
    '(and (>= next-gen next-focus) (>= next-focus 0))]
   [:consumed-token-stays-stale
    ['(<= issued gen) '(= consumed (+ gen 1)) '(>= current consumed)]
    '(not (= issued current))]
   [:back-preserves-root
    ['(> depth 1) '(= after (- depth 1))]
    '(>= after 1)]
   [:push-then-back
    ['(>= depth 1) '(= pushed (+ depth 1)) '(= popped (- pushed 1))]
    '(and (> pushed 1) (= popped depth))]
   [:snapshot-freshness
    ['(>= now saved) '(= expiry (+ saved 2000)) '(< now expiry)]
    '(< (- now saved) 2000)]
   ;; File tuples sort by ascending relevance tier, then negative mtime.
   ;; For an older candidate with no stronger tier, later fields cannot win.
   [:pruning-safe
    ['(>= tier cutoff-tier) '(> age cutoff-age)]
    '(not (or (< tier cutoff-tier)
              (and (= tier cutoff-tier) (<= age cutoff-age))))]
   [:page-bound
    ['(>= ahead 80) '(>= extra 0) '(= position (+ ahead extra))]
    '(> position 79)]])

(doseq [[name assumptions claim] laws]
  (let [result (smt/prove assumptions claim {:no-cache true})
        cert (:certificate result)]
    (assert (= :proven (:modality result)) (str "Unproved: " name " " (:reason result)))
    (assert (:proved (kernel/check-unsat (:problem cert) (:proof cert)))
            (str "Rejected certificate: " name))))

;; Mutating > to >= in the age guard loses ties. Require a concrete witness.
(let [bad (smt/prove ['(>= age cutoff) '(>= width 1) '(>= best 1)]
                     '(not (and (= age cutoff) (< width best))) {:no-cache true})]
  (assert (and (= :refuted (:modality bad)) (map? (:witness bad)))))

;; A relation describing the expected depth and focus deltas for accepted
;; events. Drive the real state machine with each answer, then replay an old
;; view and an old completion against it. Neither may affect the session.
(def transitions
  [[{:event :push :view {}} 1 1] [{:event :back} -1 1]
   [{:event :fill :view {}} 0 1] [{:event :view :view {}} 0 0]
   [{:event :async :view {}} 0 0] [{:event :complete :reply :ok} 0 0]])
(let [answers (l/run* 7 (fn [q] (l/disj* (mapv #(l/=== q %) transitions))))]
  (assert (= (set transitions) (set answers)))
  (doseq [depth [2 3 8] [event depth-change focus-change] answers]
    (let [state (session/step (session/open {}) {:event :reconfigure :views (vec (repeat depth {}))})
          generation (:generation state)
          after (session/step state (assoc event :generation generation))]
      (assert (session/valid? after))
      (assert (= (inc generation) (:generation after)))
      (assert (= (+ depth depth-change) (count (:stack after))))
      (assert (= (+ (:focus state) focus-change) (:focus after)))
      (assert (= after (session/step after {:event :async :generation generation :view {:late true}})))
      (assert (= after (session/step after {:event :complete :generation generation :reply :late}))))))

;; Force the optimized ranker across a batch boundary at each cutoff tier.
;; Older, stronger matches and shorter ties must survive; hidden exact names
;; count as matches even without a dot-prefixed query.
(doseq [[path winner] [["abc/path" "old/a-b-c"] ["a-b-c" "old/xabc"]
                       ["xabc" "old/.hidden/abc"] ["abc" "z/abc"]]]
  (let [batch (mapv #(str "2\tlong-directory-" % "/" path "\u0000") (range 256))
        tail (str (if (= path "abc") "2" "1") "\t" winner "\u0000")
        index (browse/parse-snapshot (str (apply str batch) tail))
        results (browse/rank index "abc" false)]
    (assert (= 80 (count results)))
    (assert (= winner (first results)) (str "Lost " winner))))
(println "7 kernel-checked SMT laws, 1 refutation, 18 transition cases and 4 ranking boundaries passed")
