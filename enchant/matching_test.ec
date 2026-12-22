(ns matching-test
  (:require [logic :as l] [matching :as m] [window :as window]))

(defn- choice [v xs] (l/disj* (mapv #(l/=== v %) xs)))

;; Cross each query with the bare and window/message contracts, both with
;; and without shortcuts. Use indices so nil limits are not logic variables.
(def queries
  ["" " \t " " STRASSE " "ss" "bs" "sky blue" "Blue  Sky" "x_y/z"
   "x/y" "xy" "wifi" "wi-fi" "wi--fi" "wifi blue" "🙂" "🙂я" "σ"
   "İ" "a.b" "ab" "a-b" "b" "zz" "a\u3000b" "蓝天" "é" "a a"])
(def limits [nil 0 3 80 -1])
(def cases
  (l/run* 1000
    (fn [q]
      (l/fresh3
        (fn [query limit mode]
          (l/conj* [(choice query queries) (choice limit (range (count limits)))
                    (choice mode (range 4)) (l/=== q [query limit mode])]))))))
(assert (= (* 4 (count limits) (count queries)) (count (set cases))))

(def labels
  ["Straße" "Blue Sky" "x_y/z" "Blue Sky" "WiFi Blue" "Blue Wifi"
   "WiFi Blue" "wifi" "wi-fi" "wifi" "wifi" "wifi" "wifi" "wifi"
   "🙂\u00a0Я" "ΟΣ ς Σ" "İ" "a.b" "a-b" "xab" "a b" "a b" "a b"
   "a a a a a a a a a a a ab" "a›b:c(d)[e],f" "蓝天" "É" "" "___"
   "a\u001cb\u0085c\u1680d\u2028e\u202ff\u205fg\u3000h" "é"])
(def message
  (window/message {}
    (mapv (fn [i]
            (merge {:label (nth labels i)}
                   (get {2 {:shortcut "bs"} 3 {:label "Other"}
                         4 {:window true} 5 {:live true}
                         6 {:app? true} 7 {:section 2}
                         8 {:shortcut "zz"} 9 {:network "connected" :order 2}
                         10 {:network "available"} 11 {:uses 100}
                         12 {:order -1} 13 {:network "connected"}
                         21 {:uses 1} 22 {:label "Other" :uses 14}} i {})))
          (range (count labels))) nil false))
(def details (nth message 8))
(def fixed (nth message 9))
(def ranking (nth message 14))
(def words (into labels ["a_b" "aaaaaaaaaaab" "x🙂.я" "a.b-c_d" "x.a-b" "a123456789b"]))
(def probes (into queries ["a." "a.b-c" "a.b-c_d" "🙂.я" "a_b" "aaab"]))

;; A single test-only Python invocation supplies the reference values,
;; including numeric scores which relative ordering alone cannot check.
(def oracle
  "import json,sys
sys.path.insert(0,'enchant/host')
import matching as m
labels,details,fixed,ranking,words,probes,cases,limits=json.load(sys.stdin)
index=list(map(m.prepare,labels))
print(json.dumps([[[t,w,i,sorted(c)] for t,w,i,c in index],
                  [[m.fuzzy(p,w) for w in words] for p in probes],
                  [m.rank(index,q,details if mode&1 else [],fixed if mode&2 else [],
                          limits[n],ranking if mode&1 else []) for q,n,mode in cases]],
                 ensure_ascii=False))")
(def index (mapv m/prepare labels))
(let [[out code] (ec.sys/cmd "python3" ["-B" "-c" oracle]
                   {:stdin (ec.data.json/encode [labels details fixed ranking words probes cases limits])})]
  (assert (zero? code) out)
  (let [[prepared scores results] (ec.data.json/decode out)]
    (doseq [i (range (count labels))]
      (let [[t w initials chars] (nth prepared i)]
        (assert (= [t w initials (set chars)] (nth index i)) (str "prepare " i))))
    (doseq [i (range (count probes)) j (range (count words))]
      (let [p (nth probes i) w (nth words j)]
        (assert (= (get-in scores [i j]) (m/fuzzy p w)) (pr-str [p w]))))
    (doseq [i (range (count cases))]
      (let [[q n mode] (nth cases i)
            rich (odd? mode)
            actual (m/rank index q (if rich details []) (if (> mode 1) fixed [])
                           (nth limits n) (if rich ranking []))]
        (assert (= (nth results i) actual) (pr-str [q n mode (nth results i) actual]))))))

(let [rows (vec (repeat 100 (m/prepare "Blue Sky")))]
  (assert (= (vec (range 80)) (m/rank rows "blue" [] [] 80 [])))
  (assert (= (vec (range 100)) (m/rank rows "blue" nil nil nil nil))))

;; Compare the incremental state against a fresh, exhaustive ranking after
;; every edit. Exercise codepoint expansion, initials, repeated tokens, a
;; changed middle, literal separators and shortcut-only hits.
(let [texts (mapv (fn [a b] (str a " " b)) (nth message 3) (nth message 4))
      full (mapv m/prepare texts)]
  (doseq [query (into queries ["a b c" "b s" "a-b:c" "A  B" "a ›" "STRASSE" "wf" "x_y/z" "wifİ"])]
    (let [cs (vec (seq query))]
      (reduce (fn [prev n]
                (let [q (apply str (take n cs))
                      next (m/search message q prev)
                      expected (m/rank full q details fixed 80 ranking)]
                  (assert (= expected (:matches next)) (pr-str [q expected (:matches next)]))
                  next))
              nil (concat (range 1 (inc (count cs))) (reverse (range 1 (count cs))))))))

;; A prefix can win for two edits, then lose to a different word or to
;; initials. Deferred fuzzy matching must reconsider the whole row.
(let [labels ["abacus axbyc" "abacus blue cat" "abacus" "abc" "a/b/c" "a.b-c"]
      msg (window/message {} (mapv #(hash-map :label %) labels) nil false)
      full (mapv (fn [a b] (m/prepare (str a " " b))) (nth msg 3) (nth msg 4))]
  (reduce (fn [previous q]
            (let [result (m/search msg q previous)]
              (assert (= (:matches result)
                         (m/rank full q (nth msg 8) (nth msg 9) 80 (nth msg 14))))
              result))
          nil ["a" "ab" "abc" "ab" "ab b" "ab bl"]))

;; Strong title matches win within a source group, even after 30 launches
;; of a metadata-only hit. A reserved shortcut still beats an exact name.
(doseq [kind [{} {:app? true} {:window true}]]
  (let [rows (mapv #(merge kind %) [{:label "Browser" :search "fire" :uses 30}
                                    {:label "Firefox" :uses 30}
                                    {:label "Fire"} {:label "Other" :shortcut "fire"}])
        msg (window/message {} rows nil false)
        first-pass (m/search msg "fire" nil)
        changed (m/search msg "bro" first-pass)]
    (assert (= [3 2 1 0] (:matches first-pass)))
    (assert (= [0] (:matches changed)))
    (assert (= (:matches first-pass) (:matches (m/search msg "fire" changed))))))

;; A page is not an index. The 81st hit must be able to become the first.
(let [msg (window/message {} (conj (vec (repeat 80 {:label "Alpha"})) {:label "Az"}) nil false)
      a (m/search msg "a" nil)]
  (assert (= 80 (count (:matches a))))
  (assert (= 81 (count (:rows a))))
  (assert (= [80] (:matches (m/search msg "az" a)))))

;; Compare scores, not just ordering, at both penalty cutoffs. Embedded
;; newlines must break words without moving any subsequent row's index.
(let [names (vec (for [n (range 13)] (str (apply str (repeat n "xx ")) "βeta")))
      labels (into names ["a.β" "abβ-β" "a-β" "a\nβ" "\nβ\n" "a/b" "a.b" "a🙂b" ""])
      msg (window/message {} (mapv (fn [x] {:label x}) labels) nil false)
      index (mapv (fn [a b] (m/prepare (str a " " b))) (nth msg 3) (nth msg 4))]
  (doseq [q ["β" "a" "b" "." "/" "🙂" "aβ" "ab" "a.b" "a/b" "xx β"]]
    (let [hits (m/search msg q nil)]
      (assert (= (:matches hits) (m/rank index q (nth msg 8) (nth msg 9) 80 (nth msg 14))))
      (when (= q "β")
        (doseq [n (range 13)]
          (assert (= (- 103 (min n 10)) (get-in hits [:rows n 5]))))))))
(println (count cases) "differential rankings and" (* (count probes) (count words)) "fuzzy scores passed")
