(ns expressions-test (:require [expressions :as e] [logic :as l]
                               [dev.verify.smt :as smt] [dev.verify.kernel :as kernel]))

(def files
  {"/fixture/.histfile" ": 12:0;git status\nls\n: 13:1;git status\nprintf a\\\nprintf b\n"
   "/cache/launcher/commands.json" "[{\"cmd\":\"git status\",\"count\":3},{\"cmd\":\"git add\"}]"
   "/cache/launcher/calc.json" "[{\"expr\":\"2+2\",\"result\":\"4\"},{\"expr\":\"2 m+1 m\",\"result\":\"3 m\"}]"
   "/cache/launcher/lisp.json" "[{\"expr\":\"(list-windows)\",\"result\":\"Browser\"}]"})

(def io {:env {"HOME" "/fixture" "XDG_CACHE_HOME" "/cache"}
         :read files
         :calculate (fn [expr] (get {"4*2" "8" "(3 m)+4" "7 m" "4+4" "8"} expr))})

(defn rows [q] (e/rows-with io q))

(assert (= [] (rows "ordinary")))
(assert (= ["git status" "git add"] (mapv :label (rows ">"))))
(assert (= ["git" "git" "git status" "git add"] (mapv :label (rows ">git"))))
(let [[main other] (rows "> EDITOR=foo /bin/ssh host; echo $USER")]
  (assert (= {:expression :command :command "EDITOR=foo /bin/ssh host; echo $USER" :terminal? true}
             (:action main)))
  (assert (= (:alt-action main) (:action other))))
(assert (= ["printf a ⏎ printf b" "git status" "ls"] (mapv :label (rows ">>"))))
(assert (= "printf a\nprintf b" (get-in (first (rows ">>>printf")) [:action :command])))
(assert (= ["git status"] (mapv :label (rows ">> STA git"))))
(assert (= "kitty" (:hint (first (rows ">>git")))))
(assert (= "background" (:hint (first (rows ">>>git")))))
(let [history (e/parse-atuin "/work dir\tgit status\u0000bad\u0000/old\tgit status\u0000/dir\tls\npwd\u0000")
      rows (e/rows-with (assoc io :atuin (fn [] history)) ">>")]
  (assert (= ["git status" "ls ⏎ pwd"] (mapv :label rows)))
  (assert (= "/work dir" (get-in rows [0 :action :directory])))
  (assert (= "/dir" (get-in rows [1 :alt-action :directory]))))
(assert (= "pwd" (:label (first (e/rows-with (assoc io :read {"/fixture/.zsh_history" "pwd"}) ">>")))))

(assert (= ["4" "3 m"] (mapv :label (rows "="))))
(assert (= {:edit "=2 m+1 m"} (:action (first (rows "=3 m")))))
(doseq [q ["=*2" "=ans*2+" "=_1*2" "=_*2"]]
  (assert (= {:expression :calc :expr "4*2" :result "8"} (:action (first (rows q))))))
(assert (= "7 m" (:label (first (rows "=_2+_")))))
(doseq [q ["=-file /tmp/foo" "=save(1)" "=plot 42" "=2\nquit" "=1; echo x" "=(command 2)"]]
  (assert (empty? (e/rows-with (assoc io :calculate (fn [_] (throw (ex-info "Unexpected qalc call" {})))) q))))

(assert (= {:edit "(list-windows)"} (:action (first (rows "(")))))
(assert (= :windows (:expression (:action (first (rows "(list-windows)"))))))
(assert (:previous (:action (first (rows "(-> (list-windows) first focus)")))))
(assert (= "kitty" (:app (:action (first (rows "(->> (list-windows) (filter #(= \"kitty\" (:app-id %))))"))))))
(doseq [q ["(eval 1)" "(list-windows) (run)" "(focus {:id 1})" "(ec.sys/cmd \"ls\" [])"]]
  (assert (= {:edit "(help)"} (:action (first (rows q))))))
;; Model the zero-based history cutoff and the one-based answer lookup.
;; Exercise the actual cutoffs below, independently of these arithmetic laws.
(doseq [[law assumptions claim]
        [[:typed-reserves-two ['(>= rank 0) '(= slot (+ rank 2))]
          '(or (and (< rank 78) (< slot 80)) (and (>= rank 78) (>= slot 80)))]
         [:answer-index ['(> n 0) '(<= n size) '(= idx (- n 1))]
          '(and (>= idx 0) (< idx size))]]]
  (let [result (smt/prove assumptions claim {:no-cache true})
        cert (:certificate result)]
    (assert (= :proven (:modality result)) (str "Unproved " law))
    (assert (:proved (kernel/check-unsat (:problem cert) (:proof cert))) (str "Rejected " law))))

;; Record all reads (including attempts swallowed by a fallback). A prefix
;; may consult only its own source. No process or user history is involved.
(def modes
  [["ordinary" [] nil] [" " [] nil] [" /bin/ls" [] nil]
   [">echo" [:commands] :command] [" >> echo" [:atuin] :command]
   [">>>echo" [:atuin] :command]
   ["=2+2" [:calc :calculate] :calc] ["=save(1)" [:calc] nil]
   ["(list-windows)" [:lisp] :windows] ["(focus (first (list-windows)))" [:lisp] :windows]
   ["(help)" [:lisp] :edit] ["(list-windows) extra" [:lisp] :edit]])
(let [answers (l/run* 13 (fn [q] (l/disj* (mapv #(l/=== q %) modes))))]
  (assert (= (set modes) (set answers)))
  (doseq [[q expected kind] answers]
    (let [calls (atom [])
          fixture {:env (:env io)
                   :read (fn [path]
                           (swap! calls conj (get {"/cache/launcher/commands.json" :commands
                                                   "/cache/launcher/lisp.json" :lisp
                                                   "/cache/launcher/calc.json" :calc} path path))
                           "[]")
                   :atuin (fn [] (swap! calls conj :atuin) [["echo" "/demo"]])
                   :calculate (fn [_] (swap! calls conj :calculate) "4")}
          result (e/rows-with fixture q)
          action (:action (first result))]
      (assert (= expected @calls) (str q " accessed " @calls))
      (case kind
        nil (assert (empty? result) q)
        :edit (assert (and (seq result) (every? #(= [:edit] (vec (keys (:action %)))) result)) q)
        (assert (= kind (:expression action)) q)))))

;; Duplicates and misses do not consume slots. Both activations retain
;; the first occurrence's directory.
(let [cmds (mapv #(str "echo " %) (range 90))
      pairs (vec (mapcat #(vector ["skip" "/skip"] [% "/first"] [% "/later"]) cmds))
      fixture (assoc io :atuin (fn [] pairs)
                        :read {"/cache/launcher/commands.json"
                               (ec.data.json/encode (mapv #(hash-map "cmd" (first %)) pairs))})]
  (assert (= (into ["echo" "echo"] (take 78 cmds))
             (mapv :label (e/rows-with fixture ">echo"))))
  (doseq [prefix [">>" ">>>"]]
    (let [result (e/rows-with fixture (str prefix "ECHO"))]
      (assert (= (vec (take 80 cmds)) (mapv :label result)))
      (doseq [r result]
        (assert (= {:expression :command :command (:label r) :directory "/first"
                    :terminal? (= prefix ">>")} (:action r)))
        (assert (= (assoc (:action r) :terminal? (= prefix ">>>")) (:alt-action r)))))))

(let [tape (mapv #(hash-map "expr" (str % "+1") "result" (str (inc %))) (range 55))
      query (fn [n] (str "(->> (list-windows) (filter #(= \"app" n "\" (:app-id %))))"))
      past (into [{"expr" "(eval 1)"}] (mapv #(hash-map "expr" (query %)) (range 30)))
      fixture (assoc io :read {"/cache/launcher/calc.json" (ec.data.json/encode tape)
                               "/cache/launcher/lisp.json" (ec.data.json/encode past)}
                        :calculate (fn [x] (when (= "55+1" x) "56")))
      calc (e/rows-with fixture "=_55+1")
      help (e/rows-with fixture "(help)")]
  (assert (= (into ["56"] (map str (range 1 51))) (mapv :label calc)))
  (assert (= 27 (count help)))
  (assert (= (mapv query (range 24)) (mapv #(get-in % [:action :edit]) (take 24 help))))
  (doseq [q ["=_0+1" "=_56+1" "=_1foo" "=ans.x"]]
    (let [blocked (assoc fixture :calculate (fn [_] (throw (ex-info q {}))))]
      (assert (empty? (e/rows-with blocked q)) q))))
;; Validate after answer expansion, including the length of the result.
(let [digits (apply str (repeat 1024 "1"))
      calls (atom [])
      fixture (assoc io :read {"/cache/launcher/calc.json"
                               (ec.data.json/encode [{"expr" "x" "result" digits}
                                                     {"expr" "y" "result" "save(1)"}])}
                        :calculate (fn [expr] (swap! calls conj expr) nil))]
  (doseq [q ["=_1" "=_1+1" "=_2"]] (e/rows-with fixture q))
  (assert (= [digits] @calls)))
(println "Expressions: 2 kernel-checked laws, 12 generated modes and history boundaries passed")
