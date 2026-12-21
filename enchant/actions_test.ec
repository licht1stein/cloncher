(ns actions-test (:require [actions :as a] [logic :as l]))

;; The same opaque input appears twice. A real printf checks process
;; boundaries too, including empty arguments, without running a shell.
(def inputs ["" "two words" "-n" "$(false)" "~/literal" "a\nb" "'\"\\$*" "λ"])
(let [answers (l/run* 9 (fn [q] (l/disj* (mapv #(l/=== q %) inputs))))
      path (str (ec.sys/env "HOME") "/tool")
      args ["~/tool" :input "--" :input]]
  (assert (= (set inputs) (set answers)))
  (doseq [x answers]
    (assert (= ["~/tool" x "--" x] (a/argv {:argv args} x)))
    (assert (= [path x "--" x] (a/argv {:exec args} x)))
    (assert (= ["kitty" "--class" "pkg" "--title" "A B" "--hold" "--" path x "--" x]
               (a/argv {:terminal {:class "pkg" :title "A B" :wait? true :exec args}} x)))
    (assert (= (str "[" x "][--][" x "]")
               (a/command (a/argv {:exec ["printf" "[%s]" :input "--" :input]} x))))))

(assert (= ["kitty" "--" "sh" "-c" "a && b"] (a/argv {:terminal {:shell "a && b"}} nil)))
(doseq [action [{} {:exec "bad"} {:exec ["x" :unknown]} {:terminal {:exec []}}
                {:terminal {:exec ["x" 2]}} {:terminal {}}]]
  (assert (try (a/argv action "") false (catch _ _ true)) (str "Accepted " action)))
(println "Actions: 8 generated inputs across 4 argv paths, 1 shell wrapper, 6 rejections passed")
