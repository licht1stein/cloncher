(ns dnd-test
  (:require [dev.verify.smt :as smt] [dev.verify.kernel :as kernel]
            [logic :as l] [launcher :as launcher] [providers :as providers]
            [picker :as p] [window :as w]))

;; Abstract count law: exactly one toggle for a searchable provider, and
;; never duplicate the already visible live action. Check the concrete
;; generator separately below, including disabled search and prefix edits.
(let [proof (smt/prove
              '[(or (= live 0) (= live 1)) (or (= configured 0) (= configured 1))
                (or (and (= live 0) (= extra configured)) (and (= live 1) (= extra 0)))]
              '(and (<= (+ live extra) 1) (or (= configured 0) (= (+ live extra) 1)))
              {:no-cache true})
      cert (:certificate proof)]
  (assert (= :proven (:modality proof)))
  (assert (:proved (kernel/check-unsat (:problem cert) (:proof cert)))))

(def cases (vec (for [on [false true] searchable [false true] prefix ["d" "dn" "dnd"]]
                  [on searchable prefix])))
(def answers (l/run* 13 (fn [q] (l/disj* (mapv #(l/=== q %) cases)))))
(assert (= (set cases) (set answers)))
(doseq [[on searchable prefix] answers]
  (let [config {:menus {:focus {:prompt "Focus" :searchable? searchable
                                :items [{:provider :focus/status}]}}}
        io {:run (fn [argv] (if (and on (= argv providers/dnd-command)) "enabled" ""))
            :env (fn [_] "") :read (fn [_] "")}
        live (providers/rows-with io :live)
        base (into live [{:label "Bluetooth settings" :subtitle "advanced settings"}
                         {:label "Wi-Fi settings" :subtitle "advanced settings"}])
        rows (launcher/root-options config base "")
        msg (w/message {:mode :main :query prefix :selected -1} rows (count base) false)
        result (reduce (fn [state ch] (p/step state [ch ch false false]))
                       (p/start msg) (drop (count prefix) (seq "dnd")))
        matches (mapv #(nth rows %) (:matches result))
        target (first matches)]
    (assert (= "dnd" (:query result)))
    (assert (= (if (or on searchable) 1 0) (count (filter #(= :dnd (:status %)) matches))))
    (when (or on searchable)
      (assert (= (if on "Turn off Do not disturb" "Do not disturb: Off") (:label target)))
      (when-not on (assert (= "Focus" (:path target))))
      (let [[index query] (:reply (p/step result ["Return" "" false false]))]
        (assert (= "dnd" query))
        (assert (= ["noctalia" "msg" "notification-dnd-toggle"] (get-in rows [index :action :argv])))))))
(println "DND: kernel-checked count law and 12 concrete picker traces passed")
