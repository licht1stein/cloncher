(ns focus-test
  (:require [focus :as f] [logic :as l]
            [dev.verify.smt :as smt] [dev.verify.kernel :as kernel]))

;; Integer models only: parsing, floating point and argv are checked below.
(def laws
  [[:later-today
    ['(>= now 0) '(< target 86400) '(> target now) '(= wait (- target now))]
    '(and (> wait 0) (< wait 86400) (= (+ now wait) target))]
   [:next-day
    ['(>= target 0) '(< now 86400) '(<= target now) '(= wait (+ (- target now) 86400))]
    '(and (> wait 0) (<= wait 86400) (= (+ now wait) (+ target 86400)))]
   [:fractional-duration
    ['(>= whole 0) '(< whole 31536000) '(= seconds (+ whole 1))]
    '(and (> seconds 0) (<= seconds 31536000))]
   [:schedule-roundtrip
    ['(= duration (+ (* 60 whole-minutes) seconds)) '(>= seconds 0) '(< seconds 60)
     '(= whole-minutes (+ (* 60 hours) minutes)) '(>= minutes 0) '(< minutes 60)]
    '(and (= duration (+ (* 3600 hours) (+ (* 60 minutes) seconds)))
          (< (+ (* 60 minutes) seconds) 3600))]
   [:pause-excluded
    ['(<= start pause) '(<= pause resume) '(<= resume now)
     '(= elapsed (+ (- pause start) (- now resume)))]
    '(and (>= elapsed 0) (= elapsed (- (- now start) (- resume pause))))]
   [:lap-partition
    ['(>= previous 0) '(>= spent previous) '(>= now start)
     '(= total (+ spent (- now start))) '(= split (- total previous))]
    '(and (>= split 0) (= (+ previous split) total))]
   [:countdown-finish-before-pause
    ['(> limit 0) '(>= spent 0) '(>= now start) '(>= (- now start) (- limit spent))]
    '(>= (+ spent (- now start)) limit)]])

(doseq [[name assumptions claim] laws]
  (let [result (smt/prove assumptions claim {:no-cache true})
        cert (:certificate result)]
    (assert (= :proven (:modality result)) (str "Unproved: " name " " (:reason result)))
    (assert (:proved (kernel/check-unsat (:problem cert) (:proof cert)))
            (str "Rejected certificate: " name))))

;; Taking the same-day branch on equality would schedule zero seconds.
(let [bad (smt/prove ['(>= now 0) '(< target 86400) '(>= target now)]
                     '(> (- target now) 0) {:no-cache true})]
  (assert (and (= :refuted (:modality bad)) (map? (:witness bad)))))

(assert (= 300 (f/duration "5" 0)))
(assert (= 5400 (f/duration "1H 30m" 0)))
(assert (= 91 (f/duration "1.5m 0.1s" 0)))
(assert (= 31536000 (f/duration "365d" 0)))
(assert (= 60 (f/duration "at 00:00" 86340)))
(assert (= 86400 (f/duration "9.05" 32700)))
(doseq [text ["0" "" "1h junk" "24:00" "365d 1s" "-1m"]]
  (assert (nil? (f/duration text 0))))

(let [watch {"id" "a" "kind" "stopwatch" "phase" "running" "label" "Stopwatch"
             "digits" "00:08" "laps" [[1 "00:03.10" "00:03.10"] [2 "00:05.01" "00:08.11"]]}
      [row reminder] (f/active {"timer" watch "scheduled" [["launcher-reminder-abc.timer" "Tea" 3661]]})
      controls (get-in row [:action :items])]
  (assert (= ["Pause" "Record lap" "Lap history" "Restart" "Close"] (mapv :label controls)))
  (assert (= {:focus :lap :id "a"} (:alt-action row)))
  (assert (= "Lap 2  ·  00:05.01  /  00:08.11" (get-in controls [2 :action :items 0 :label])))
  (assert (= ["Resume" "Lap history" "Restart" "Close"]
             (mapv :label (get-in (f/overlay-row (assoc watch "phase" "paused")) [:action :items]))))
  (assert (= ["Restart" "Dismiss"]
             (mapv :label (get-in (f/overlay-row {"kind" "countdown" "phase" "finished"}) [:action :items]))))
  (assert (= {:focus :cancel :unit "launcher-reminder-abc.timer"} (:action reminder)))
  (assert (= "Enter to cancel · in 1h 1m 1s" (:subtitle reminder))))

(let [args (f/schedule-args :remind 30 "$HOME & <tea>" "abc")]
  (assert (= "--unit=launcher-reminder-abc" (nth args 4)))
  (assert (= "$HOME &amp; &lt;tea&gt;" (last args))))
(assert (= "lock-and-suspend" (last (f/schedule-args :sleep 120 "" "abc"))))

(doseq [[clock target] [["00:00" 0] ["at 9.05" 32700] ["23:59" 86340]]
        now [0 1 32699 32700 32701 86339 86340 86399]]
  (assert (= (inc (mod (- target now 1) 86400)) (f/duration clock now))))

;; Feed real parsed durations into scheduling and back through cancellation rows.
(doseq [[input seconds display] [["0.01s" 1 "0h 0m 1s"] ["59m59s" 3599 "0h 59m 59s"]
                                 ["60" 3600 "1h 0m 0s"] ["365d" 31536000 "8760h 0m 0s"]]
        [kind prefix message description command]
        [[:sleep "sleep" "ignored" "Lock & Suspend" ["noctalia" "msg" "session" "lock-and-suspend"]]
         [:remind "reminder" " " "Timer" ["notify-send" "--urgency=critical" "--expire-time=0" "--"
                                          "Timer" "Time’s up!"]]
         [:remind "reminder" "--$HOME & <tea>" "Reminder: --$HOME & <tea>"
          ["notify-send" "--urgency=critical" "--expire-time=0" "--" "Reminder" "--$HOME &amp; &lt;tea&gt;"]]]]
  (let [unit (str "launcher-" prefix "-abc")
        args (f/schedule-args kind (f/duration input 0) message "abc")
        name (str unit ".timer")
        [row] (f/active {"scheduled" [[name description seconds]]})]
    (assert (= (into ["--user" "--collect" "--quiet" "--expand-environment=no"
                      (str "--unit=" unit) (str "--description=" description)
                      (str "--on-active=" seconds "s") "--timer-property=AccuracySec=1s" "--"] command)
               args))
    (assert (= {:focus :cancel :unit name} (:action row)))
    (assert (= (str "Enter to cancel · in " display) (:subtitle row)))))

;; Query the permitted operations for each reachable kind/phase pair.
(def controls
  [["stopwatch" "running" [:pause :lap :restart :close]]
   ["stopwatch" "paused" [:resume :restart :close]]
   ["countdown" "running" [:pause :restart :close]]
   ["countdown" "paused" [:resume :restart :close]]
   ["countdown" "finished" [:restart :close]]])

(doseq [kind ["stopwatch" "countdown"]
        phase (if (= kind "stopwatch") ["running" "paused"] ["running" "paused" "finished"])
        laps (if (= kind "stopwatch") [[] [[1 "00:02.00" "00:02.00"]]] [[]])]
  (let [answers (l/run* 2 (fn [q] (l/disj* (mapv #(l/=== [kind phase q] %) controls))))
        row (f/overlay-row {"kind" kind "phase" phase "id" "current" "laps" laps})
        items (get-in row [:action :items])
        actions (mapv :action items)]
    (assert (= 1 (count answers)))
    (assert (= (mapv (fn [op] {:focus op :id "current"}) (first answers))
               (filterv :focus actions)))
    (assert (= (count laps) (count (filterv :items actions))))
    (assert (= (when (some #{:lap} (first answers)) {:focus :lap :id "current"})
               (:alt-action row)))))

(println "7 kernel-checked timer laws, 1 refutation, 24 clock, 12 schedule and 7 control cases passed")
