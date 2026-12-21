(ns focus (:require [clojure.string :as s] [window :as window]))

(defn duration [text now]
  ;; now is local seconds since midnight. Keep clock parsing ahead of decimals.
  (let [input (s/lower-case (s/trim text))]
    (if-let [[_ h m] (re-matches #"(?:at\s*)?([01]?\d|2[0-3])[:.]([0-5]\d)" input)]
      (let [delta (- (+ (* 3600 (parse-long h)) (* 60 (parse-long m))) now)]
        (if (pos? delta) delta (+ delta 86400)))
      (let [value (if (re-matches #"[0-9]+(?:\.[0-9]+)?" input) (str input "m") input)]
        (when (re-matches #"(?:[0-9]+(?:\.[0-9]+)?\s*[smhd]\s*)+" value)
          (let [seconds (reduce + 0 (map (fn [[_ n unit]]
                                          (* (parse-double n) (get {"s" 1 "m" 60 "h" 3600 "d" 86400} unit)))
                                        (re-seq #"([0-9]+(?:\.[0-9]+)?)\s*([smhd])" value)))]
            (when (and (pos? seconds) (<= seconds 31536000))
              (if (> seconds (long seconds)) (inc (long seconds)) (long seconds)))))))))

(defn- command [program args]
  (let [[out code] (ec.sys/cmd program args)]
    (when-not (zero? code) (throw (str program " failed: " out)))
    (s/trim out)))

(defn- host [request]
  (ec.data.json/decode
   (command (str (ec.sys/env "CLONCHER_ROOT") "/enchant/host/timer")
            [(ec.data.json/encode request)])))

(defn overlay-row [timer]
  (let [id (get timer "id") label (get timer "label") phase (get timer "phase")
        watch (= "stopwatch" (get timer "kind")) lap? (and watch (= phase "running"))
        laps (get timer "laps") paused (= phase "paused") done (= phase "finished")
        control (fn [title op] {:label title :action {:focus op :id id}})
        items (concat
               (when-not done [(if paused (control "Resume" :resume) (control "Pause" :pause))])
               (when lap? [(control "Record lap" :lap)])
               (when (seq laps)
                 [{:label "Lap history"
                   :action {:prompt "Stopwatch laps · split / total"
                            :items (mapv (fn [[n split total]]
                                           {:label (str "Lap " n "  ·  " split "  /  " total)})
                                         (reverse laps))}}])
               [(control "Restart" :restart) (control (if done "Dismiss" "Close") :close)])]
    (merge {:label label :icon (if watch "󰔛" "󰥔") :row-id "timer-overlay"
            :subtitle (str (get timer "digits") (cond paused " · paused" done " · time’s up" :else "")
                           (when (seq laps) (str " · lap " (count laps) ": " (second (last laps)))))
            :search (str (get timer "kind") " timer") :hint "controls"
            :action {:prompt label :items (vec items)}}
           (when lap? {:alt-hint "record lap" :alt-action {:focus :lap :id id}}))))

(defn active [status]
  (let [timer (get status "timer")]
    (into (if timer [(overlay-row timer)] [])
          (map (fn [[unit label seconds]]
                 {:label label :row-id unit :hint "cancel"
                  :icon (if (s/starts-with? unit "launcher-sleep-") "󰒲" "󰥔")
                  :subtitle (str "Enter to cancel · in " (quot seconds 3600) "h "
                                 (mod (quot seconds 60) 60) "m " (mod seconds 60) "s")
                  :action {:focus :cancel :unit unit}})
               (get status "scheduled" [])))))

(defn live []
  (try (active (host {:focus :status})) (catch _ _ [])))

(defn status-command []
  [(str (ec.sys/env "CLONCHER_ROOT") "/enchant/host/timer") (ec.data.json/encode {:focus :status})])

(defn live-with [io]
  (try (active (ec.data.json/decode ((:run io) (status-command)))) (catch _ [])))

(defn rows []
  [{:label "Countdown" :icon "󰥔" :subtitle "on-screen timer" :action {:focus :countdown}}
         {:label "Stopwatch" :icon "󰔛" :subtitle "on-screen elapsed time" :action {:focus :stopwatch}}])

(defn schedule-args [kind seconds message uuid]
  (let [sleep (= kind :sleep) blank (s/blank? message)]
    (into ["--user" "--collect" "--quiet" "--expand-environment=no"
           (str "--unit=launcher-" (if sleep "sleep" "reminder") "-" uuid)
           (str "--description=" (cond sleep "Lock & Suspend" blank "Timer" :else (str "Reminder: " message)))
           (str "--on-active=" seconds "s") "--timer-property=AccuracySec=1s" "--"]
          (if sleep ["noctalia" "msg" "session" "lock-and-suspend"]
            ["notify-send" "--urgency=critical" "--expire-time=0" "--" (if blank "Timer" "Reminder")
             (if blank "Time’s up!" (-> message (s/replace "&" "&amp;")
                                       (s/replace "<" "&lt;") (s/replace ">" "&gt;")))]))))

(defn- seconds-from-now [input]
  (let [[h m sec] (mapv parse-long (s/split (command "date" ["+%H:%M:%S"]) #":"))]
    (duration input (+ (* h 3600) (* m 60) sec))))

(defn- start [kind]
  (when-let [message (if (= kind :remind) (window/ask "Remind me: message (optional; blank = timer)") "")]
    (loop [prompt (str (if (= kind :countdown) "Countdown duration" "When") " (5m, 1h 30m, 13:30; number = minutes)")]
      (when-let [input (window/ask prompt)]
        (when-not (s/blank? input)
          (if-let [seconds (seconds-from-now input)]
            (if (= kind :countdown)
              (when-let [label (window/ask "Countdown label (optional)")]
                (host {:focus kind :label label :seconds (seconds-from-now input)}))
              (do (command "systemd-run" (schedule-args kind seconds message (command "cat" ["/proc/sys/kernel/random/uuid"])))
                  (command "notify-send" ["--" "Timers" (str "Scheduled: " input)])))
            (recur "Use a duration up to 365d, or a time like 13:30")))))))

(defn execute [action]
  (let [op (:focus action) unit (:unit action)]
    (cond
      (contains? #{:countdown :remind :sleep} op) (start op)
      (= op :cancel)
      (when (re-matches #"launcher-(?:reminder|sleep)-[a-zA-Z0-9-]+\.timer" unit)
        (command "systemctl" ["--user" "stop" unit (s/replace unit ".timer" ".service")])
        (command "notify-send" ["--" "Timers" "Timer cancelled"]))
      (contains? #{:stopwatch :pause :resume :lap :restart :close :stop} op)
      (host {:focus op :id (:id action)})
      :else (throw "Unknown timer action"))))
