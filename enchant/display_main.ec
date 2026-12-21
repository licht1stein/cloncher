(ns display-main (:require [launcher :as launcher] [window :as window]
                           [picker :as picker] [scene :as scene]))

;; No action metadata or hidden rows leave the Enchant process.
(defn- ready [msg]
  ;; After desktop discovery, fold pending plain text into the query before
  ;; ranking. Don't render and rank every obsolete intermediate prefix.
  (if (and (= "pick" (first msg)) (= "main" (get msg 11))
           (= -1 (get msg 6)) (seq (get msg 5)))
    (let [extra (window/exchange ["typeahead"])]
      (if (and (string? extra) (seq extra)) (assoc msg 5 (str (get msg 5) extra)) msg))
    msg))

(defn handle [msg]
  (if (= "hide" (first msg))
    (window/exchange msg)
    (loop [state (picker/start (ready msg))]
      (if (contains? state :reply)
        (do (when (= "input" (first msg)) (window/exchange ["hide"]))
            (:reply state))
        (let [event (window/exchange (scene/frame state))]
          (when event
            (let [next (picker/step state event)]
              ;; Echo the first edit before synchronous desktop discovery.
              ;; The adapter acknowledges this frame without accepting a row.
              (when (and (= "initial" (:mode state)) (= "query" (get-in next [:reply 0])))
                (let [q (get-in next [:reply 1])]
                  (window/exchange (assoc (scene/frame (assoc state :query q :cursor (count (seq q))
                                                                    :pending true)) 0 "pending"))))
              (recur next))))))))

(reset! window/picker handle)
(ec.sys/exit (launcher/dispatch (ec.sys/argv)))
