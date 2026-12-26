(ns display (:require [clojure.string :as s] [launcher :as launcher] [window :as window]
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

(defn- preview-event [state path replies]
  ;; A preceding selection (or the opening live batch) can still own the
  ;; single probe slot. Discard its reply and request the current path again.
  (let [data (when (= 1 (count replies))
               (try (ec.data.json/decode (first replies)) (catch _ nil)))]
    (cond
      (= path (first data)) (assoc state :sample data :line 0)
      (and (not data) (<= (count replies) 1))
      (assoc state :sample [path "Preview unavailable" [] []] :line 0)
      :else state)))

(defn- preview-command [path]
  (let [root (ec.sys/env "CLONCHER_ROOT")]
    (if (s/starts-with? path "clipboard:")
      (let [id (subs path 10)
            installed (str root "/clipboard")
            local (str root "/target/enchant/clipboard")]
        (cond (ec.io.files/file? installed) [installed "preview" id]
              (ec.io.files/file? local) [local "preview" id]
              :else ["ec" "run" "-I" (str root "/enchant") (str root "/enchant/clipboard_main.ec") "preview" id]))
      (let [installed (str root "/file-sample")
            local (str root "/target/enchant/file-sample")]
        (cond (ec.io.files/file? installed) [installed path]
              (ec.io.files/file? local) [local path]
              :else ["ec" "run" "-I" (str root "/enchant") (str root "/enchant/file_sample.ec") path])))))

(defn- show-menu [msg]
  (let [opening (= "opening" (get msg 11))
        commands (when opening (launcher/status-commands))]
    (loop [state (picker/start (if opening (assoc msg 11 "initial") (ready msg)))]
      (if (contains? state :reply)
        (do (when (= "input" (first msg)) (window/exchange ["hide"]))
            (:reply state))
        (let [path (scene/preview-path state)
              loading (and path (not= path (first (:sample state))))
              frame (scene/frame state)
              idle (and (nil? (:jump state)) (empty? (:query state)))
              event (window/exchange
                      (cond opening (conj frame 0 idle commands)
                            loading (conj frame 0 true [(preview-command path)])
                            :else frame))]
          (cond
            (nil? event) nil
            (and loading (= "Status" (first event)))
            (recur (preview-event state path (second event)))
            (and opening idle (= "Status" (first event)))
            ["status" (second event) (or (picker/source state) 0)]
            :else
            (let [next (picker/step state event)]
              ;; Echo the first edit before synchronous desktop discovery.
              ;; The adapter acknowledges this frame without accepting a row.
              (when (and (= "initial" (:mode state)) (= "query" (get-in next [:reply 0])))
                (let [q (get-in next [:reply 1])]
                  (window/exchange (assoc (scene/frame (assoc state :query q :cursor (count (seq q))
                                                                    :pending true)) 0 "pending"))))
              (recur next))))))))

(defn handle [msg]
  (case (first msg)
    "hide" (window/exchange msg)
    "progress" (window/exchange
                 (assoc (scene/frame (assoc (picker/start (second msg)) :progress (nth msg 2)))
                        0 "progress"))
    (show-menu msg)))

(defn run [args]
  (reset! window/picker handle)
  (launcher/dispatch args))
