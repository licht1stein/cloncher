(ns window (:require [catalog :as c] [clojure.string :as s] [guards :as guards]))

;; The native entry installs a local picker. The legacy GTK entry exchanges
;; display fields and row indices with its parent instead.
(def connected? (= "1" (ec.sys/env "CLONCHER_WINDOW")))
(def picker (atom nil))

(defn valid-choice? [choice size]
  (and (vector? choice) (contains? #{3 4} (count choice))
       (let [[op query alt parent] choice]
         (and (string? query) (contains? #{true false} alt)
              (if (integer? op)
                (and (= 3 (count choice)) (guards/selectable? op size))
                (and (contains? #{"query" "prefix"} op) (not alt)
                     (or (nil? parent)
                         (and (vector? parent) (= 2 (count parent))
                              (string? (first parent)) (integer? (second parent))
                              (>= (second parent) 0)))))))))

(defn exchange [message]
  (println (ec.data.json/encode message))
  (let [line (ec.io/read-stdin-line)]
    (c/check line "Window disconnected")
    (ec.data.json/decode line)))

(defn request [message]
  (if-let [handle @picker] (handle message) (exchange message)))

(defn hide []
  (when connected? (request ["hide"])))

(defn ask [prompt]
  (if connected?
    (when-let [text (request ["input" prompt])] (s/trim text))
    (let [[text code] (ec.sys/cmd (ec.sys/env "CLONCHER_PICK") [prompt "input"])]
      (when (zero? code) (s/trim text)))))

(defn standalone [prompt labels visible]
  ;; Custom picker contract: one label per line, original index on stdout.
  (spit (ec.sys/env "CLONCHER_ROWS") (str (s/join "\n" labels) "\n"))
  (let [args ["-c" "exec \"$CLONCHER_PICK\" \"$@\" <\"$CLONCHER_ROWS\"" "pick" prompt]
        [out code] (ec.sys/cmd "sh" (if visible (conj args (str visible)) args))
        response (s/trim out)]
    (when-not (= 1 code)
      (c/check (zero? code) "Picker failed")
      (if (and visible (some #(s/starts-with? response %) ["/" "@" "="]))
        ["prefix" response false]
        [(parse-long response) "" false]))))

(defn detail [r]
  [(str (:icon r)) (str (:label r)) (str (or (:subtitle r) (:path r) (:source r)))
   (str (:hint r)) (str (:alt-hint r)) (or (:section r) 0) (boolean (:app? r))])

(defn message [view rows visible nested?]
  ["pick" (:prompt view) visible (mapv c/display rows)
                (mapv (fn [r] (str (:search r) " " (:hint r) " " (:path r))) rows)
                (or (:query view) "") (or (:selected view) 0) nested?
                (mapv detail rows)
                (mapv (fn [r] (str (:shortcut r))) rows)
                (mapv :preview rows)
                (name (or (:mode view) (:id view) :menu))
                (mapv (fn [r] (or (:edit r) (get-in r [:action :edit])
                                  (when-let [cmd (get-in r [:action :command])] (str ">" cmd)))) rows)
                (or (:error view) "")
                (mapv (fn [r] [(boolean (:window r)) (boolean (:live r))
                               (or (:order r) 0) (or (:uses r) 0) (:network r)]) rows)])

(defn pick [view rows visible nested?]
  (if connected?
    (request (message view rows visible nested?))
    (standalone (:prompt view) (mapv c/display rows) visible)))
