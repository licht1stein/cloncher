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

(def transport (atom nil))
(defn pipe [message]
  (println (ec.data.json/encode message))
  (let [line (ec.io/read-stdin-line)]
    (c/check line "Window disconnected")
    (ec.data.json/decode line)))

(defn exchange [message]
  ((or @transport pipe) message))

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

;; Project whole columns with the collection primitives. This avoids
;; evaluating seven separate field expressions inside every row callback.
(defn- details [rows]
  (mapv vector
        (mapv str (mapv :icon rows))
        (mapv str (mapv :label rows))
        (mapv #(str (or (:subtitle %) (:path %) (:source %))) rows)
        (mapv str (mapv :hint rows))
        (mapv str (mapv :alt-hint rows))
        (mapv #(or (:section %) 0) rows)
        (mapv boolean (mapv :app? rows))))

(defn- ranking [rows]
  (mapv vector
        (mapv boolean (mapv :window rows))
        (mapv boolean (mapv :live rows))
        (mapv #(or (:order %) 0) rows)
        (mapv #(or (:uses %) 0) rows)
        (mapv :network rows)))

(defn message [view rows visible nested?]
  ["pick" (:prompt view) visible (mapv c/display rows)
                (mapv (fn [r] (str (:search r) " " (:hint r) " " (:path r))) rows)
                (or (:query view) "") (or (:selected view) 0) nested?
                (details rows)
                (mapv str (mapv :shortcut rows))
                (mapv :preview rows)
                (name (or (:mode view) (:id view) :menu))
                (mapv (fn [r] (or (:edit r) (get-in r [:action :edit])
                                  (when-let [cmd (get-in r [:action :command])] (str ">" cmd)))) rows)
                (or (:error view) "")
                (ranking rows)
                (mapv :toggle rows)])

(defn pick [view rows visible nested?]
  (if connected?
    (let [msg (message view rows visible nested?)
          choice (request msg)
          [index query alt] choice]
      (when (and @picker (integer? index) (not alt))
        (when-let [label (:progress (get rows index))]
          (request ["progress" (assoc msg 5 query 6 index) label])))
      choice)
    (standalone (:prompt view) (mapv c/display rows) visible)))
