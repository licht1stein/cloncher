(ns launcher
  (:require [actions :as actions] [apps :as catalog-apps] [browse :as browse] [catalog :as c]
            [expressions :as expressions] [focus :as focus] [lists :as lists]
            [providers :as providers] [session :as session] [window :as window]
            [guards :as guards] [clojure.string :as s]))

;; Cache only within this invocation. Returning to the parent should not rescan
;; every .desktop file. Live rows and list status are refreshed independently.
(def apps (atom nil))
(defn app-rows []
  (or @apps (reset! apps (catalog-apps/load-rows))))

(defn compat [args]
  (let [path (ec.sys/env "CLONCHER_COMPAT")]
    (c/check (and path (ec.io.files/file? path)) "This action needs installed Cloncher")
    (window/hide)
    (actions/command (into [path] args))))

(defn expand-row [config row]
  (case (:provider row)
    :focus/status (into (conj (vec (focus/rows))
                              {:icon "" :label "Key display" :subtitle "pressed keys on screen"
                               :action {:compat ["keys"]}})
                        (providers/rows :focus/status))
    :timers/active (focus/live)
    (cond (:provider row) (providers/rows (:provider row))
          (:list row) (lists/rows (assoc (get-in config [:lists (:list row)]) :name (:list row)))
          :else [row])))

(defn prepare [config view]
  (let [id (:id view) items (:items view) query (or (:query view) "")]
    (cond
      (= :expression (:mode view)) (expressions/rows query)
      (and (empty? items) (= id :apps)) (app-rows)
      (and (empty? items) (contains? #{:projects :files} id))
      (browse/rows (assoc config :root (:root view)) id query)
      :else (vec (mapcat (fn [row] (expand-row config row)) items)))))

(defn searchable-provider? [config id provider]
  (let [menu (get-in config [:menus id])]
    (and (not= false (:searchable? menu))
         (some #(= provider (:provider %)) (:items menu)))))

(defn search-provider [io provider path]
  ;; Only include configured, searchable desktop sources. Don't expand arbitrary
  ;; providers here (in particular, clipboard and mail must stay out of search).
  (try
    (mapv #(assoc % :path path) (filter :action (providers/rows-with io provider)))
    (catch _ [])))

(defn desktop-results [config]
  (let [windows? (searchable-provider? config :windows :windows/list)
        connect? (searchable-provider? config :connect :connect/status)
        wifi? (and (searchable-provider? config :wifi :wifi/networks)
                   (or connect? (some #(= :wifi (get-in % [:action :menu])) (get-in config [:menus :main :items]))))
        io (providers/snapshot (concat (when windows? [providers/windows-command])
                                       (when connect? providers/connect-commands)
                                       (when wifi? providers/wifi-commands)))]
    (vec (concat (when windows? (search-provider io :windows/list "Windows"))
                 (when connect? (search-provider io :connect/status "Connect"))
                 (when wifi? (filter :network (search-provider io :wifi/networks "Connect › Wi-Fi")))))))

;; Only reuse root discovery during rapid typing and navigation. Explicit
;; submenus still read fresh data, and a refresh action invalidates both sets.
(def snapshots (atom {}))
(defn recent [key load]
  (let [prior (get @snapshots key)]
    (if (and prior (guards/fresh? (:saved prior) (ec.core.time/monotonic-time :millisecond) 2000))
      (:rows prior)
      (let [rows (load)]
        (swap! snapshots assoc key {:rows rows :saved (ec.core.time/monotonic-time :millisecond)})
        rows))))

(defn status-commands []
  (conj (providers/live-commands) (focus/status-command)))

(defn- live-rows [io]
  (mapv #(assoc % :live true) (concat (focus/live-with io) (providers/rows-with io :live))))

(defn live-results [] (live-rows (providers/snapshot (status-commands))))

(defn- install-status [replies]
  (let [batch (status-commands)
        results (when (and (vector? replies) (= (count replies) (count batch))
                           (every? string? replies))
                  (zipmap batch replies))
        rows (if results
               (live-rows (assoc providers/desktop :run
                                 (fn [argv] (or (get results argv) ((:run providers/desktop) argv)))))
               [])]
    (swap! snapshots assoc :live {:saved (ec.core.time/monotonic-time :millisecond) :rows rows})
    (count rows)))

(defn root-options [config rows query]
  (let [nested (c/searchable (update config :menus dissoc :main))
        ;; The live status batch already checked DND. When on, the live
        ;; action is itself searchable; don't offer the same toggle twice.
        focus-rows (when (searchable-provider? config :focus :focus/status)
                     (let [path (or (get-in config [:menus :focus :prompt]) "Focus")
                           timers (mapv #(assoc % :path path) (focus/rows))]
                       (if (some #(= :dnd (:status %)) rows) timers
                         (conj timers (assoc (providers/dnd-row false) :path path)))))]
    (vec (concat rows nested focus-rows
                 (when (seq query) (recent :desktop #(desktop-results config)))
                 (when (and (seq query) (get-in config [:menus :apps])) (app-rows))))))

(defn presentation [config view]
  (try
    (let [items (prepare config view)]
      (if (and (= :main (:id view)) (not (:mode view)))
        (let [live (when (get-in config [:menus :focus]) (recent :live live-results))
              rows (into (vec live) items)]
          [(root-options config rows (:query view)) (count rows) nil])
        [items nil nil]))
    (catch _ e [[] nil (or (ex-message e) "Could not load items")])))

(defn update-view [state view]
  (session/step state {:event :view :view view}))

(defn change-query [config state query]
  (let [view (session/current state) root (= :main (:id view))
        prefix (when (and root (seq query)) (subs query 0 1))
        destination (get {"/" :files "@" :projects} prefix)]
    (if destination
      (session/step state {:event :push :view (assoc (c/menu config destination) :query (subs query 1))})
      (let [expression? (contains? #{"=" ">" "("} prefix)]
        (update-view state (assoc (dissoc view :error) :query query :selected -1
                                  :mode (when expression? :expression)))))))

(defn execute [config action]
  (cond (:compat action) (compat (:compat action))
        (:expression action) (expressions/execute action)
        (:focus action) (focus/execute action)
        :else (actions/execute config action)))

(defn perform [config row]
  (let [action (:action row)]
    (when-not (or (:refresh row) (:compat action)) (window/hide))
    (when (:refresh row) (reset! snapshots {}))
    (execute config action)
    (catalog-apps/remember row)))

(defn activate [config state row effect!]
  (let [action (:action row) dest (:menu action)]
    (cond
      (nil? action) state
      (:edit action) (change-query config state (:edit action))
      (contains? #{:clipboard :mail-codes} dest)
      (do (effect! config {:action {:compat ["menu" (name dest)]}})
          (session/step state {:event :complete :reply 0}))
      dest (session/step state {:event :push :view (c/menu config dest)})
      (:project action)
      (let [items (browse/project-items browse/desktop (:project action) (:prompt action))]
        (session/step state {:event :push :view (assoc action :items items)}))
      (:items action) (session/step state {:event :push :view action})
      :else (do
              (effect! config row)
              (case (:refresh row)
                :parent (session/step state {:event :back})
                :current (if (= :wifi/scan (:call action))
                           (let [view (session/current state)]
                             (update-view state (assoc view :selected 0
                                                       :query (if (= :main (:id view)) "wifi" ""))))
                           state)
                (session/step state {:event :complete :reply 0}))))))

(defn choose [config state options choice effect!]
  (c/check (= :on (:status state)) "Picker session is not active")
  (c/check (window/valid-choice? choice (count options)) "Invalid picker response")
  (let [[index query alt? parent] choice]
    (if (or (= index "query") (= index "prefix"))
      (let [view (session/current state)
            save? (and (= :main (:id view)) (vector? parent)
                       (or (s/starts-with? query "/") (s/starts-with? query "@")))]
        (change-query config
                      (if save?
                        (update-view state (assoc (dissoc view :mode :error)
                                                  :query (first parent) :selected (second parent)))
                        state) query))
      (let [row (nth options index)
            target (if (and alt? (:alt-action row))
                     (assoc row :action (:alt-action row) :refresh (:alt-refresh row)) row)
            saved (assoc (dissoc (session/current state) :error) :query query :selected index)]
        (activate config (update-view state saved) target effect!)))))

(defn- finish-opening [config choice]
  ;; A fast typist can beat the probes. Overlap desktop discovery
  ;; with the outstanding batch rather than starting it again.
  (when (and (= "query" (first choice))
             (not (contains? #{"/" "@" "=" ">" "("} (first (seq (second choice))))))
    (recent :desktop #(desktop-results config))
    (install-status (window/exchange ["collect"]))))

(defn run-menu [config start]
  (loop [state (session/open (c/menu config start))
         opening (and @window/picker (= start :main) (get-in config [:menus :focus])
                      (seq (get-in config [:menus :main :items]))
                      (not-any? #(or (:provider %) (:list %)) (get-in config [:menus :main :items])))]
    (let [view (session/current state) nested? (guards/nested? (count (:stack state)))
          ;; The first page contains real, immediately selectable config rows.
          ;; Don't expand providers twice or defer validation of custom lists.
          [options visible error] (if opening [(:items view) (count (:items view)) nil]
                                    (presentation config view))
          lazy? (and visible (empty? (:query view))
                     (some #(get-in config [:menus %]) [:apps :windows :connect :wifi :focus]))
          prompt (cond opening (assoc view :mode :opening)
                       error (assoc view :error error)
                       lazy? (assoc view :mode :initial)
                       :else view)
          choice (window/pick prompt options visible nested?)]
      (cond
        (nil? choice) (if nested? (recur (session/step state {:event :back}) false) 1)
        (and opening (= "status" (first choice)))
        ;; Prepending live rows must not redirect Enter to a new action.
        (let [offset (install-status (second choice))]
          (recur (update-view state (assoc view :selected (+ offset (nth choice 2)))) false))
        :else
        (let [result (try (when opening (finish-opening config choice))
                          (choose config state options choice perform)
                          (catch _ e
                            (if window/connected?
                              (update-view state (assoc view :error (or (ex-message e) "Action failed")))
                              (throw e))))]
          (if (= :complete (:status result)) (:reply result) (recur result false)))))))

(defn main [args]
  (let [config (c/load-config (ec.sys/env "CLONCHER_CONFIG"))
        op (first args) target (second args)]
    (doseq [[_ spec] (:lists config)] (lists/validate spec))
    (case op
      "rows" (do (doseq [row (prepare config (c/menu config (c/resolve-menu config target)))]
                   (println (c/display row))) 0)
      "search" (do (doseq [r (c/search (c/searchable config) (s/join " " (rest args)))]
                     (println (c/display r))) 0)
      "note" (do (actions/note config) 0)
      "rename-workspace" (do (actions/execute config {:call :workspace/rename}) 0)
      "root" (run-menu config :main)
      "menu" (let [id (c/resolve-menu config target)]
               (if (contains? #{:clipboard :mail-codes} id)
                 (do (compat ["menu" (name id)]) 0)
                 (run-menu config id)))
      (run-menu config (c/resolve-menu config op)))))

(defn dispatch [args]
  (try (main args)
       (catch _ e (ec.sys/write-err (str "cloncher-ec: " (ex-message e) "\n")) 2)))
