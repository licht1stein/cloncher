(ns cloncher.lists
  "Lists defined in the config: commands print items as EDN, Cloncher draws the
  rows and runs the actions. A list has items (fixed in the config, or printed
  by a `:list` command and cached), an optional `:status` command whose output
  is merged over them on every open, and named `:actions` whose argv refers to
  item fields by keyword."
  (:require [clojure.edn :as edn]
            [clojure.set]
            [clojure.string :as str]
            [cloncher.process :as p]))

(def ^:private display-keys [:label :icon :subtitle :hint :search :state :warn])
(def ^:private formats #{:edn :lines})
(def ^:private run-modes #{:wait :background :terminal})
(def ^:private notify-modes #{:output :errors :never})
(def ^:private then-modes #{:close :refresh})
(def ^:private default-ttl-s 60)
(def ^:private default-timeout-s 5)
(def ^:private status-timeout-s 2)

;; ── config ──────────────────────────────────────────────────────────────────

(defn- fail [list-name message]
  (throw (ex-info (str "List " list-name ": " message) {:list list-name})))

(defn- text? [value] (and (string? value) (not (str/blank? value))))

(defn- argv? [value keywords?]
  (and (vector? value) (text? (first value))
       (every? #(or (string? %) (and keywords? (keyword? %))) value)))

(defn- check-command [list-name what command]
  (when-not (and (map? command) (argv? (:exec command) false))
    (fail list-name (str what " needs :exec, an argv vector of strings")))
  (when-not (contains? formats (:format command :edn))
    (fail list-name (str what " :format must be :edn or :lines")))
  (doseq [key [:ttl :timeout]]
    (when-not (or (nil? (key command)) (pos-int? (key command)))
      (fail list-name (str what " " key " must be a whole number of seconds"))))
  (when-not (or (nil? (:path command)) (vector? (:path command)))
    (fail list-name (str what " :path must be a vector of keys")))
  (when-not (or (nil? (:rename command))
                (and (map? (:rename command)) (every? keyword? (mapcat identity (:rename command)))))
    (fail list-name (str what " :rename must map keywords to keywords")))
  (merge {:format :edn} command))

(defn- shape
  "Adapt a command's own EDN: `:path` selects the value with get-in, `:rename`
  renames item fields, so an existing CLI's output can feed a list as it is."
  [{:keys [path rename]} value]
  (let [value (if path (get-in value path) value)
        rename-item #(if (and rename (map? %)) (clojure.set/rename-keys % rename) %)]
    (cond
      (vector? value) (mapv rename-item value)
      (map? value) (into {} (map (fn [[k v]] [k (rename-item v)])) value)
      :else value)))

(defn- item-id [list-name item]
  (let [id (:id item)]
    (cond
      (text? id) id
      (keyword? id) (name id)
      (number? id) (str id)
      :else (fail list-name (str "item without an :id: " (pr-str item))))))

(defn- normalize-item [list-name item]
  (when-not (map? item) (fail list-name (str "item is not a map: " (pr-str item))))
  (let [id (item-id list-name item)]
    (assoc item :id id :label (or (:label item) id))))

(defn- check-action [list-name key action]
  (let [where (str "action " key)]
    (when-not (map? action) (fail list-name (str where " must be a map")))
    (when-not (argv? (:exec action) true)
      (fail list-name (str where " needs :exec, an argv vector of strings and item keywords")))
    (doseq [[option allowed] [[:run run-modes] [:notify notify-modes] [:then then-modes]]]
      (when-not (or (nil? (option action)) (contains? allowed (option action)))
        (fail list-name (str where " " option " must be one of " (str/join " " (sort allowed))))))
    (doseq [option [:label :icon :ask]]
      (when-not (or (nil? (option action)) (string? (option action)))
        (fail list-name (str where " " option " must be a string"))))
    (when (and (some #{:input} (:exec action)) (not (:ask action)))
      (fail list-name (str where " uses :input without :ask")))
    (merge {:label (str/capitalize (name key)) :run :wait :notify :errors :then :close} action)))

(defn compile-list
  "Validate list `list-name`'s config and fill in defaults. Throws on any error,
  so a broken list is reported when the config loads, not when it opens."
  [list-name spec]
  (when-not (map? spec) (fail list-name "must be a map"))
  (when-not (= 1 (count (filter #(contains? spec %) [:items :list])))
    (fail list-name "needs exactly one of :items (a vector) or :list (a command)"))
  (when (and (contains? spec :items) (not (vector? (:items spec))))
    (fail list-name ":items must be a vector of item maps"))
  (when-not (or (nil? (:item spec)) (map? (:item spec)))
    (fail list-name ":item must be a map of row defaults"))
  (when-not (and (map? (:actions spec {})))
    (fail list-name ":actions must be a map of action name to action"))
  (let [actions (into {} (map (fn [[k v]]
                                (when-not (keyword? k) (fail list-name "action names must be keywords"))
                                [k (check-action list-name k v)]))
                      (:actions spec))
        status (:status spec)]
    (doseq [key [:enter :alt]]
      (when-let [choice (key spec)]
        (when-not (or (= :actions choice) (contains? actions choice))
          (fail list-name (str key " must name an action or be :actions")))))
    (when (and status (not (or (nil? (:mark status)) (map? (:mark status)))))
      (fail list-name ":status :mark must be a map of fields"))
    (cond-> (assoc spec :name list-name :actions actions
                   :action-order (vec (keys (:actions spec))))
      (:items spec) (update :items #(mapv (partial normalize-item list-name) %))
      (:list spec) (update :list #(check-command list-name ":list" %))
      status (assoc :status (merge {:mark {:subtitle "active"}}
                                   (check-command list-name ":status" status))))))

;; ── reading command output ─────────────────────────────────────────────────

(defn- output-lines [out]
  (into [] (comp (map str/trim) (remove str/blank?) (distinct)) (str/split-lines (str out))))

(defn read-items
  "Items printed by a `:list` command: an EDN vector of maps with :id, or one id per line."
  [list-name {:keys [format] :as command} out]
  (case format
    :lines (mapv #(hash-map :id % :label %) (output-lines out))
    :edn (let [value (shape command (edn/read-string (str out)))]
           (when-not (vector? value) (fail list-name ":list must print an EDN vector of items"))
           (mapv (partial normalize-item list-name) value))))

(defn read-status
  "Fields by item id from a `:status` command: an EDN map of id to fields, or
  one id per line, each of which gets the status's `:mark` fields."
  [list-name {:keys [format mark] :as status} out]
  (case format
    :lines (into {} (map #(vector % mark)) (output-lines out))
    :edn (let [value (shape status (edn/read-string (str out)))
               ;; A vector of items with :id works as well as a map by id.
               value (if (vector? value) (into {} (map (juxt :id identity)) value) value)]
           (when-not (and (map? value) (every? map? (vals value)))
             (fail list-name ":status must print an EDN map of item id to fields"))
           (into {} (map (fn [[id fields]] [(item-id list-name {:id id}) fields])) value))))

(declare argv)

(defn- query! [{:keys [exec timeout]} default-timeout]
  (let [exec (argv exec {} nil)
        seconds (or timeout default-timeout)
        {:keys [exit out err]} (apply p/sh {:continue true :in ""} "timeout" (str seconds) exec)]
    (cond
      (= 124 exit) (throw (ex-info (str (first exec) " timed out after " seconds " s") {}))
      (not (zero? exit)) (throw (ex-info (or (not-empty (str/trim (str err)))
                                             (str (first exec) " exited with " exit)) {}))
      :else out)))

;; ── cached items ───────────────────────────────────────────────────────────

(defonce ^:private cache (atom {}))

(defn- fetch! [key {:keys [name list]}]
  (let [items (read-items name list (query! list default-timeout-s))]
    (swap! cache assoc key {:stamp (System/currentTimeMillis) :items items})
    items))

(defn- base-items
  "Fixed items, or the `:list` command's. A stale cache is returned at once and
  refreshed in the background; only the first open waits for the command."
  [{:keys [items list] :as spec}]
  (or items
      (let [key [(:name spec) list]
            {:keys [stamp items refreshing?]} (get @cache key)
            ttl-ms (* 1000 (or (:ttl list) default-ttl-s))]
        (cond
          (nil? stamp) (fetch! key spec)
          (and (>= (- (System/currentTimeMillis) stamp) ttl-ms) (not refreshing?))
          (do (swap! cache assoc-in [key :refreshing?] true)
              (future (try (fetch! key spec)
                           (catch Exception _
                             ;; Keep the old items; try again after another ttl.
                             (swap! cache update key assoc :refreshing? false
                                    :stamp (System/currentTimeMillis)))))
              items)
          :else items))))

;; ── actions ────────────────────────────────────────────────────────────────

(defn argv
  "The action's argv with each keyword replaced by that field of `item`; `:input`
  is the answer to the action's `:ask`. Values are never handed to a shell."
  [template item input]
  (mapv (fn [part]
          (if (keyword? part)
            (let [value (if (= :input part) input (get item part))]
              (cond
                (string? value) value
                (number? value) (str value)
                (keyword? value) (name value)
                :else (throw (ex-info (str "Item " (:id item) " has no " part) {}))))
            (if (str/starts-with? part "~/")
              (str (or (p/getenv "HOME") (System/getProperty "user.home")) (subs part 1))
              part)))
        template))

(defn- notify! [title body]
  (try (p/sh {:continue true} "notify-send" "-a" "Cloncher" "--" title
             (let [body (str/trim (str body))]
               (if (> (count body) 400) (str (subs body 0 400) "…") body)))
       (catch Exception _ nil)))

(defn- report! [{:keys [notify label]} item {:keys [exit out err]}]
  (let [title (str label ": " (:label item))]
    (cond
      (= :never notify) nil
      (not (zero? exit)) (notify! title (or (not-empty (str/trim (str err))) (str "Exited with " exit)))
      (and (= :output notify) (not (str/blank? out))) (notify! title out))))

(defn- run-action! [list-name {:keys [exec run label ask] :as action} item {:keys [terminal prompt]}]
  (let [input (when ask (some-> (prompt ask) str/trim not-empty))]
    (when (or (nil? ask) input)
      (let [args (argv exec item input)
            command #(apply p/sh {:continue true :in ""} (p/scoped (name list-name) args))]
        (case run
          :terminal (terminal {:exec args :title label})
          ;; Its own scope keeps the command alive past a daemon restart; only
          ;; the notification is lost then.
          :background (future (report! action item (command)))
          :wait (report! action item (command)))))))

;; ── rows ───────────────────────────────────────────────────────────────────

(defn- item-actions [{:keys [actions action-order]} item]
  (let [only (some->> (:actions item) (map keyword) set)]
    (filterv #(and (contains? actions %) (or (nil? only) (contains? only %))) action-order)))

(defn- action-row [{:keys [name actions]} key item hooks]
  (let [{:keys [label icon then] :as action} (get actions key)]
    (cond-> {:label label :icon (or icon "")
             :action #(run-action! name action item hooks)}
      (= :refresh then) (assoc :refresh :parent))))

(defn- bind [spec key item available hooks]
  (cond
    (= :actions key)
    {:action {:prompt (:label item) :items (mapv #(action-row spec % item hooks) available)}
     :hint "actions"}
    (some #{key} available)
    (let [{:keys [label then] :as action} (get-in spec [:actions key])]
      (cond-> {:action #(run-action! (:name spec) action item hooks) :hint (str/lower-case label)}
        (= :refresh then) (assoc :refresh :current)))))

(defn- row [spec item hooks]
  (let [available (item-actions spec item)
        enter (or (:enter spec) (case (count available) 0 nil 1 (first available) :actions))
        enter (if (or (= :actions enter) (some #{enter} available))
                enter
                (when (seq available) :actions))
        primary (when enter (bind spec enter item available hooks))
        alt (when-let [key (:alt spec)]
              (when (not= key enter) (bind spec key item available hooks)))]
    (cond-> (merge (select-keys item display-keys)
                   {:row-id (str "list:" (name (:name spec)) ":" (:id item))}
                   ;; A row shows its label but is also found by its id.
                   (when (not= (:id item) (:label item))
                     {:search (str/join " " (remove str/blank? [(:search item) (:id item)]))}))
      primary (merge primary)
      alt (assoc :alt-action (:action alt) :alt-hint (:hint alt)))))

(defn- failure-row [spec what error]
  {:label (str (or (get-in spec [:item :label]) (name (:name spec))) ": " what " failed")
   :subtitle (or (ex-message error) (str error)) :icon "󰀦" :warn true :volatile true ::failed true})

(defn rows
  "The rows of list `spec` (from `compile-list`). `hooks` gives the launcher
  pieces an action may need: `:terminal` opens argv in a terminal, `:prompt`
  asks for a line of text. A failing command becomes a warning row."
  [spec hooks]
  (let [items (try (base-items spec)
                   (catch Exception error [(failure-row spec "list" error)]))
        status (when-let [status (:status spec)]
                 (try (read-status (:name spec) status (query! status status-timeout-s))
                      (catch Exception error {::failure (failure-row spec "status" error)})))
        defaults (dissoc (:item spec) :id)]
    (into (mapv (fn [item]
                  (if (::failed item)
                    (dissoc item ::failed)
                    (row spec (merge defaults item (get status (:id item))) hooks)))
                items)
          (keep identity [(some-> (get status ::failure) (dissoc ::failed))]))))
