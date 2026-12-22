(ns catalog (:require [clojure.string :as s] [matching :as matching]))

(defn check [ok message]
  (when-not ok (throw (ex-info message {}))))

(defn parse-config [text]
  ;; The Enchant reader consumes one form. Wrap the input so that a second
  ;; top-level value is visible rather than silently ignored.
  (let [forms (read-string (str "[\n" text "\n]"))
        config (first forms) menus (:menus config)]
    (check (and (= 1 (count forms)) (map? config) (map? menus) (:main menus))
           "Expected one configuration map with :menus and :main")
    (let [settings (get config :file-search {})
          exclude (get settings :exclude [])]
      (check (and (map? settings) (vector? exclude) (every? string? exclude)
                  (contains? #{true false} (get settings :hidden-folders false)))
             "Invalid :file-search settings"))
    (doseq [[key menu] menus]
      (check (and (keyword? key) (vector? (:items menu))) (str "Invalid menu " key))
      (doseq [row (:items menu)]
        (check (and (map? row) (or (:provider row) (:list row)
                                  (and (string? (:label row)) (map? (:action row)))))
               (str "Invalid row in " key))
        (when-let [dest (get-in row [:action :menu])]
          (check (contains? menus dest) (str "Unknown menu " dest " from " key)))
        (when-let [id (:list row)]
          (check (get-in config [:lists id]) (str "Missing list " id)))))
    config))

(defn load-config [path] (parse-config (slurp path)))

(defn resolve-menu [config target]
  (let [normal (s/replace-first (or target "main") #"^:" "")
        id (some (fn [k] (when (= (str ":" normal) (str k)) k))
                 (keys (:menus config)))]
    (check id (str "Unknown menu " target))
    id))

(defn menu [config id]
  (let [m (get-in config [:menus id])]
    (check m (str "Unknown menu " id))
    (assoc m :id id :prompt (or (:prompt m) (name id)))))

(defn searchable [config]
  ;; Search static actions without executing any provider or list command.
  (vec (mapcat (fn [[id m]]
                 (when (not= false (:searchable? m))
                   (map (fn [r] (assoc r :source (or (:prompt m) (name id))))
                        (filter (fn [r] (and (:action r) (not (:root-only? r)))) (:items m)))))
               (:menus config))))

(defn search [rows query]
  ;; The CLI searches only static actions, with no picker page limit.
  (if (s/blank? query) rows
    (let [index (mapv #(matching/prepare (ec.str/join " " [(:label %) (:subtitle %) (:source %)
                                                           (:search %) (:hint %)])) rows)
          details (mapv #(vector nil (:label %)) rows)
          fixed (mapv :shortcut rows)]
      (mapv #(nth rows %) (matching/rank index query details fixed nil [])))))

(defn display [r]
  (let [detail (or (:subtitle r) (:source r) (:hint r))]
    (-> (str (:label r) (when detail (str "   ·   " detail)))
        (ec.str/replace "\n" " ") (ec.str/replace "\r" " "))))
