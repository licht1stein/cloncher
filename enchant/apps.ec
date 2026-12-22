(ns apps (:require [providers :as providers] [clojure.string :as s] [guards :as guards]))

(def home (ec.sys/env "HOME"))
(def directory
  (let [base (ec.sys/env "XDG_CACHE_HOME")]
    (str (if (and base (s/starts-with? base "/")) base (str home "/.cache")) "/cloncher-ec")))

(defn read-cache [file]
  (try (ec.data.json/decode (slurp (str directory "/" file)))
       (catch _ nil)))

(defn save [file data]
  ;; A failed cache write must never make the user repeat a successful action.
  (try
    (ec.io.files/mkdir-p directory)
    (let [path (str directory "/" file)
          [tmp code] (ec.sys/cmd "mktemp" ["--" (str path ".XXXXXX")])]
      (when (zero? code)
        (let [tmp (s/trim tmp)]
          (try (spit tmp (ec.data.json/encode data))
               (ec.io.files/rename tmp path)
               (finally (when (ec.io.files/exists? tmp) (ec.io.files/delete tmp)))))))
    (catch _ nil)))

(defn remember [row]
  (when (:app? row)
    (let [counts (read-cache "usage.json") id (:row-id row)
          prior (if (map? counts) counts {}) n (get prior id)]
      (save "usage.json" (assoc prior id (inc (if (integer? n) n 0)))))))

(defn ranked [rows counts]
  (vec (sort-by (fn [r] (- 0 (:uses r)))
                (map (fn [r]
                       (let [n (get counts (:row-id r))]
                         (assoc r :uses (if (integer? n) (min 30 (max 0 n)) 0)))) rows))))

(defn signature [paths]
  (try
    (when (seq paths)
      (let [[out code] (ec.sys/cmd "stat" (into ["-L" "--printf=%i %s %y\\n" "--"] paths))]
        (when (zero? code) [(ec.sys/env "XDG_CURRENT_DESKTOP") paths out])))
    (catch _ nil)))

(defn restore [data stamp now]
  (try
    (when (and stamp (= stamp (get data "stamp")) (integer? (get data "time"))
               (guards/fresh? (get data "time") now 60) (vector? (get data "rows")))
      (let [paths (set (second stamp))]
        (mapv (fn [[path label icon search]]
                (when-not (and (contains? paths path) (every? string? [label icon search]))
                  (throw "Stale application catalog"))
                {:label label :icon icon :search search :app? true
                 :row-id (str "app:" (last (ec.str/split path "/")))
                 :action {:argv ["gio" "launch" path]}})
              (get data "rows"))))
    (catch _ nil)))

(defn icon-path [icon]
  (str directory "/icons/" (-> (str icon) (ec.str/replace "%" "%25") (ec.str/replace "/" "%2F")) ".json"))

(defn- refresh-icons [rows]
  ;; A new desktop entry changes the catalog signature immediately, even
  ;; inside the TTL. Resolve missing assets together, not per keystroke.
  (when (and (= "1" (ec.sys/env "CLONCHER_WINDOW")) (ec.sys/env "CLONCHER_ROOT"))
    (try
      (let [missing (filterv (fn [icon]
                               (and (seq icon)
                                    (not (ec.io.files/file? (icon-path icon)))))
                             (distinct (mapv :icon rows)))]
        (when (seq missing)
          (ec.sys/cmd (str (ec.sys/env "CLONCHER_ROOT") "/enchant/build-icons") missing)))
      (catch _ nil))))

(defn load-rows []
  (let [paths (providers/app-paths providers/desktop home)
        stamp (signature paths) now (ec.core.time/system-time :second)
        data (read-cache "apps.json")
        cached (restore data stamp now)
        window? (= "1" (ec.sys/env "CLONCHER_WINDOW"))
        refresh? (and window? (or (not cached) (not (get data "icons"))))
        rows (or cached (providers/app-rows providers/desktop paths))]
    (when refresh? (refresh-icons rows))
    (when (and stamp (or refresh? (not cached)))
      (save "apps.json"
            {"stamp" stamp "time" now "icons" window?
             "rows" (mapv (fn [r] [(last (get-in r [:action :argv])) (:label r) (:icon r) (:search r)]) rows)}))
    (ranked rows (read-cache "usage.json"))))
