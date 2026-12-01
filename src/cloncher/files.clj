(ns cloncher.files
  "Freshness-ranked file snapshots. Enumeration and matching run off the UI thread."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [cloncher.persistence :as disk]
            [cloncher.process :as p]
            [cloncher.search :as search]))

;; fd --exclude globs, gitignore syntax: a trailing slash matches directories only,
;; a slash elsewhere anchors the pattern to the search root.
(def ^:private file-exclusions
  [;; Version control
   ".git/" ".hg/" ".svn/" ".bzr/" "_darcs/" ".jj/" ".pijul/"
   ;; JavaScript and TypeScript
   "node_modules/" "bower_components/" "jspm_packages/" ".next/" ".nuxt/" ".svelte-kit/"
   ".parcel-cache/" ".turbo/" ".vercel/" ".netlify/" ".angular/" ".docusaurus/" ".expo/"
   ".pnpm-store/" ".yarn/cache/" ".yarn/unplugged/" ".npm/" ".bun/install/cache/"
   ;; Python
   "__pycache__/" ".venv/" "venv/" ".tox/" ".nox/" ".mypy_cache/" ".pytest_cache/"
   ".ruff_cache/" ".hypothesis/" ".ipynb_checkpoints/" "__pypackages__/" "*.egg-info/"
   ".eggs/" "site-packages/" ".pixi/" "kernel-venv/"
   ;; JVM and Clojure
   "target/" ".gradle/" ".m2/" ".ivy2/" ".sbt/" ".bsp/" ".metals/" ".bloop/"
   ".cpcache/" ".shadow-cljs/" ".clj-kondo/.cache/" ".lsp/.cache/" ".jolt/"
   ;; Rust, Go, Elixir, Haskell, Swift, Dart, Zig
   ".cargo/registry/" ".cargo/git/" ".rustup/" "go/pkg/mod/" "_build/" ".elixir_ls/"
   "dist-newstyle/" ".stack-work/" ".cabal/packages/" ".build/" "DerivedData/" "Pods/"
   ".dart_tool/" ".pub-cache/" ".zig-cache/" "zig-cache/" "zig-out/"
   ;; Build output and tool state
   "build/" "dist/" "CMakeFiles/" ".terraform/" ".terragrunt-cache/" ".direnv/" ".devenv/"
   ;; Caches, browser and Electron profiles
   ".cache/" "Cache/" "CacheStorage/" "Code Cache/" "GPUCache/" "ShaderCache/"
   "GrShaderCache/" "DawnCache/" "Crashpad/" "Service Worker/" "IndexedDB/"
   ".config/Notion/Partitions/" ".zoom/"
   ;; Trash, secrets, and large application data
   ".Trash/" ".Trash-*/" ".local/share/Trash/" ".password-store/" ".gnupg/" ".ssh/"
   ".local/share/containers/" ".local/share/opencode/" ".local/share/pnpm/"
   ".local/share/Steam/" ".local/share/uv/" ".local/share/postgres/" ".local/share/umu/"
   ".local/share/lutris/" ".local/share/flatpak/" ".var/app/"])

(def default-settings
  "`:file-search` in the config. Hidden folders are left out of the home index
  unless `:hidden-folders` is true; project file search always includes them.
  `:exclude` adds fd globs to the built-in list."
  {:hidden-folders false :exclude []})

(defn- exclusions [settings personal?]
  (let [{:keys [hidden-folders exclude]} (merge default-settings settings)]
    (cond-> (into file-exclusions exclude)
      (and personal? (not hidden-folders)) (conj ".*/"))))

(def ^:private maximum 80)
(def ^:private lifetime-ms (* 5 60 1000))
(def ^:private personal-prefixes ["Downloads/" "Videos/" "Screenshots/"])
(defonce ^:private indexes (atom {}))

(defn- relative-path [path]
  (when (and (not (str/blank? path))
             (not (str/starts-with? path "/"))
             (not= path "..")
             (not (str/starts-with? path "../"))
             (not (str/includes? path "/../"))
             (not (str/ends-with? path "/..")))
    (if (str/starts-with? path "./") (subs path 2) path)))

(defn- folded [^String s]
  (let [lower (str/lower-case s)]
    (if (= s lower) s lower)))

(def ^:private hidden-bit 1)
(def ^:private preferred-bit 2)

(defn parse-snapshot
  "Read `mtime<TAB>path<NUL>` records into a column index. Strings dominate its
  size, so each directory is stored once and a file keeps its name and a directory
  number: the joined paths are several times larger."
  [^String text]
  (let [length (count text)
        delimiter (int \tab)
        capacity (loop [from 0 n 0]
                   (let [i (.indexOf text 0 from)]
                     (if (neg? i) (inc n) (recur (inc i) (inc n)))))
        dir-ids (int-array capacity)
        names (object-array capacity)
        folded-names (object-array capacity)
        modified (long-array capacity)
        flags (byte-array capacity)]
    (loop [start 0 tab (.indexOf text delimiter 0) n 0
           dirs (transient []) dir-index (transient {}) dir-flags (transient [])
           last-dir nil last-id -1]
      (if (and (< start length) (not (neg? tab)))
        (let [separator (.indexOf text 0 start)
              end (if (neg? separator) length separator)
              path (when (<= start tab (dec end)) (relative-path (subs text (inc tab) end)))
              next-tab (if (< tab end) (.indexOf text delimiter (inc end)) tab)]
          (if-not path
            (recur (inc end) next-tab n dirs dir-index dir-flags last-dir last-id)
            (let [split (.lastIndexOf ^String path (int \/))
                  dir (if (neg? split) "" (subs path 0 split))
                  name (subs path (inc split))
                  known (cond (= dir last-dir) last-id
                              :else (get dir-index dir))
                  id (or known (count dirs))
                  dirs (if known dirs (conj! dirs dir))
                  dir-index (if known dir-index (assoc! dir-index dir id))
                  dir-flags (if known dir-flags
                                (conj! dir-flags
                                       (cond-> 0
                                         (or (str/starts-with? dir ".") (str/includes? dir "/.")) (bit-or hidden-bit)
                                         (some #(str/starts-with? (str dir "/") %) personal-prefixes) (bit-or preferred-bit))))
                  entry-flags (cond-> (nth dir-flags id)
                                (str/starts-with? name ".") (bit-or hidden-bit))]
              (aset dir-ids n (int id))
              (aset names n name)
              (aset folded-names n (folded name))
              (aset modified n (long (or (parse-long (subs text start tab)) 0)))
              (aset flags n (byte entry-flags))
              (recur (inc end) next-tab (inc n) dirs dir-index dir-flags dir id))))
        (let [dirs (persistent! dirs)]
          {:count n :dir-ids dir-ids :names names :folded-names folded-names
           :modified modified :flags flags
           :dirs (object-array dirs) :folded-dirs (object-array (map folded dirs))})))))

(defn- enumerate [root excluded target]
  (let [argv (into ["timeout" "90" "fd" "--hidden" "--type" "f" "--type" "l"
                    "--threads" "2" "--color" "never" "--base-directory" root]
                   (concat (mapcat #(vector "--exclude" %) excluded)
                           ["--exec-batch" "stat" "--printf=%Y\\t%n\\0" "--" "{}"]))
        options (if target {:out (str target) :continue true} {:continue true})
        {:keys [exit out err]} (apply p/sh options argv)]
    (when-not (zero? exit)
      (throw (ex-info (str "Could not index files: " (str/trim err)) {:root root})))
    (if target (slurp (str target)) out)))

(defn- refresh-home [root excluded snapshot]
  (let [parent (fs/parent snapshot)]
    (fs/create-dirs parent)
    (let [tmp (fs/create-temp-file {:dir parent :prefix ".files-"})]
      (try
        (fs/set-posix-file-permissions tmp "rw-------")
        (let [index (parse-snapshot (enumerate root excluded tmp))]
          (fs/move tmp snapshot {:atomic-move true :replace-existing true})
          ;; Snapshots of earlier settings or formats are never read again.
          (doseq [old (fs/glob parent "cloncher-files-v*.nul")
                  :when (not= (str (fs/file-name old)) (str (fs/file-name snapshot)))]
            (fs/delete-if-exists old))
          index)
        (finally (fs/delete-if-exists tmp))))))

(defn- stale? [time]
  (>= (- (System/currentTimeMillis) time) lifetime-ms))

(defn- file-time [path]
  (if (fs/regular-file? path)
    (.toMillis (fs/last-modified-time path))
    0))

(defn- joined [^String dir ^String name]
  (if (zero? (count dir)) name (str dir "/" name)))

(defn- text-index
  "Index of `ch` at or after `from` in `dir/name` (just `name` when `dir` is
  empty), without building the joined string."
  [^String dir ^String name ch from]
  (let [d (count dir)]
    (if (zero? d)
      (.indexOf name (int ch) (int from))
      (let [i (if (< from d) (.indexOf dir (int ch) (int from)) -1)]
        (cond
          (<= 0 i) i
          (and (<= from d) (= ch \/)) d
          :else (let [j (.indexOf name (int ch) (int (max 0 (- from d 1))))]
                  (if (neg? j) -1 (+ j d 1))))))))

(defn- fuzzy-from
  "Greedy subsequence match of `term` over `dir/name`, resumed at term character
  `i` and text position `from`: minus the span it covers, or nil."
  [term i from first-hit dir name]
  (loop [from from i i first-hit first-hit]
    (if (= i (count term))
      (- 0 (- from first-hit))
      (let [hit (text-index dir name (nth term i) from)]
        (when (<= 0 hit)
          (recur (inc hit) (inc i) (if (neg? first-hit) hit first-hit)))))))

(defn- fuzzy-position [term dir name]
  (fuzzy-from term 0 0 -1 dir name))

(defn- dir-progress
  "How far the greedy match of `term` gets inside `dir` alone: [i from first-hit].
  It is the same for every file in the directory."
  [term ^String dir]
  (loop [from 0 i 0 first-hit -1]
    (if (= i (count term))
      [i from first-hit]
      (let [hit (.indexOf dir (int (nth term i)) (int from))]
        (if (neg? hit)
          [i from first-hit]
          (recur (inc hit) (inc i) (if (neg? first-hit) hit first-hit)))))))

(defn- match-score
  "Sum of each term's fuzzy span over `dir/name`, or nil when one misses.
  `progress` holds each term's `dir-progress`: the match picks up after the directory."
  [terms progress ^String dir name]
  (loop [terms (seq terms) progress (seq progress) score 0]
    (if-let [term (first terms)]
      (let [[i from first-hit] (first progress)
            ;; An unfinished term found nothing more in the directory: resume at the slash.
            from (if (< i (count term)) (count dir) from)]
        (when-let [hit (fuzzy-from term i from first-hit dir name)]
          (recur (next terms) (next progress) (+ score hit))))
      score)))

(defn- better?
  "Whether a score starting with `prefix` can still enter the top list, whose
  last place is `worst` (nil while it has room). Building the path string costs
  more than everything before it, and most matches lose on these fields alone."
  [prefix worst]
  (or (nil? worst)
      (not (pos? (compare prefix (subvec worst 0 (count prefix)))))))

(defn- scored [dir-ids names folded-names dirs folded-dirs modified flags ^objects progress worst
               i query personal? terms dot-prefixes show-normal?]
  (let [id (aget ^ints dir-ids i)
        entry-flags (aget ^bytes flags i)
        hidden? (pos? (bit-and entry-flags hidden-bit))
        modified (aget ^longs modified i)]
    (if (empty? query)
      (when-not hidden?
        (let [preferred (if (and personal? (pos? (bit-and entry-flags preferred-bit))) -1 0)]
          (when (better? [preferred (- modified)] worst)
            [preferred (- modified) (joined (aget ^objects dirs id) (aget ^objects names i))])))
      (let [folded-dir (aget ^objects folded-dirs id)
            filename (aget ^objects folded-names i)]
        (when-let [score (match-score terms
                                      (or (aget progress id)
                                          (let [p (mapv #(dir-progress % folded-dir) terms)]
                                            (aset progress id p)
                                            p))
                                      folded-dir filename)]
          (when (or (and show-normal? (not hidden?))
                    (some #(= filename %) terms)
                    (and (seq dot-prefixes)
                         (some (fn [part] (and (str/starts-with? part ".")
                                              (some #(str/starts-with? part %) dot-prefixes)))
                               (str/split (joined folded-dir filename) #"/"))))
            (let [relevance (cond
                              (some #(= filename %) terms) 3
                              (some #(str/includes? filename %) terms) 2
                              (some #(fuzzy-position % "" filename) terms) 1
                              :else 0)
                  dir (aget ^objects dirs id)
                  name (aget ^objects names i)
                  length (+ (count name) (if (zero? (count dir)) 0 (inc (count dir))))]
              (when (better? [(- relevance) (- modified) (- score) length] worst)
                [(- relevance) (- modified) (- score) length (joined dir name)]))))))))

(defn rank [index query personal?]
  (let [query (str/trim query)
        terms (re-seq #"\S+" (str/lower-case query))
        dot-prefixes (into [] (comp (mapcat #(str/split % #"/"))
                                    (filter #(and (str/starts-with? % ".") (not= % ".."))))
                           terms)
        show-normal? (or (empty? dot-prefixes) (some #{"."} dot-prefixes))
        {n :count :keys [dir-ids names folded-names dirs folded-dirs modified flags]} index
        progress (object-array (alength ^objects dirs))]
    (loop [i 0 top (sorted-set) worst nil]
      (if (or (>= i n)
              ;; A newer keystroke cancels this search.
              (and (zero? (bit-and i 1023)) (.isInterrupted (Thread/currentThread))))
        (mapv peek top)
        (let [score (scored dir-ids names folded-names dirs folded-dirs modified flags progress worst
                            i query personal? terms dot-prefixes show-normal?)]
          (if (and score (or (nil? worst) (neg? (compare score worst))))
            (let [top (conj top score)
                  top (if (> (count top) maximum) (disj top (first (rseq top))) top)]
              (recur (inc i) top (when (= maximum (count top)) (first (rseq top)))))
            (recur (inc i) top worst)))))))

(defn- index-context [root settings]
  (let [personal? (nil? root)
        root (or root (p/getenv "HOME"))
        excluded (exclusions settings personal?)
        ;; The snapshot and recent list belong to one exclusion list: a settings
        ;; change starts a new index instead of reading files it now excludes.
        stamp (format "%08x" (bit-and (hash (str/join "\u0000" excluded)) 0xffffffff))
        snapshot (when personal? (disk/cache (str "cloncher-files-v2-" stamp ".nul")))]
    {:root root :snapshot snapshot :personal? personal? :excluded excluded :stamp stamp
     :key [::file-index root stamp]}))

(defn- index-slot [[_ root :as key]]
  (locking indexes
    (or (get @indexes key)
        (let [slot (atom {})]
          ;; An index of the same root under other settings is stale.
          (swap! indexes #(into {key slot} (take 3 (remove (fn [[[_ other]]] (= other root)) %))))
          slot))))

(defn- result-rows [root personal? paths]
  (mapv (fn [relative]
          (let [path (str (fs/path root relative))]
            {:label (str (fs/file-name path)) :icon "󰈔"
             :subtitle (str (when personal? "~/") (fs/parent relative))
             :row-id path :file path :hint "actions" :next {:kind :file :path path}}))
        paths))

(defn cached-recent
  "Return prepared rows without touching the filesystem or waiting for the index."
  ([root] (cached-recent root nil))
  ([root settings]
   (some-> (get @indexes (:key (index-context root settings))) deref :recent)))

(def ^:private recent-file "cloncher-files-recent-v2.json")

(defn- seed-recent! [slot root stamp]
  (let [{:keys [home paths] :as cached} (disk/read-json (disk/cache recent-file) nil)]
    (when (and (= home root) (= stamp (:stamp cached)) (vector? paths))
      (let [rows (search/index-rows
                   (result-rows root true (into [] (comp (filter string?) (keep relative-path))
                                                   (take maximum paths))))]
        (swap! slot #(if (contains? % :recent) % (assoc % :recent rows)))))))

(declare ensure-index!)

(defn- load-index! [slot {:keys [root snapshot personal? excluded stamp] :as context} read-snapshot?]
  (try
    (let [disk-time (when (and snapshot read-snapshot?) (file-time snapshot))
          entries (cond
                    (and disk-time (pos? disk-time)) (parse-snapshot (slurp (str snapshot)))
                    snapshot (refresh-home root excluded snapshot)
                    :else (parse-snapshot (enumerate root excluded nil)))
          paths (rank entries "" personal?)
          recent (search/index-rows (result-rows root personal? paths))
          result {:entries entries :recent recent
                  :time (if (and disk-time (pos? disk-time)) disk-time (System/currentTimeMillis))}]
      (when personal?
        (try (disk/write-json! (disk/cache recent-file) {:home root :stamp stamp :paths paths})
             (catch Exception _ nil)))
      (locking slot (reset! slot result))
      (when (stale? (:time result))
        (ensure-index! slot context))
      result)
    (catch Exception error
      (locking slot
        (swap! slot #(-> % (dissoc :job) (assoc :error error :time (System/currentTimeMillis)))))
      nil)))

(defn- ensure-index! [slot {:keys [root personal? stamp] :as context}]
  (locking slot
    (when (and personal? (not (contains? @slot :recent)))
      (seed-recent! slot root stamp))
    (let [{:keys [entries job time]} @slot]
      (when (and (nil? job) (or (nil? time) (stale? time)))
        (swap! slot assoc :job (future (load-index! slot context (nil? entries))))))
    @slot))

(defn prime!
  "Load recent files and warm the home index in a worker. `settings` is the
  config's `:file-search` map."
  ([] (prime! nil))
  ([settings]
   (let [{:keys [key] :as context} (index-context nil settings)
         slot (index-slot key)
         {:keys [job]} (ensure-index! slot context)]
     (when job @job)
     nil)))

(defn rows [root query & [settings]]
  (let [{:keys [key personal?] :as context} (index-context root settings)
        slot (index-slot key)
        {:keys [job entries recent]} (ensure-index! slot context)]
    (if (str/blank? query)
      (or recent (:recent (when job @job))
          (when-let [error (:error @slot)] (throw error)) [])
      (let [entries (or entries (:entries (when job @job)))]
        (when (nil? entries)
          (when-let [error (:error @slot)] (throw error)))
        (search/index-rows (result-rows (:root context) personal? (rank entries query personal?)))))))
