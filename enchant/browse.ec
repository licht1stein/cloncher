(ns browse (:require [providers :as providers] [clojure.string :as s] [guards :as guards]))

;; Keep discovery separate from activation. A project menu can be built without
;; enumerating its files; the Find file view supplies :root on demand.
(defn- item [label shortcut argv]
  {:label label :shortcut shortcut :action {:argv argv}})

(defn- elisp [form]
  ["emacsclient" "--no-wait" "--reuse-frame" "--alternate-editor=false" "--eval" form])

(defn- script [io file]
  (let [env (:env io)]
    (str (or (env "CLONCHER_DOTFILES") (str (env "HOME") "/dotfiles")) "/bin/menu/" file)))

(defn- record-bin [io]
  (let [env (:env io)
        root (env "CLONCHER_ROOT")
        installed (when (and (string? root) (not (s/blank? root))) (str root "/record"))
        local (when (and (string? root) (not (s/blank? root))) (str root "/target/enchant/record"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          :else (script io "wf_recorder.clj"))))

(defn- file-actions [io path parent]
  ;; Only the selected file needs a MIME probe. Paths are positional arguments.
  (let [open ["sh" "-c" (str "case $(file --brief --mime-type -- \"$1\") in "
                             "text/*|application/json|application/xml|application/x-empty|inode/x-empty) "
                             "exec emacsclient --no-wait --reuse-frame --alternate-editor=false -- \"$1\";; "
                             "*) exec xdg-open \"$1\";; esac") "open" path]
        reveal (elisp (str "(progn (dired " (pr-str parent) ") (dired-goto-file "
                           (pr-str path) ") (recenter))"))
        base [(item "Open" "o" open)
              (item "Reveal in Dired" "r" reveal)
              (item "Copy path" "c" ["wl-copy" "--" path])]]
    (if (re-find #"(?i)\.(m4a|mp3|mp4|mkv|mov|webm|wav|flac|ogg|opus|aac|avi)$" path)
      (conj base (item "Transcribe" nil [(record-bin io) "transcribe" "--file" path]))
      base)))

(defn- file-row [io root personal? relative]
  (let [cut (s/last-index-of relative "/")
        dir (if cut (subs relative 0 cut) "")
        label (if cut (subs relative (inc cut)) relative)
        prefix (if (= root "/") "" root)
        path (str prefix "/" relative)
        actions (file-actions io path (if cut (str prefix "/" dir) root))]
    {:label label :hint "actions" :subtitle (str (if personal? "~/" "") dir)
     :row-id path :preview path :action {:prompt label :items actions}
     :alt-hint "Reveal in Dired" :alt-action (:action (second actions))}))

(defn- entry [[_ time path filename]]
  (when-not (or (s/starts-with? path "/")
                (and (s/includes? path "..") (re-find #"(^|/)\.\.(/|$)" path)))
    ;; Tuple order lets the native sort handle mtime and path without callbacks.
    [(- 0 (parse-long time)) path (s/lower-case path) (s/lower-case filename)
     (or (s/starts-with? path ".") (s/includes? path "/."))]))

(defn parse-snapshot [out]
  (vec (sort (keep entry (re-seq #"(?:^|\x00)([0-9]+)\t(?:\./)?((?:[^\x00]*/)?([^/\x00]+))" out)))))

(defn- terms [query]
  (mapv (fn [t] [t (vec (seq t))]) (re-seq #"\S+" (s/lower-case query))))

(defn- width [text [token chars]]
  ;; Preserve the first greedy match, even when a later literal is shorter.
  ;; A suffix too short to hold the remaining characters cannot match.
  (let [n (count chars)]
    (if (= n 1) (when (s/includes? text token) 1)
      (when-let [start (s/index-of text (first chars))]
        (loop [offset (+ start (count (first chars))) i 1]
          (cond
            (= i n) (- offset start)
            (> (- n i) (- (count text) offset)) nil
            :else (let [ch (nth chars i)]
                    (when-let [at (s/index-of (subs text offset) ch)]
                      (recur (+ offset at (count ch)) (inc i))))))))))

(defn- score [terms dots normal? [mtime path text filename hidden?]]
  (when (or (and normal? (not hidden?))
            (some #(= filename (first %)) terms)
            (and (seq dots)
                 (some (fn [part] (some #(s/starts-with? part %) dots)) (s/split text "/"))))
    (loop [i 0 total 0 relevance 0]
      (if (< i (count terms))
        (let [[token chars :as part] (nth terms i)]
          (when-let [distance (width text part)]
            (recur (inc i) (+ total distance)
                   (min relevance (cond (= filename token) -3
                                        (s/includes? filename token) -2
                                        (and (> (count chars) 1) (width filename part)) -1
                                        :else 0)))))
        [relevance mtime total (count text) path]))))

(defn- recent [index personal?]
  (let [visible (remove #(nth % 4) index)
        preferred (when personal?
                    (filter (fn [e]
                              (let [path (second e)]
                                (or (s/starts-with? path "Downloads/")
                                    (s/starts-with? path "Videos/")
                                    (s/starts-with? path "Screenshots/")))) visible))]
    (mapv second (take 80 (distinct (concat (take 80 preferred) (take 80 visible)))))))

(defn- candidates [index tokens worst]
  ;; The index is newest first. After filling a page, older entries can
  ;; only displace a result by matching the filename in a stronger tier.
  ;; Keep timestamp ties: span, length and path can still break them.
  (let [[tier cutoff] worst
        names (set (map first tokens))
        ends (mapv #(last (second %)) tokens)
        suffix (first ends)]
    (cond
      (nil? worst) (filter #(s/includes? (nth % 2) suffix) index)
      (= tier -3) (take-while #(guards/newer-or-tied? (first %) cutoff) index)
      (= tier -2) (filter #(or (guards/newer-or-tied? (first %) cutoff) (contains? names (nth % 3))) index)
      (= tier -1) (filter (fn [e] (or (guards/newer-or-tied? (first e) cutoff)
                                      (some #(s/includes? (nth e 3) (first %)) tokens))) index)
      :else (filter (fn [e] (or (guards/newer-or-tied? (first e) cutoff)
                                (some (fn [[token chars :as part]]
                                        (let [name (nth e 3)]
                                          (or (s/includes? name token)
                                              (and (s/includes? name (last chars)) (width name part)))))
                                      tokens))) index))))

(defn- best [index tokens dots normal?]
  (let [evaluate #(score tokens dots normal? %)]
    (loop [offset 0 page []]
      (if (= offset (count index))
        (mapv last page)
        (let [end (min (+ offset 256) (count index))
              batch (candidates (subvec index offset end) tokens (get page 79))
              hits (keep evaluate batch)]
          (recur end (if (seq hits) (vec (take 80 (sort (into page hits)))) page)))))))

(defn rank [index query personal?]
  (let [tokens (terms query)
        dots (filter #(and (s/starts-with? % ".") (not= ".." %))
                     (mapcat #(s/split (first %) "/") tokens))
        normal? (or (empty? dots) (some #(= "." %) dots))]
    (if (empty? tokens) (recent index personal?)
      (best index tokens dots normal?))))

(defn- snapshot [io root personal? settings]
  (let [patterns (into providers/file-exclusions (get settings :exclude []))
        excluded (if (and personal? (not (:hidden-folders settings))) (conj patterns ".*/") patterns)
        args (into ["fd" "--hidden" "-tf" "-tl" "--threads" "2" "--color" "never" "--base-directory" root]
                   (mapcat #(vector "--exclude" %) excluded))
        argv (into args ["--exec-batch" "stat" "--printf=%Y\\t%n\\0" "--" "{}"])]
    (let [index (parse-snapshot ((or (:enumerate io) (:run io)) argv))]
      {:entries index :recent (recent index personal?) :queries (atom [])})))

(defn- file-results [index query personal?]
  ;; Retain paths, not actions, within this one immutable filesystem snapshot.
  ;; A narrowed query must still consider rows beyond the previous top 80.
  (if (s/blank? query) (:recent index)
    (let [history (:queries index)
          key (s/lower-case (s/trim query))]
      (or (some #(when (= key (first %)) (second %)) @history)
          (let [hits (rank (:entries index) key personal?)]
            (reset! history (into [[key hits]] (take 7 @history)))
            hits)))))

(defn- task-menu [path title key runner tasks]
  (when (seq tasks)
    (let [cmd (into ["kitty" "--directory" path] runner)]
      {:label title :shortcut key :subtitle (str (count tasks) " tasks")
       :action {:prompt title
                :items (mapv (fn [[task doc]]
                               {:label task :subtitle doc :action {:argv (conj cmd task)}}) tasks)}})))

(defn- bb-tasks [io path]
  (let [file (str path "/bb.edn")
        tasks (:tasks (read-string ((:read io) file)))]
    (task-menu path "Babashka tasks" "b" ["bb" "--config" file "run"]
               (sort-by first (keep (fn [[k v]]
                                      (when (and (symbol? k) (not (s/starts-with? (str k) "-")))
                                        [(str k) (when (map? v) (:doc v))])) tasks)))))

(defn- manifest [io path names]
  (some (fn [file] (when ((:file? io) (str path "/" file)) file)) names))

(defn- make-tasks [io path]
  (when-let [file (manifest io path ["GNUmakefile" "makefile" "Makefile"])]
    (let [text ((:read io) (str path "/" file))]
      (task-menu path "Make targets" "m" ["make" "-f" file "--"]
                 (distinct (map (fn [m] [(second m) nil])
                                (re-seq #"(?m)^([a-zA-Z0-9_][a-zA-Z0-9_.-]*):([^=]|$)" text)))))))

(defn- recipe [[task info]]
  (when-not (or (s/starts-with? task "_") (get info "private")
                (some #(or (= "private" %) (and (map? %) (contains? % "private"))) (get info "attributes")))
    (let [params (keep #(get % "name") (get info "parameters"))]
      [task (s/join " · " (filter #(and (string? %) (not (s/blank? %)))
                                 [(get info "doc") (when (seq params) (str "args: " (s/join " " params)))]))])))

(defn- just-tasks [io path]
  (when-let [file (manifest io path ["justfile" "Justfile" ".justfile"])]
    (let [out ((:run io) ["just" "--justfile" (str path "/" file) "--no-dotenv" "--dump" "--dump-format" "json"])
          recipes (get (ec.data.json/decode out) "recipes")]
      (task-menu path "Just recipes" "j" ["just" "--justfile" file "--"]
                 (sort-by first (keep recipe recipes))))))

(defn project-items [io path label]
  (let [project (fn [body] (elisp (str "(progn (require 'project) (let ((default-directory "
                                       "(file-name-as-directory " (pr-str path) "))) " body "))")))
        base [{:label "Find file" :shortcut "f"
               :action {:id :files :root path :prompt (str "Files · " label) :items []}}
              (item "Dired" "d" (project "(dired default-directory)"))
              (item "Magit" "v" (project "(require 'magit) (magit-status default-directory)"))
              (item "Create GitHub agent token" "a" [(script io "github_token.clj") path])
              (item "Terminal" "t" ["kitty" "--directory" path])
              (item "Grep in Emacs" "g" (project "(call-interactively #'project-find-regexp)"))]
        tasks (keep (fn [discover] (try (discover io path) (catch _ nil)))
                    [bb-tasks just-tasks make-tasks])]
    (into base tasks)))

(defn- project-row [row]
  (let [path (last (get-in row [:action :argv]))]
    {:label (:label row) :subtitle path :row-id path :hint "actions"
     :action {:prompt (:label row) :project path}
     :alt-action (:action row) :alt-hint "Dired"}))

(defn- project-entry [row]
  (let [item (project-row row)]
    [item (s/lower-case (last (s/split (:subtitle item) "/"))) (s/lower-case (:subtitle item))]))

(defn- project-rank [projects query]
  (let [tokens (terms query) q (s/lower-case (s/trim query))]
    (if (empty? tokens) (mapv first projects)
      (let [score (fn [i]
                    (let [[_ label path] (nth projects i)]
                      (when (every? #(width path %) tokens)
                        [(cond (= label q) 0
                               (s/starts-with? label q) 1
                               (s/includes? label q) 2
                               (every? #(width label %) tokens) 3
                               :else 4) i])))]
        (mapv #(first (nth projects (second %)))
              (sort (keep score (range (count projects)))))))))

(defn- cached [cache key lifetime load]
  (let [now (ec.core.time/monotonic-time :millisecond)
        slot (some #(when (= key (:key %)) %) @cache)]
    (if (and slot (guards/fresh? (:saved slot) now lifetime))
      (:value slot)
      (let [value (load)]
        (reset! cache (into [{:key key :value value :saved now}]
                            (take 4 (remove #(= key (:key %)) @cache))))
        value))))

(defn rows-with [io cache config id query]
  (case id
    :projects
    (project-rank (cached cache :projects 30000
                          #(mapv project-entry (providers/rows-with io :projects))) query)
    :files
    (let [personal? (nil? (:root config))
          root (or (:root config) ((:env io) "HOME"))
          settings (:file-search config)]
      (if (and (string? root) (s/starts-with? root "/"))
        (let [index (cached cache [:files root personal? settings] 300000
                            #(snapshot io root personal? settings))
              paths (file-results index query personal?)]
          (mapv #(file-row io root personal? %) paths))
        []))
    []))

(def cache (atom []))
(defn- enumerate [argv]
  ;; Keep the provider's 5,000-file memory budget, but select by freshness
  ;; instead of taking whatever fd's directory walk happened to visit first.
  (let [[out code] (ec.sys/cmd "timeout"
                               (into ["90" "sh" "-c" "\"$@\" | LC_ALL=C sort -znr | head -z -n 5000" "files"] argv))]
    (if (= code 0) out "")))

(def desktop (assoc providers/desktop :file? ec.io.files/file? :enumerate enumerate))

(defn rows [config id query]
  (rows-with desktop cache config id (or query "")))
