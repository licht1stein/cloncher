(ns expressions
  (:require [clojure.string :as s] [actions :as actions] [window :as window]))

;; The only process allowed while building rows is the calculator. Isolate
;; user definitions, disable rate updates and keep input out of option parsing.
(defn- calculate [expr]
  (try
    (let [[out code] (ec.sys/cmd "timeout"
                       ["-k" "1" "2" "env" "HOME=/dev/null" "XDG_DATA_HOME=/dev/null"
                        "XDG_CONFIG_HOME=/dev/null" "XDG_CACHE_HOME=/dev/null"
                        "qalc" "-defaults" "-t" "-s" "update exchange rates 0"
                        (if (s/starts-with? expr "-") (str "0" expr) expr)])]
      (when (zero? code)
        (s/replace (s/trim (or (last (s/split-lines out)) "")) #"^≈\s*" "")))
    (catch _ nil)))

(defn parse-atuin [out]
  (vec (keep (fn [line]
               (when-let [tab (s/index-of line "\t")]
                 (let [cmd (subs line (inc tab))]
                   (when-not (s/blank? cmd) [cmd (subs line 0 tab)]))))
             (re-seq #"[^\x00]+" out))))

;; Only demand shell history for >> and >>>, once per launcher invocation.
(def shell-history (atom nil))
(defn- atuin []
  (or @shell-history
      (reset! shell-history
              (try
                (let [[out code] (ec.sys/cmd "timeout"
                                   ["2" "env" "ATUIN_SESSION=launcher" "atuin" "search"
                                    "--limit" "1000" "--format" "{directory}\\t{command}" "--print0"])]
                  (if (zero? code) (parse-atuin out) :unavailable))
                (catch _ :unavailable)))))

(def desktop
  {:env ec.sys/env :read (fn [path] (try (slurp path) (catch _ nil)))
   :atuin atuin
   :calculate calculate})

(defn- cache [io]
  (let [env (:env io) root (env "XDG_CACHE_HOME")]
    (str (if (s/blank? root) (str (env "HOME") "/.cache") root) "/launcher")))

(defn- entries [io kind]
  (try
    (let [data (ec.data.json/decode (or ((:read io) (str (cache io) "/" kind ".json")) "[]"))]
      (cond (vector? data) (filter map? data)
            (and (= kind "commands") (map? data))
            (map (fn [[k n]] {"cmd" k "count" n}) data)
            :else []))
    (catch _ [])))

(defn- remember! [kind key value fields limit]
  (let [dir (cache desktop)
        path (str dir "/" kind ".json")
        previous (entries desktop kind)
        different? #(not= value (get % key))
        record (assoc fields key value "at" (ec.core.time/system-time :second))
        record (if (= key "cmd")
                 (assoc record "count" (inc (get (first (remove different? previous)) "count" 0)))
                 record)
        data (into [record] (take (dec limit) (filter different? previous)))]
    (ec.io.files/mkdir-p dir)
    (let [tmp (s/trim (actions/command ["mktemp" "--" (str path ".XXXXXX")]))]
      (try
        (spit tmp (ec.data.json/encode data))
        (when-not (ec.io.files/rename tmp path) (throw (ex-info "Cannot save history" {})))
        (finally (when (ec.io.files/exists? tmp) (ec.io.files/delete tmp)))))))

(def terminal-programs
  #{"btop" "htop" "top" "man" "less" "more" "vim" "nvim" "vi" "nano" "tmux" "ssh"
    "sudo" "doas" "nix-shell" "yazi" "lazygit" "jolt" "bb" "clojure" "python"
    "python3" "node" "psql" "mysql" "sqlite3" "fzf" "emacs" "zsh" "bash"})

(defn- terminal? [cmd]
  (let [word (first (remove #(re-matches #"\w+=.*" %) (s/split cmd #"\s+")))]
    (or (contains? terminal-programs (last (s/split (or word "") #"/")))
        (boolean (re-find #"(?:^|\s)(?:sudo|doas)(?:$|\s)" cmd)))))

(defn- command-row [cmd terminal note]
  (let [action {:expression :command :command cmd :terminal? terminal}]
    {:label (s/replace cmd "\n" " ⏎ ") :subtitle note :hint (if terminal "kitty" "background")
     :action action :alt-action (assoc action :terminal? (not terminal))}))

(defn- histfile [io]
  (let [home ((:env io) "HOME") load (:read io)
        text (or (load (str home "/.histfile")) (load (str home "/.zsh_history")) "")]
    (loop [lines (s/split-lines text) pending "" rows []]
      (if (empty? lines)
        (reverse (if (empty? pending) rows (conj rows pending)))
        (let [line (if (empty? pending) (s/replace (first lines) #"^: \d+:\d+;" "") (first lines))]
          (if (s/ends-with? line "\\")
            (recur (rest lines) (str pending (subs line 0 (dec (count line))) "\n") rows)
            (recur (rest lines) "" (conj rows (str pending line)))))))))

(defn- history [io mode matches?]
  (let [items (when-let [load (:atuin io)] (load))
        pairs (if (vector? items) items (map #(vector % nil) (histfile io)))]
    (loop [xs (seq pairs) seen #{} rows []]
      (if (or (not xs) (>= (count rows) 80))
        rows
        (let [[cmd dir] (first xs)]
          (if (or (contains? seen cmd) (not (matches? cmd)))
            (recur (next xs) seen rows)
            (let [row (command-row cmd (= mode ">>") (or dir "Shell history"))]
              (recur (next xs) (conj seen cmd)
                     (conj rows (if (and dir (s/starts-with? dir "/"))
                                  (-> row (assoc-in [:action :directory] dir)
                                          (assoc-in [:alt-action :directory] dir))
                                  row))))))))))

(defn- commands [io mode text]
  (let [shell? (not= mode ">")
        tokens (re-seq #"\S+" (clojure.string/lower-case text))
        matches? (fn [cmd]
                   (and (string? cmd) (not (s/blank? cmd)) (or shell? (not= cmd text))
                        (or (empty? tokens)
                            (let [lower (clojure.string/lower-case cmd)]
                              (every? #(s/includes? lower %) tokens)))))
        previous (when-not shell? (map #(get % "cmd") (entries io "commands")))
        terminal (terminal? text)
        typed (when-not (or shell? (s/blank? text))
                [(command-row text terminal "") (command-row text (not terminal) "")])]
    (if shell?
      (history io mode matches?)
      (vec (take 80 (concat typed
                      (map #(command-row % false "Launcher history")
                           (take 80 (distinct (filter matches? previous))))))))))

(defn- expand-answers [expr tape]
  (s/replace expr #"(?<![\w.])(?:ans|_\d*)(?![\w.])"
    (fn [token]
      (let [n (if (or (= token "_") (= token "ans")) 1 (parse-long (subs token 1)))
            v (when (and n (pos? n)) (get (get tape (dec n)) "result"))]
        (cond (not (string? v)) token
              (re-matches #"[−-]?[\d.,]+" v) v
              :else (str "(" v ")"))))))

;; Permit only known math functions, constants and common units. qalc also
;; understands commands and file functions, even when invoked without a shell.
(defn- safe-math? [expr]
  (and (<= (count expr) 1024)
       (re-matches #"[\d., +−*/^×÷%!()A-Za-zπφτ°€£$-]+" expr)
       (or (re-matches #"(?i)0(?:x[\da-f]+|b[01]+|o[0-7]+)" expr)
           (every? #(re-matches #"(?i)(?:sqrt|cbrt|root|abs|round|floor|ceil|trunc|exp|ln|log|a?sinh?|a?cosh?|a?tanh?|factorial|gcd|lcm|min|max|mod|rem|pi|tau|phi|e|to|as|in|of|mm|cm|m|km|mi|miles?|ft|yd|inches|kg|g|mg|lb|lbs|oz|ml|l|ms|s|sec|minutes?|h|hours?|days?|weeks?|years?|c|f|k|deg|rad|mph|kph|[kmgt]?i?b|usd|eur|gbp|jpy|chf|cad|aud)" %)
                   (re-seq #"[A-Za-z]+" expr)))))

(defn- calculator [io text]
  (let [tape (vec (filter #(and (string? (get % "expr")) (string? (get % "result")))
                          (entries io "calc")))
        settled (s/trim (s/replace text #"[\s+\-−*/^×÷]+$" ""))
        expr (expand-answers (if (re-find #"^[+*/^×÷%]" settled) (str "ans" settled) settled) tape)
        result (when (and (not (s/blank? expr)) (safe-math? expr)) ((:calculate io) expr))
        answer? (and (string? result) (not (s/blank? result)) (not= expr result))
        needle (s/lower-case text)
        past (filter #(or answer? (s/includes? (s/lower-case (str (get % "expr") " " (get % "result"))) needle)) tape)]
    (into (if answer?
            [{:label result :subtitle expr :hint "copy"
              :action {:expression :calc :expr expr :result result}
              :alt-action {:edit (str "=" result)}}] [])
          (map (fn [entry]
                 (let [e (get entry "expr") v (get entry "result")]
                   {:label v :subtitle e :hint "edit" :action {:edit (str "=" e)}
                    :alt-action {:argv ["wl-copy" "--" v]}}))
               (take 50 past)))))

;; Recognize a closed set of window queries rather than reading or evaluating
;; user forms. Even fetching the window list waits for explicit activation.
(def examples
  [["List windows" "(list-windows)"]
   ["Focus the previous window" "(-> (list-windows) first focus)"]
   ["Filter windows by app" "(->> (list-windows) (filter #(= \"kitty\" (:app-id %))))"]])

(defn- window-query [q]
  (cond
    (= q "(list-windows)") {:expression :windows}
    (contains? #{"(-> (list-windows) first focus)" "(focus (first (list-windows)))"} q)
    {:expression :windows :previous true}
    :else
    (when-let [[_ app] (re-matches #"\(->>\s+\(list-windows\)\s+\(filter\s+#\(=\s+\"([^\"\\]+)\"\s+\(:app-id\s+%\)\)\)\)" q)]
      {:expression :windows :app app})))

(defn- lisp [io q]
  (let [help? (contains? #{"(" "(help)"} q)
        past (->> (entries io "lisp")
                  (filter #(let [e (get % "expr")]
                             (and (string? e) (not= q e) (or help? (s/includes? e q)) (window-query e))))
                  (take 24)
                  (mapv #(hash-map :label (get % "expr") :subtitle (str (get % "result"))
                                   :hint "edit" :action {:edit (get % "expr")})))]
    (if help?
      (into past (map (fn [[label e]] {:label label :subtitle e :hint "edit" :action {:edit e}}) examples))
      (if-let [action (window-query q)]
        (into [{:label (if (:previous action) "Focus the previous window" (s/trim (str "List windows " (:app action))))
                :subtitle q :hint (if (:previous action) "focus" "open") :action (assoc action :expr q)}] past)
        (into [{:label "Unsupported or incomplete expression" :subtitle "Show desktop queries"
                :hint "help" :action {:edit "(help)"}}] past)))))

(defn rows-with [io query]
  (let [q (s/trim query)]
    (cond
      (s/starts-with? q ">")
      (let [prefix (re-find #"^>{1,3}" q)]
        (commands io prefix (s/trim (subs q (count prefix)))))
      (s/starts-with? q "=") (calculator io (s/trim (subs q 1)))
      (s/starts-with? q "(") (lisp io q)
      :else [])))

(defn rows [query] (rows-with desktop query))

(defn- choose-window [action]
  (let [items (ec.data.json/decode (actions/command ["timeout" "2" "niri" "msg" "--json" "windows"]))
        windows (->> items
                     (filter #(let [id (get % "id") app (get % "app_id")]
                                (and (integer? id) (pos? id)
                                     (not (contains? #{"cloncher" "cloncher.launcher" "cloncher.launcher.tiled"} app))
                                     (or (not (:app action)) (= app (:app action))))))
                     (sort-by #(let [ts (get % "focus_timestamp")]
                                 [(if (get % "is_focused") 1 0) (- 0 (get ts "secs" 0)) (- 0 (get ts "nanos" 0))]))
                     (take 200)
                     (mapv #(hash-map :label (or (get % "title") (get % "app_id") "Window")
                                      :subtitle (str (get % "app_id")) :hint "focus" :id (get % "id"))))
        index (when (seq windows)
                (if (:previous action) 0 (first (window/pick {:prompt "Windows"} windows nil true))))]
    (when-let [w (get windows index)]
      (actions/command ["niri" "msg" "action" "focus-window" "--id" (str (:id w))])
      (remember! "lisp" "expr" (:expr action) {"result" (:label w)} 200))))

(defn execute [action]
  (case (:expression action)
    :command
    (let [cmd (:command action) dir (:directory action)
          cwd (if (and dir (ec.io.files/dir? dir)) dir (ec.sys/env "HOME"))
          args (if (:terminal? action)
                 ["kitty" "--directory" cwd "zsh" "-ic" (str cmd "\nexec zsh")]
                 ["zsh" "-ic" cmd])]
      (actions/command (into ["systemd-run" "--user" "--collect" "--quiet" "--expand-environment=no"
                              (str "--working-directory=" cwd) "--"] args))
      (remember! "commands" "cmd" cmd {} 1000))
    :calc
    (do (actions/command ["wl-copy" "--" (:result action)])
        (remember! "calc" "expr" (:expr action) {"result" (:result action)} 200))
    :windows (choose-window action)
    (throw (ex-info "Unknown expression action" {}))))
