(ns actions (:require [catalog :as c] [clojure.string :as s] [window :as window] [focus :as focus]))

(defn expand [part]
  (if (s/starts-with? part "~/") (str (ec.sys/env "HOME") (subs part 1)) part))

(defn command [argv]
  (c/check (and (vector? argv) (seq argv) (every? string? argv) (not (s/blank? (first argv))))
           "Expected a non-empty argv vector")
  (let [[out code] (ec.sys/cmd (first argv) (vec (rest argv)))]
    (c/check (= 0 code) (str (first argv) " exited " code)) out))

(defn ask [prompt] (window/ask prompt))

(defn terminal [opts]
  (let [args (or (:argv opts) (:exec opts) ["sh" "-c" (:shell opts)])]
    (c/check (and (vector? args) (every? #(or (string? %) (= :input %)) args) (seq args)) "Invalid terminal command")
    (vec (concat ["kitty"] (when (:class opts) ["--class" (:class opts)])
                 (when (:title opts) ["--title" (:title opts)])
                 (when (:wait? opts) ["--hold"]) ["--"] args))))

(defn argv [action input]
  (let [args (or (:argv action) (:exec action) (when (:terminal action) (terminal (:terminal action))))]
    (c/check (vector? args) "Unsupported action")
    (mapv (fn [part]
            (cond (= :input part) input
                  (or (:argv action) (get-in action [:terminal :argv])) part
                  (string? part) (expand part)
                  :else (throw (ex-info "Expected string argument" {})))) args)))

(defn append-note [path text]
  (let [stamp (s/trim (command ["env" "LC_TIME=C" "date" "+[%Y-%m-%d %a %H:%M]"]))]
    ;; Only a private per-invocation file holds the pending entry, never argv.
    (spit (ec.sys/env "CLONCHER_ROWS") (str "* " stamp "\n" (s/trim text) "\n"))
    (command ["sh" "-ec"
              "umask 077; mkdir -p -- \"$(dirname -- \"$1\")\"; { if [ -s \"$1\" ] && [ -n \"$(tail -c 1 -- \"$1\")\" ]; then echo; fi; cat <\"$CLONCHER_ROWS\"; } >>\"$1\""
              "note" (expand path)])))

(defn note [config]
  (let [path (:scratchpad config)]
    (c/check (and (string? path) (not (s/blank? path))) "Set :scratchpad in config.edn first")
    (loop [draft "" error ""]
      (when-let [text (if window/connected? (window/request ["note" draft error]) (ask "Quick note"))]
        (when-not (s/blank? text)
          (let [failed (try (append-note path text) false
                            (catch _ e (if window/connected? true (throw e))))]
            (when failed (recur text "Could not save. Check the scratchpad path and retry."))))))))

(defn- screenshot-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        installed (str root "/screenshot")
        local (str root "/target/enchant/screenshot")]
    (cond (ec.io.files/file? installed) installed
          (ec.io.files/file? local) local
          :else "screenshot")))

(defn- screenshot-cmd [config mode]
  (let [dir (:screenshots-dir config)
        base ["niri" "msg" "action" "spawn" "--" (screenshot-bin) mode "--delay" "150"]]
    (command (if (and (string? dir) (not (s/blank? dir)))
               (conj base "--dir" (expand dir))
               base))))

(defn execute [config action]
  (case (:call action)
    :copy (command ["wl-copy" "--" (:text action)])
    :config/edit (command ["emacsclient" "-c" (ec.sys/env "CLONCHER_CONFIG")])
    :workspace/rename (when-let [label (ask "Workspace name")]
                        (when-not (s/blank? label) (command ["niri" "msg" "action" "set-workspace-name" "--" label])))
    :notes/scratchpad (note config)
    :screen/screenshot-region (screenshot-cmd config "region")
    :screen/screenshot-window (screenshot-cmd config "window")
    :screen/screenshot-screen (screenshot-cmd config "screen")
    :packages/aur (when-let [query (ask "AUR search")]
                    (when-not (s/blank? query)
                      (let [root (or (ec.sys/env "CLONCHER_DOTFILES") (expand "~/dotfiles"))]
                        (command ["niri" "msg" "action" "spawn" "--" "kitty" "--class" "pkg"
                                  "--title" "Install" "-o" "shell=zsh"
                                  (str root "/bin/menu/pkg.clj") "install" "--aur" query]))))
    ;; `wifi rescan` only queues a request. Wait for the list before the
    ;; provider reads NetworkManager's cache again.
    :wifi/scan (command ["timeout" "12" "nmcli" "--wait" "8" "device" "wifi" "list" "--rescan" "yes"])
    :bluetooth/scan (command ["bluetoothctl" "--timeout" "8" "scan" "on"])
    :timers/remind (focus/execute {:focus :remind})
    :timers/sleep (focus/execute {:focus :sleep})
    (let [input (when (:ask action) (ask (:ask action)))]
      (when (or (not (:ask action)) (not (s/blank? input)))
        (command (argv action input))))))
