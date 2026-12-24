(ns clipboard (:require [clipboard-logic :as logic] [file-preview :as fp] [ec.str :as s]))

;; Native Enchant encrypted clipboard history manager.
;; - Captures text & images via `wl-paste --watch` (self-healing supervisor loop)
;; - Skips password-manager copies (`x-kde-passwordManagerHint` != "public")
;; - Encrypts index & payloads with AES-256-CBC+PBKDF2 (openssl) using a master key
;;   stored in the desktop Secret Service (`secret-tool`), 0700/0600 permissions.

(defn- runtime-dir []
  (or (ec.sys/env "XDG_RUNTIME_DIR") "/tmp"))

(defn- state-dir []
  (let [xdg (ec.sys/env "XDG_STATE_HOME")
        base (if (seq xdg) xdg (str (ec.sys/env "HOME") "/.local/state"))]
    (str base "/cloncher-ec/clipboard")))

(defn- entries-dir [] (str (state-dir) "/entries"))
(defn- index-path [] (str (state-dir) "/index.enc"))
(defn- entry-path [id] (str (entries-dir) "/" id ".enc"))
(defn- watch-pid-file [] (str (runtime-dir) "/cloncher-clipboard-watch.pid"))

(defn- ensure-dirs! []
  (ec.io.files/mkdir-p (entries-dir))
  (ec.sys/cmd "chmod" ["700" (state-dir) (entries-dir)]))

(defn- self-bin []
  (let [root (ec.sys/env "CLONCHER_ROOT")
        installed (when (seq root) (str root "/clipboard"))
        local (when (seq root) (str root "/target/enchant/clipboard"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          (ec.io.files/file? "target/enchant/clipboard") "target/enchant/clipboard"
          :else "clipboard")))

(defn- pid-alive? [pid]
  (and (integer? pid) (ec.io.files/dir? (str "/proc/" pid))))

(defn- read-pid [path]
  (when (ec.io.files/file? path)
    (try (parse-long (s/trim (slurp path))) (catch _ nil))))

;; ---- Master key (Secret Service with 0600 fallback if keyring is locked/absent) ----

(defn- key-file [] (str (state-dir) "/.key"))

(defn- master-key! []
  (ensure-dirs!)
  (let [[k rc] (if (ec.sys/find-exec "secret-tool")
                 (ec.sys/cmd "secret-tool" ["lookup" "application" "cloncher"
                                            "purpose" "clipboard-history-ec"])
                 ["" 1])
        found (when (zero? rc) (s/trim k))]
    (if (seq found)
      found
      (if (ec.io.files/file? (key-file))
        (s/trim (slurp (key-file)))
        (let [[gen rc2] (ec.sys/cmd "openssl" ["rand" "-hex" "32"])
              secret (if (zero? rc2) (s/trim gen) (throw "Could not generate clipboard key"))]
          (if (ec.sys/find-exec "secret-tool")
            (let [[_ rc3] (ec.sys/cmd "secret-tool"
                                      ["store" "--label=Cloncher clipboard history"
                                       "application" "cloncher"
                                       "purpose" "clipboard-history-ec"]
                                      {:stdin secret})]
              (when-not (zero? rc3)
                (ec.io.files/write (key-file) secret)
                (ec.sys/cmd "chmod" ["600" (key-file)])))
            (do (ec.io.files/write (key-file) secret)
                (ec.sys/cmd "chmod" ["600" (key-file)])))
          secret)))))

(defn- encrypt-to-file! [key path raw]
  (let [tmp (str path ".tmp." (ec.core.time/monotonic-time :nanosecond))
        [_ rc] (ec.sys/cmd "openssl" ["enc" "-aes-256-cbc" "-pbkdf2" "-iter" "10000"
                                      "-salt" "-pass" "env:CLONCHER_CLIP_KEY" "-out" tmp]
                           {:stdin raw :env {"CLONCHER_CLIP_KEY" key}})]
    (when-not (zero? rc)
      (ec.sys/cmd "rm" ["-f" tmp])
      (throw "Clipboard encryption failed"))
    (ec.sys/cmd "chmod" ["600" tmp])
    (ec.sys/cmd "mv" ["-f" tmp path])))

(defn- decrypt-file [key path]
  (when (ec.io.files/file? path)
    (let [[out rc] (ec.sys/cmd "openssl" ["enc" "-d" "-aes-256-cbc" "-pbkdf2" "-iter" "10000"
                                          "-pass" "env:CLONCHER_CLIP_KEY" "-in" path]
                               {:env {"CLONCHER_CLIP_KEY" key}})]
      (when (zero? rc) out))))

(defn- sha256-hex [raw]
  (let [[out rc] (ec.sys/cmd "openssl" ["dgst" "-sha256" "-r"] {:stdin raw})]
    (when (zero? rc)
      (first (s/split (s/trim out) #" +")))))

;; ---- Index persistence ----

(defn- load-index [key]
  (if-let [raw (decrypt-file key (index-path))]
    (try
      (let [xs (ec.data.json/decode raw)]
        (if (vector? xs)
          (mapv (fn [m]
                  {:id (get m "id") :hash (get m "hash") :mime (get m "mime")
                   :preview (get m "preview") :size (get m "size") :time (get m "time")})
                xs)
          []))
      (catch _ []))
    []))

(defn- save-index! [key entries]
  (let [payload (ec.data.json/encode
                  (mapv (fn [e]
                          {"id" (:id e) "hash" (:hash e) "mime" (:mime e)
                           "preview" (:preview e) "size" (:size e) "time" (:time e)})
                        entries))]
    (encrypt-to-file! key (index-path) payload)))

;; ---- Wayland clipboard capture & restore ----

(defn- wl-paste-bounded [args]
  (let [[out rc] (ec.sys/cmd "timeout" (into ["1.5" "wl-paste"] args))]
    (when (zero? rc) out)))

(defn- capture-current! []
  (when-let [types-raw (wl-paste-bounded ["--list-types"])]
    (let [types (vec (remove s/blank? (map s/trim (s/split-lines types-raw))))
          hint (when (logic/password-hint? types)
                 (wl-paste-bounded ["--no-newline" "--type" "x-kde-passwordManagerHint"]))]
      (when-not (logic/should-ignore? types hint 1)
        (when-let [mime (logic/pick-mime types)]
          (let [args (if (logic/image-mime? mime)
                       ["--type" mime]
                       ["--no-newline" "--type" mime])]
            (when-let [payload (wl-paste-bounded args)]
              (let [sz (ec.data.bytes/size payload)
                    blank-text? (and (not (logic/image-mime? mime)) (s/blank? payload))]
                (when (and (not blank-text?) (not (logic/should-ignore? types hint sz)))
                  (let [key (master-key!)
                        h (sha256-hex payload)
                        id (subs h 0 16)
                        now (ec.core.time/system-time :second)
                        entry {:id id :hash h :mime mime
                               :preview (logic/entry-preview mime payload)
                               :size sz :time now}
                        {:keys [entries evicted]} (logic/upsert-entry (load-index key) entry)]
                    (encrypt-to-file! key (entry-path id) payload)
                    (save-index! key entries)
                    (doseq [old-id evicted]
                      (when (not= old-id id)
                        (ec.sys/cmd "rm" ["-f" (entry-path old-id)])))))))))))))

(defn- copy-entry! [id]
  (let [key (master-key!)
        entries (load-index key)
        entry (some #(when (= (:id %) id) %) entries)]
    (when entry
      (when-let [raw (decrypt-file key (entry-path id))]
        (let [mime (or (:mime entry) "text/plain;charset=utf-8")
              now (ec.core.time/system-time :second)
              promoted (logic/promote-entry entries id now)
              ;; Detach wl-copy via setsid so it stays alive to serve paste requests
              tmp (str (runtime-dir) "/cloncher-paste-" (ec.core.time/monotonic-time :nanosecond))]
          (save-index! key promoted)
          (ec.io.files/write tmp raw)
          (ec.sys/cmd "chmod" ["600" tmp])
          (ec.sys/cmd "setsid" ["-f" "sh" "-c"
                                "wl-copy --type \"$1\" < \"$2\" >/dev/null 2>&1; rm -f \"$2\""
                                "sh" mime tmp])
          true)))))

(defn- focused-window-info []
  (try
    (let [[out rc] (ec.sys/cmd "niri" ["msg" "--json" "focused-window"])]
      (when (zero? rc)
        (let [w (ec.data.json/decode out)
              app-id (get w "app_id")
              pid (get w "pid")
              comm (when (integer? pid)
                     (try (s/trim (slurp (str "/proc/" pid "/comm"))) (catch _ nil)))]
          [app-id comm])))
    (catch _ [nil nil])))

(defn- paste-entry! [id]
  (when (copy-entry! id)
    (when (ec.sys/find-exec "wtype")
      ;; Give the launcher overlay time to close and return focus to the target window.
      (ec.sys/sleep-ms 150)
      (let [[app-id comm] (or (focused-window-info) [nil nil])]
        (ec.sys/cmd "wtype" (logic/paste-keys app-id comm))))
    true))

(defn- preview-entry [id]
  (let [key-id (str "clipboard:" id)
        key (master-key!)
        entries (load-index key)
        entry (some #(when (= (:id %) id) %) entries)]
    (if-not entry
      [key-id "Entry not found" [] []]
      (if-let [raw (decrypt-file key (entry-path id))]
        (let [mime (or (:mime entry) "text/plain")
              sz (or (:size entry) (ec.data.bytes/size raw))
              age (logic/format-age (ec.core.time/system-time :second) (:time entry))]
          (if (logic/image-mime? mime)
            (let [ext (or (second (s/split mime "/")) "png")
                  tmp (str (runtime-dir) "/cloncher-clip-prev-" (ec.core.time/monotonic-time :nanosecond) "." ext)]
              (try
                (ec.io.files/write tmp raw)
                (ec.sys/cmd "chmod" ["600" tmp])
                (let [[_ _ lines image] (fp/sample tmp)]
                  [key-id (str (s/upper-case ext) " · " (logic/human-bytes sz) " · " age)
                   (or lines []) (or image [])])
                (finally
                  (ec.sys/cmd "rm" ["-f" tmp]))))
            [key-id (str "text · " (logic/human-bytes sz) " · " age)
             (fp/format-lines raw) []]))
        [key-id "Could not decrypt entry" [] []]))))

(defn- delete-entry! [id]
  (let [key (master-key!)
        entries (logic/remove-entry (load-index key) id)]
    (save-index! key entries)
    (ec.sys/cmd "rm" ["-f" (entry-path id)])))

(defn- clear-all! []
  (let [key (master-key!)]
    (save-index! key [])
    (ec.sys/cmd "sh" ["-c" (str "rm -f \"" (entries-dir) "\"/*.enc")])))

(defn- watcher-running? []
  (pid-alive? (read-pid (watch-pid-file))))

(defn- ensure-watcher! []
  (when-not (watcher-running?)
    (ec.sys/cmd "setsid" ["-f" "sh" "-c"
                          "exec \"$1\" watch </dev/null >/dev/null 2>&1"
                          "sh" (self-bin)])))

(defn- run-watch-loop! []
  (ec.io.files/write (watch-pid-file) (str (ec.sys/pid)))
  (try
    (let [bin (self-bin)]
      (loop []
        ;; Self-healing loop: if wl-paste --watch exits on Wayland reconnect, restart after 1s
        (ec.sys/cmd "wl-paste" ["--watch" bin "capture"])
        (ec.sys/sleep-ms 1000)
        (recur)))
    (finally
      (ec.sys/cmd "rm" ["-f" (watch-pid-file)]))))

(defn run [args]
  (try
    (let [{:keys [cmd edn? arg]} (logic/parse-args args)]
      (case cmd
        "capture"
        (do (capture-current!) 0)

        "list"
        (let [key (master-key!)
              entries (load-index key)
              now (ec.core.time/system-time :second)
              out (mapv (fn [e] (assoc e :age (logic/format-age now (:time e)))) entries)]
          (if edn?
            (prn out)
            (doseq [e out] (println (str (:id e) "\t" (:age e) "\t" (:preview e)))))
          0)

        "preview"
        (do (println (ec.data.json/encode (if (seq arg) (preview-entry arg) ["" "No entry" [] []]))) 0)

        "copy"
        (if (and (seq arg) (copy-entry! arg)) 0 1)

        "paste"
        (if (and (seq arg) (paste-entry! arg)) 0 1)

        "delete"
        (do (when (seq arg) (delete-entry! arg)) 0)

        "clear"
        (do (clear-all!) 0)

        "ensure-watch"
        (do (ensure-watcher!) 0)

        "watch"
        (do (run-watch-loop!) 0)

        "status"
        (let [up? (watcher-running?)]
          (if edn?
            (prn {:watching up?})
            (println (if up? "Clipboard watcher is active" "Clipboard watcher is off")))
          0)

        (do (println "Usage: clipboard [list|capture|copy ID|paste ID|preview ID|delete ID|clear|ensure-watch|watch|status]")
            2)))
    (catch e
      (println (str "clipboard: " e))
      1)))
