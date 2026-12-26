(ns providers (:require [clojure.string]))

;; Discovery only. The caller decides when to execute a selected argv.
(defn- command [argv]
  (let [[out code] (ec.sys/cmd "timeout" (into ["4"] argv))]
    (if (= code 0) out "")))

(def desktop
  {:run command :env ec.sys/env :dir? ec.io.files/dir?
   :read (fn [path] (try (slurp path) (catch _ "")))})

;; Only batch fixed, independent discovery commands. Never cache or speculate
;; on actions, configured list commands, or anything containing user input.
(def windows-command ["niri" "msg" "--json" "windows"])
(def wifi-commands
  [["nmcli" "radio" "wifi"]
   ["nmcli" "--wait" "2" "--terse" "--escape" "yes" "--fields"
    "IN-USE,SSID,BSSID,SIGNAL,SECURITY,DEVICE" "device" "wifi" "list" "--rescan" "no"]])
(def vpn-command ["mullvad" "status"])
(defn- radio-command [cmd] ["noctalia" "msg" (str cmd "-status")])
(def connect-commands [vpn-command (radio-command "wifi") (radio-command "bluetooth")])
(def backup-command ["systemctl" "--user" "is-active" "backup.service"])
(def dnd-command (radio-command "notification-dnd"))
(def inhibit-command ["systemd-inhibit" "--list" "--no-pager" "--no-legend"])
(defn- recording-command [script] [script "status" "--edn"])

(def batch-runner (atom nil))

(defn snapshot [commands]
  (let [batch (vec (distinct commands)) root (ec.sys/env "CLONCHER_ROOT")]
    (if (or (< (count batch) 2) (not root))
      desktop
      (try
        (let [replies (if-let [run @batch-runner] (run batch)
                        (let [[out code] (ec.sys/cmd "/usr/bin/python3"
                                          ["-S" (str root "/enchant/host/probes.py") (ec.data.json/encode batch)])]
                          (when (zero? code) (ec.data.json/decode out))))]
          (if (= (count replies) (count batch))
            (let [results (zipmap batch replies)]
              (assoc desktop :run (fn [argv] (or (get results argv) (command argv)))))
            desktop))
        (catch _ desktop)))))

(defn- row [label argv] {:label label :action {:argv argv}})
(defn- text [s] (when (and (string? s) (not (clojure.string/blank? s))) s))
(defn- bin-dir [env] (str (or (text (env "CLONCHER_DOTFILES")) (str (env "HOME") "/dotfiles")) "/bin/"))
(defn- record-bin [env]
  (let [root (text (env "CLONCHER_ROOT"))
        installed (when root (str root "/record"))
        local (when root (str root "/target/enchant/record"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          :else (str (bin-dir env) "menu/wf_recorder.clj"))))
(defn- camera-bin [env]
  (let [root (text (env "CLONCHER_ROOT"))
        installed (when root (str root "/camera"))
        local (when root (str root "/target/enchant/camera"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          :else nil)))
(defn- clipboard-bin [env]
  (let [root (text (env "CLONCHER_ROOT"))
        installed (when root (str root "/clipboard"))
        local (when root (str root "/target/enchant/clipboard"))]
    (cond (and installed (ec.io.files/file? installed)) installed
          (and local (ec.io.files/file? local)) local
          :else nil)))
(defn live-commands []
  [(recording-command (record-bin ec.sys/env))
   backup-command dnd-command inhibit-command vpn-command])
(defn- lines [s] (filter text (clojure.string/split s "\n")))
(defn- json [s] (try (ec.data.json/decode s) (catch _ nil)))
(defn- array [s] (let [v (json s)] (if (vector? v) v [])))
(defn- alphabetical [items]
  (vec (sort-by (fn [item] (clojure.string/lower-case (:label item))) items)))

(def desktop-keys
  (mapv (fn [key] [key (str "\n" key "=")])
        ["Name" "Type" "Hidden" "NoDisplay" "OnlyShowIn" "NotShowIn"
         "Icon" "Exec" "GenericName" "Comment" "Keywords"]))

(defn- entries [s]
  ;; Search for the handful of relevant keys rather than interpreting a loop
  ;; over hundreds of translations. Only inspect the main group, not actions.
  (let [source (str "\n" s)]
    (when-let [start (clojure.string/index-of source "\n[Desktop Entry]")]
      (let [tail (subs source (+ start (count "\n[Desktop Entry]")))
            group (if-let [end (clojure.string/index-of tail "\n[")] (subs tail 0 end) tail)]
        (reduce (fn [fields [key prefix]]
                  (if-let [offset (clojure.string/index-of group prefix)]
                    (let [rest (subs group (+ offset (count prefix)))
                          value (if-let [end (clojure.string/index-of rest "\n")] (subs rest 0 end) rest)]
                      (assoc fields key (clojure.string/trim value)))
                    fields)) {} desktop-keys)))))

(defn- listed? [desktops names]
  (some (fn [d] (contains? desktops d)) (clojure.string/split (or names "") ";")))

(defn app-paths [io home]
  (let [env (:env io)
        dirs (into [(or (text (env "XDG_DATA_HOME")) (str home "/.local/share"))]
                   (clojure.string/split (or (text (env "XDG_DATA_DIRS")) "/usr/local/share:/usr/share") ":"))
        ;; First XDG root wins even if its file hides a system entry.
        paths (reduce
               (fn [found dir]
                 (let [root (str dir "/applications/")]
                   (if (and (clojure.string/starts-with? dir "/") ((:dir? io) root))
                     (reduce (fn [acc path]
                               (let [id (clojure.string/replace (subs path (count root)) "/" "-")]
                                 (if (contains? acc id) acc (assoc acc id path))))
                             found (re-seq #"[^\x00]+" ((:run io) ["fd" "-L" "-HI" "-tf" "-0" "-e" "desktop" "." root])))
                     found)))
               {} dirs)]
    (vec (sort (vals paths)))))

(defn app-rows [io paths]
  (let [desktops (set (filter text (clojure.string/split (or ((:env io) "XDG_CURRENT_DESKTOP") "") ":")))]
    (alphabetical
     (keep (fn [path]
             (let [e (entries ((:read io) path))
                   only (text (get e "OnlyShowIn"))]
               (when (and (= "Application" (get e "Type")) (text (get e "Name"))
                          (not= "true" (get e "Hidden")) (not= "true" (get e "NoDisplay"))
                          (or (not only) (listed? desktops only))
                          (not (listed? desktops (get e "NotShowIn"))))
                 (assoc (row (get e "Name") ["gio" "launch" path])
                        :icon (or (text (get e "Icon")) "application-x-executable")
                        :row-id (str "app:" (last (clojure.string/split path "/")))
                        :search (clojure.string/join " " (keep e ["Exec" "GenericName" "Comment" "Keywords"]))
                        :app? true))))
           paths))))

(defn- window-order [w]
  (let [ts (get w "focus_timestamp")]
    [(if (get w "is_focused") 1 0) (- 0 (get ts "secs" 0)) (- 0 (get ts "nanos" 0)) (get w "id")]))

(defn- windows [run]
  (let [items (array (run windows-command))]
    (mapv (fn [w]
            (let [app (text (get w "app_id"))
                  id (str (get w "id"))]
              (assoc (row (or (text (get w "title")) app "Untitled window")
                          ["niri" "msg" "action" "focus-window" "--id" id])
                     :icon "󰖯" :window true :row-id (str "window:" id) :hint "focus"
                     :subtitle (str (or app "Window")
                                    (when-let [ws (get w "workspace_id")] (str " · workspace " ws))
                                    (when (get w "is_focused") " · current")))))
          (sort-by window-order
                   (filter (fn [w]
                             (and (integer? (get w "id")) (> (get w "id") 0)
                                  (not (contains? #{"cloncher" "cloncher.launcher" "cloncher.launcher.tiled"}
                                                  (get w "app_id")))))
                           items)))))

(defn- project-root [home s]
  (when (text s)
    (let [path (cond (= s "~") home
                     (clojure.string/starts-with? s "~/") (str home (subs s 1))
                     (clojure.string/starts-with? s "/") s)]
      (when path (clojure.string/replace path #"/+$" "")))))

(defn- projects [io home]
  (let [env (:env io)
        load (:read io)
        source (or (text (env "LAUNCHER_PROJECTS_FILE")) (str home "/.emacs.d/projects"))
        state (or (text (env "XDG_STATE_HOME")) (str home "/.local/state"))
        records (get (json (load (str state "/launcher/projects.json"))) "projects" [])
        by-root (reduce (fn [m p] (assoc m (project-root home (get p "root")) p)) {} records)
        roots (distinct (keep (fn [entry] (project-root home (first entry)))
                              (try (read-string (load source)) (catch _ []))))
        visible (filter (fn [p] (and (not (get (get by-root p) "forgotten")) ((:dir? io) p))) roots)]
    (mapv (fn [p] (row (str (if (get (get by-root p) "pinned") "★ " "")
                             (last (clojure.string/split p "/")))
                        ["emacsclient" "--no-wait" "--reuse-frame" "--alternate-editor=false" "--" p]))
          (sort-by (fn [p] (let [r (get by-root p)]
                             [(if (get r "pinned") 0 1) (- 0 (get r "used" 0)) (clojure.string/lower-case p)]))
                   visible))))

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

(defn- files [run home settings]
  (let [extra (get settings :exclude [])
        exclusions (into file-exclusions extra)
        patterns (if (:hidden-folders settings) exclusions (conj exclusions ".*/"))
        args (into ["fd" "--hidden" "-tf" "-0" "--max-results" "5000"]
                   (mapcat (fn [pattern] ["--exclude" pattern]) patterns))
        out (run (conj args "." home))]
    (alphabetical (map (fn [p] (row (subs p (inc (count home))) ["xdg-open" p]))
                       (re-seq #"[^\x00]+" out)))))

(defn- first-by [key-fn items]
  (loop [xs items seen #{} result []]
    (if (empty? xs)
      result
      (let [item (first xs) k (key-fn item)]
        (if (contains? seen k)
          (recur (rest xs) seen result)
          (recur (rest xs) (conj seen k) (conj result item)))))))

(defn- mac? [s]
  (and (text s) (re-matches #"(?:[a-fA-F0-9]{2}:){5}[a-fA-F0-9]{2}" s)))

(defn- nm-fields [line]
  (loop [xs (seq line) fields [] field ""]
    (let [c (first xs)]
      (cond
        (not c) (conj fields field)
        (= c ":") (recur (rest xs) (conj fields field) "")
        (= c "\\") (recur (drop 2 xs) fields (str field (second xs)))
        :else (recur (rest xs) fields (str field c))))))

(defn- network [line]
  (let [fields (nm-fields line)
        [active ssid bssid signal security device] fields]
    (when (and (= 6 (count fields)) (text ssid) (mac? bssid) (text device))
      {:ssid ssid :bssid bssid :signal (or (parse-long signal) 0)
       :security security :device device :connected (= active "*")})))

(defn- wifi-row [network]
  (let [{:keys [ssid bssid signal security device connected]} network
        info (str signal "% · " (or (text security) "open") " · " device)]
    {:label ssid :icon (if connected "✓" "󰖩") :section 1 :state connected
     :network (if connected "connected" "available") :search "Wi-Fi wifi"
     :row-id (str "wifi:" device ":" bssid)
     :hint (if connected "network actions" "connect")
     :subtitle (str (when connected "connected · ") info)
     :action (if connected
               {:prompt ssid
                :items [(assoc (row "Disconnect" ["nmcli" "device" "disconnect" device])
                               :icon "󰖪" :hint "disconnect from this network")
                        {:label bssid :subtitle info :action nil}]}
               {:argv ["kitty" "nmcli" "--ask" "device" "wifi" "connect" bssid "ifname" device]})}))

(defn- radio [label icon on cmd]
  (assoc (row (str label ": " (if on "On" "Off")) ["noctalia" "msg" cmd])
         :icon icon :state true :warn (not on) :hint (if on "turn off" "turn on")))

(defn- wifi [run]
  (let [status (clojure.string/trim (run (first wifi-commands)))
        out (run (second wifi-commands))
        order (fn [n] [(- 0 (:signal n)) (:ssid n) (:bssid n)])
        ;; Keep the connected AP even when another AP is stronger.
        networks (first-by (fn [n] [(:ssid n) (:security n) (:device n)])
                           (sort-by (fn [n] [(if (:connected n) 0 1) (order n)])
                                    (keep network (lines out))))
        items (mapv wifi-row networks)]
    (cond
      (contains? #{"enabled" "disabled"} status)
      (let [on (= status "enabled")]
        (conj (if (seq items) items
                  [{:icon "󰖩" :section 1 :label (if on "No networks found — scan to refresh"
                                                  "Turn on Wi-Fi to see networks")}])
              (assoc (radio "Wi-Fi" "󰖩" on "wifi-toggle") :section 2)))
      (seq items) items
      ;; Older nmcli: request just the unescaped SSID.
      :else (mapv (fn [ssid] (assoc (row ssid ["kitty" "nmcli" "--ask" "device" "wifi" "connect" ssid])
                                    :icon "󰖩" :hint "connect" :section 1
                                    :network "available" :search "Wi-Fi wifi"))
                  (distinct (lines (run ["nmcli" "-t" "--escape" "no" "-f" "SSID"
                                         "device" "wifi" "list" "--rescan" "no"])))))))

(defn- paired-devices [run]
  (let [addresses (fn [s] (keep (fn [line] (re-matches #"Device ((?:[0-9A-Fa-f]{2}:){5}[0-9A-Fa-f]{2}) (.+)" line)) (lines s)))
        connected (set (map second (addresses (run ["bluetoothctl" "devices" "Connected"]))))]
    (mapv (fn [[_ mac label]]
            (let [active (contains? connected mac)
                  cmd (if active "disconnect" "connect")]
              (assoc (row label ["bluetoothctl" cmd mac])
                     :icon "󰂯" :state active :hint cmd :section (if active 1 2)
                     :subtitle (str (if active "connected" "paired") " · " mac))))
          (addresses (run ["bluetoothctl" "devices" "Paired"])))))

(defn- bluez-device [[path interfaces]]
  (when-let [props (get interfaces "org.bluez.Device1")]
    (let [prop (fn [key] (get-in props [key "data"]))
          addr (prop "Address")
          connected (true? (prop "Connected"))
          paired (prop "Paired")
          label (or (text (prop "Alias")) (text (prop "Name")) addr)]
      (when (and (mac? addr) (clojure.string/starts-with? path "/org/bluez/")
                 (or connected (true? paired) (false? paired)))
        (assoc (row label (if (or connected paired)
                            ["bluetoothctl" "--timeout" "25" (if connected "disconnect" "connect") path]
                            ["kitty" "bluetoothctl" "--agent" "KeyboardDisplay" "--timeout" "90" "pair" path]))
               :icon "󰂯" :state connected :row-id (str "bluetooth:" path)
               :section (cond connected 1 paired 2 :else 3)
               :hint (cond connected "disconnect" paired "connect" :else "pair and connect")
               :subtitle (str (cond connected "connected" paired "paired" :else "nearby · not paired")
                              " · " addr))))))

(defn- bluetooth [run]
  (let [out (run ["busctl" "--system" "--json=short" "--timeout=2" "call" "org.bluez" "/"
                  "org.freedesktop.DBus.ObjectManager" "GetManagedObjects"])
        objects (get-in (json out) ["data" 0])]
    (if (map? objects)
      (let [on (some (fn [obj] (true? (get-in obj ["org.bluez.Adapter1" "Powered" "data"]))) (vals objects))
            devices (sort-by (fn [d] [(:section d) (:label d) (:row-id d)]) (keep bluez-device objects))]
        (into [(assoc (radio "Bluetooth" "󰂯" on "bluetooth-toggle") :section 0)]
              (if (seq devices) devices
                  [{:icon "󰂯" :label (if on "No Bluetooth devices — scan to discover"
                                        "Turn on Bluetooth to discover devices")}])))
      (paired-devices run))))

(defn- audio-label [d]
  (or (when (= "pci" (get-in d ["properties" "device.bus"]))
        (some (fn [port] (when (= (get port "name") (get d "active_port"))
                            (text (get port "description")))) (get d "ports")))
      (when-let [desc (text (get d "description"))]
        (clojure.string/replace desc #" (Analog|Digital) Stereo$" ""))
      (get d "name")))

(defn- sound-section [run kind]
  (let [output (= kind "sink")
        title (if output "Output" "Input")
        section (if output 1 2)
        devices (filter (fn [d] (and (text (get d "name"))
                                     (not (clojure.string/ends-with? (get d "name") ".monitor"))
                                     (or output (not (text (get d "monitor_source"))))))
                        (array (run ["pactl" "-f" "json" "list" (str kind "s")])))
        default (clojure.string/trim (run ["pactl" (str "get-default-" kind)]))
        current (first (filter (fn [d] (= default (get d "name"))) devices))
        muted (get current "mute")
        heading (when current
                  (assoc (row (str title ": " (audio-label current))
                              ["noctalia" "msg" (if output "volume-mute" "mic-mute")])
                         :section section :state true :warn muted
                         :icon (if output (if muted "󰝟" "󰕾") (if muted "󰍭" "󰍬"))
                         :subtitle (if muted "muted" "on")
                         :hint (str (if muted "unmute " "mute ") (if output "sound" "microphone"))))]
    (into (if heading [heading] [])
          (keep (fn [d]
                  (when (not= default (get d "name"))
                    (assoc (row (str (if current (str "Switch " (clojure.string/lower-case title) " to ")
                                         (str title ": ")) (audio-label d))
                                ["pactl" (str "set-default-" kind) (get d "name")])
                           :icon "󰁔" :hint "switch" :section section))) devices))))

(defn- sound [run]
  (let [items (into (sound-section run "sink") (sound-section run "source"))]
    (if (some :state items)
      (conj items (assoc (row "Open sound settings" ["pavucontrol"]) :section 3 :icon "󰒓"))
      items)))

(defn- tailnets [run]
  (vec (keep (fn [p]
               (when-let [id (text (get p "id"))]
                 (row (str (if (get p "selected") "✓ " "")
                           (or (text (get p "tailnet")) (text (get p "nickname")) id)
                           (when (text (get p "account")) (str " · " (get p "account"))))
                      ["tailscale" "switch" id])))
             (array (run ["tailscale" "switch" "--list" "--json"])))))

(defn- recorder-status [run script]
  (try (read-string (run (recording-command script))) (catch _ {})))

(defn- stop-recording [status script]
  (when (:recording status)
    (assoc (row "Stop recording" [script "stop"]) :icon "󰓛" :subtitle "recording")))

(defn- camera-running? [io]
  (let [rdir (or (text ((:env io) "XDG_RUNTIME_DIR")) "/tmp")
        pid-str ((:read io) (str rdir "/cloncher-camera.pid"))
        pid (when (text pid-str) (try (parse-long (clojure.string/trim pid-str)) (catch _ nil)))]
    (boolean (and (integer? pid) (ec.io.files/dir? (str "/proc/" pid))))))

(defn- stop-camera [running? cam]
  (when (and cam running?)
    (assoc (row "Hide talking head" [cam "stop"]) :icon "󰖠" :subtitle "camera overlay active")))

(defn- recording-mode-hint [mic? cam?]
  (cond (and mic? cam?) "mic + talking head"
        mic? "with mic"
        cam? "with talking head"
        :else "video only"))

(defn- recording [io run script cam]
  (let [st (recorder-status run script)
        stop (stop-recording st script)
        mic? (if (contains? st :mic?) (boolean (:mic? st)) true)
        cam? (boolean (:camera? st))
        hint (recording-mode-hint mic? cam?)
        cam-up? (and cam (camera-running? io))
        cam-stop (stop-camera cam-up? cam)]
    (vec (concat
           (when stop [stop])
           (when cam-stop [cam-stop])
           [(assoc (row "Record screen" [script "screen"]) :icon "󰹑" :subtitle hint)
            (assoc (row "Record region" [script "region"]) :icon "󱂬" :subtitle hint)
            (assoc (row "Record window" [script "window"]) :icon "󰖯" :subtitle hint)
            (assoc (row "Record workspace" [script "workspace"]) :icon "󰖲"
                   :subtitle (str (if mic? "with mic" "video only") " · background"))
            (assoc (row "Record audio only" [script "audio"]) :icon "󰍬" :subtitle "mic + speakers")
            (assoc (row "Microphone" [script "toggle-mic"])
                   :icon (if mic? "󰍬" "󰍭") :subtitle (if mic? "on" "off")
                   :toggle mic? :refresh :current :section 1)
            (assoc (row "Talking head" [script "toggle-camera"])
                   :icon "󰖠" :subtitle (if cam? "on" "off")
                   :toggle cam? :refresh :current :section 1)]
           (when (and cam (not cam-up?))
             [(assoc (row "Show talking head" [cam "toggle"])
                     :icon "󰖠" :subtitle "drag anywhere · right-click for menu" :section 2)])))))

(defn- format-key [key]
  (reduce (fn [s [from to]] (clojure.string/replace s from to)) key
          [["Mod+Shift+Ctrl+Alt+" "✦"] ["Mod+" "❖"] ["Shift+" "⇧"]
           ["Control+" "⌃"] ["Ctrl+" "⌃"] ["Alt+" "⌥"] ["XF86" ""]]))

(defn- binding [line]
  (when-let [[_ key opts body]
             (re-find #"^\s*([A-Za-z0-9+_]+)((?:\s+[a-z-]+=(?:\x22[^\x22]*\x22|\S+))*)\s*\{(.*)\}\s*$" line)]
    (let [title (second (re-find #"hotkey-overlay-title=\x22([^\x22]*)\x22" opts))
          action (second (re-find #"^\s*([a-z-]+)" body))
          program (second (re-find #"^\s*spawn\s+\x22([^\x22]+)\x22" body))
          desc (or (text title)
                   (when program (last (clojure.string/split program "/")))
                   (when action (clojure.string/trim (clojure.string/replace body #"[-;]" " "))))]
      (when desc
        {:icon "󰌌" :label (str (format-key key) "  " desc) :search key :action nil}))))

(defn- keybindings [io dotfiles]
  (first-by :search
            (keep binding
                  (mapcat (fn [file] (lines ((:read io) (str dotfiles "/niri/.config/niri/" file))))
                          ["mybinds.kdl" "base-binds.kdl"]))))

(defn- enabled? [s]
  (contains? #{"on" "true" "enabled"} (clojure.string/lower-case (clojure.string/trim s))))

(defn dnd-row [on]
  (assoc (row (str "Do not disturb: " (if on "On" "Off"))
              ["noctalia" "msg" "notification-dnd-toggle"])
         :icon (if on "󰂛" "󰂚") :search "dnd" :status :dnd))

(defn- caffeine? [run]
  (some (fn [s] (and (clojure.string/includes? s "noctalia") (re-find #"\bidle\b.*\bCaffeine\b" s)))
        (lines (run inhibit-command))))

(defn- vpn? [run]
  (clojure.string/starts-with? (clojure.string/trim (run vpn-command)) "Connect"))

(defn- connect [run]
  (let [link (fn [label icon menu cmd hint]
               (let [on (enabled? (run (radio-command cmd)))]
                 {:label (str label ": " (if on "On" "Off")) :icon icon
                  :action {:menu menu} :hint hint :alt-hint (if on "turn off" "turn on")
                  :alt-action {:argv ["noctalia" "msg" (str cmd "-toggle")]}}))
        vpn (vpn? run)]
    [(link "Wi-Fi" "󰖩" :wifi "wifi" "show networks")
     (link "Bluetooth" "󰂯" :bluetooth "bluetooth" "show devices")
     (assoc (row (if vpn "Mullvad: Connected" "Mullvad: Off")
                 ["mullvad" (if vpn "disconnect" "connect")]) :icon "󰦝")
     {:label "Tailscale" :icon "󰖂" :action {:menu :tailscale}}]))

(defn- cast-item [io bin]
  (let [dir (str (or (text ((:env io) "XDG_RUNTIME_DIR")) "/tmp") "/noctalia-cast-mirror/")
        script (str bin "menu/cast.clj")
        mirror (json ((:read io) (str dir "mirror.json")))]
    (if (map? mirror)
      (let [extend (= "extend" (get mirror "kind"))]
        (assoc (row (if extend "Stop extra screen" "Stop mirroring")
                    [script (if extend "extend-stop" "mirror-stop")])
               :icon "󰍺" :subtitle (str "casting " (get mirror "output"))))
      (when (text ((:read io) (str dir "cast.json")))
        (let [cast (json ((:run io) [script "casting"]))]
          (when (get cast "casting")
            (assoc (row "Stop casting" [script "stop"]) :icon "󰓛"
                   :subtitle (clojure.string/join " → " (keep text [(get cast "title") (get cast "device")])))))))))

(defn- transcription [job]
  (when-let [[_ dir file] (re-matches #"(/.*)/([^/]+)" (or (text (:file job)) ""))]
    (assoc (row (str "Transcribing " file
                     (when (number? (:progress job)) (str " · " (:progress job) "%")))
                ["xdg-open" dir])
           :icon "󰔟" :hint "open recording folder"
           :subtitle (clojure.string/join " · " (keep text ["local" (:language job) (:phase job)])))))

(defn- live [io bin]
  ;; A missing optional service shouldn't hide the other stop actions.
  (let [run (fn [args] (try (or ((:run io) args) "") (catch _ "")))
        script (record-bin (:env io))
        cam (camera-bin (:env io))
        status (recorder-status run script)
        items [(stop-recording status script)
               (stop-camera (and cam (camera-running? io)) cam)
               (try (cast-item io bin) (catch _ nil))
               (when (= "active" (clojure.string/trim (run backup-command)))
                 (assoc (row "Stop backup" [(str bin "menu/sync_status.clj") "backup-stop"])
                        :icon "󰁯" :subtitle "backup running"))
               (when (enabled? (run dnd-command))
                 (assoc (dnd-row true) :label "Turn off Do not disturb" :subtitle "notifications hidden"))
               (when (caffeine? run)
                 (assoc (row "Turn off Caffeine" ["noctalia" "msg" "caffeine-disable"])
                        :icon "󰅶" :subtitle "keeping awake"))
               (when (vpn? run)
                 (assoc (row "Disconnect Mullvad" ["mullvad" "disconnect"])
                        :icon "󰦝" :subtitle "VPN connected"))]]
    (mapv (fn [item] (assoc item :live true :section 0))
          (concat (keep identity items) (keep transcription (:transcriptions status))))))

(defn- accounts [run script]
  (let [profiles (get (json (run [script "profiles"])) "profiles" [])]
    (conj (vec (keep (fn [p] (when-let [name (text (get p "name"))]
                               (row (str "Switch to " (or (text (get p "email")) name))
                                    [script "switch" name]))) profiles))
          (row "Add account" ["kitty" script "login"]))))

(defn- clipboard-rows [run cb]
  (if-not cb
    [{:icon "󰨸" :label "Clipboard binary not built" :subtitle "run enchant/build" :action nil}]
    (do
      (run [cb "ensure-watch"])
      (let [items (try (let [v (read-string (run [cb "list" "--edn"]))]
                         (if (vector? v) v []))
                       (catch _ []))]
        (if (empty? items)
          [{:icon "󰨸" :label "Clipboard history is empty"
            :subtitle "watcher is active — copy something" :action nil}]
          (conj (mapv (fn [{:keys [id mime preview age]}]
                        (assoc (row (or (text preview) "(empty)") [cb "paste" id])
                               :icon (if (and (string? mime) (clojure.string/starts-with? mime "image/")) "󰋩" "󰨸")
                               :subtitle (or (text age) "")
                               :preview (str "clipboard:" id)
                               :hint "paste"
                               :alt-action {:argv [cb "delete" id]}
                               :alt-hint "delete"
                               :alt-refresh :current))
                      items)
                (assoc (row "Clear clipboard history" [cb "clear"])
                       :icon "󰃢" :subtitle "remove all entries"
                       :section 1 :refresh :current)))))))

(def aliases
  {:windows/list :windows :wifi/networks :wifi :connect/status :connect
   :bluetooth/devices :bluetooth :sound/devices :sound :appearance/themes :look
   :focus/status :focus :record/status :record :clipboard/history :clipboard
   :claude/accounts :claude :keys/bindings :keybindings
   :mail/accounts :mail-auth :power-profiles :power-profile :tailscale/networks :tailscale})

(defn rows-with [io provider]
  (let [run (:run io)
        home ((:env io) "HOME")
        dotfiles (or (text ((:env io) "CLONCHER_DOTFILES")) (str home "/dotfiles"))
        bin (bin-dir (:env io))
        ambient (str bin "menu/ambient.clj")]
    (case (get aliases provider provider)
      :apps (app-rows io (app-paths io home))
      :windows (windows run)
      :projects (projects io home)
      :files (if (text home) (files run home (:file-search io)) [])
      :wifi (wifi run)
      :bluetooth (bluetooth run)
      :tailscale (tailnets run)
      :connect (connect run)
      :sound (sound run)
      :keybindings (keybindings io dotfiles)
      :live (live io bin)
      :look [(row "Switch to light" [ambient "set" "light"])
             (row "Switch to dark" [ambient "set" "dark"])
             (row "Theme settings" ["noctalia" "msg" "settings-open" "appearance"])]
      :focus [(dnd-row (enabled? (run dnd-command)))
              (radio "Caffeine" "󰅶" (caffeine? run) "caffeine-toggle")]
      :record (recording io run (record-bin (:env io)) (camera-bin (:env io)))
      :clipboard (clipboard-rows run (clipboard-bin (:env io)))
      :claude (accounts run (str bin "menu/claude_account.clj"))
      :mail-auth (vec (keep (fn [a] (when-let [name (text (get a "account"))]
                                      (row (str "Authorize " name) ["kitty" (str bin "email.clj") "authorize" name])))
                            (get (json ((:read io) (str home "/.cache/mail-sync/status.json"))) "accounts" [])))
      :power-profile [(row "Performance" ["powerprofilesctl" "set" "performance"])
                      (row "Balanced" ["powerprofilesctl" "set" "balanced"])
                      (row "Power saver" ["powerprofilesctl" "set" "power-saver"])]
      [])))

(defn rows [provider]
  (try (rows-with desktop provider) (catch _ [])))
