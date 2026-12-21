(ns providers-test
  (:require [providers :as p]))

;; ec run -I enchant enchant/providers_test.ec
(defn check [expected actual]
  (when (not= expected actual)
    (throw (str "Expected " (pr-str expected) ", got " (pr-str actual)))))

(defn mock-read [path]
  (case path
    "/user/applications/a.desktop" "[Desktop Entry]\nType=Application\nName=Zed = Edit\nIcon=dev.zed.Zed\nOnlyShowIn=niri;\n[Desktop Action New]\nName=New\nIcon=wrong"
    "/user/applications/b.desktop" "[Desktop Entry]\nHidden=true"
    "/system/applications/b.desktop" "[Desktop Entry]\nType=Application\nName=Masked"
    "/system/applications/c.desktop" "[Desktop Entry]\nType=Application\nName=Invisible\nNotShowIn=niri;"
    "/system/applications/d.desktop" "[Desktop Entry]\nType=Application\nName=Audio"
    "/home/me/dotfiles/niri/.config/niri/mybinds.kdl" "Mod+K hotkey-overlay-title=\"Show keys\" { spawn \"app\"; }\nMod+Shift+Ctrl+Alt+T { spawn \"/bin/kitty\"; }"
    "/home/me/dotfiles/niri/.config/niri/base-binds.kdl" "Mod+K { quit; }\n// Mod+T { quit; }\nMod+Shift+Left { move-column-left; }"
    "/home/me/.emacs.d/projects" "((\"~/two words/\") (\"/home/me/abc\") (\"~/abc/\") (\"~/old\") (\"~/gone\"))"
    "/home/me/.local/state/launcher/projects.json" "{\"projects\":[{\"root\":\"~/old\",\"forgotten\":true},{\"root\":\"~/two words\",\"pinned\":true}]}"
    "/home/me/.cache/mail-sync/status.json" "{\"accounts\":[{\"account\":\"work\"}]}"
    ""))

(defn mock-run [args]
  (case (first args)
    "fd" (case (last args)
           "/user/applications/" (str "/user/applications/a.desktop" (char 0) "/user/applications/b.desktop")
           "/system/applications/" (str "/system/applications/b.desktop" (char 0) "/system/applications/c.desktop" (char 0) "/system/applications/d.desktop")
           "/home/me" (str "/home/me/a file" (char 0) "/home/me/x\ny" (char 0)))
    "niri" "[{\"id\":1,\"is_focused\":true,\"app_id\":\"Editor\"},{\"id\":2,\"title\":\"Notes\"},{\"id\":3,\"app_id\":\"cloncher.launcher\"},{\"id\":4,\"focus_timestamp\":{\"secs\":30},\"title\":\"Browser\"},{\"id\":\"invalid\"}]"
    "nmcli" "Cafe: Free\n\nCafe: Free\n$Home\\net\n"
    "bluetoothctl" "Device 01:23:45:67:89:AB My Keyboard\n"
    "busctl" ""
    "noctalia" "enabled"
    "mullvad" "Disconnected"
    "tailscale" "[{\"id\":\"12ab\",\"tailnet\":\"office\"}]"
    "pactl" (if (= "sinks" (last args)) "[{\"name\":\"speaker\"}]" "[{\"name\":\"speaker.monitor\"},{\"name\":\"mic\"}]")
    "/home/me/dotfiles/bin/menu/wf_recorder.clj" "{:recording true}"
    "/home/me/dotfiles/bin/menu/claude_account.clj" "{\"profiles\":[{\"name\":\"work\"}]}"
    (throw (str "Unexpected command " args))))

(def io {:read mock-read :run mock-run :dir? (fn [path] (not= path "/home/me/gone"))
         :env (fn [key] (get {"HOME" "/home/me" "XDG_DATA_HOME" "/user"
                              "XDG_DATA_DIRS" "/system" "XDG_CURRENT_DESKTOP" "niri"} key))})
(defn results [k] (p/rows-with io k))
(defn labels [k] (mapv :label (results k)))
(defn argv [k] (get-in (first (results k)) [:action :argv]))

(check ["Audio" "Zed = Edit"] (labels :apps))
(check ["application-x-executable" "dev.zed.Zed"] (mapv :icon (results :apps)))
(check [true true] (mapv :app? (results :apps)))
(check ["gio" "launch" "/system/applications/d.desktop"] (argv :apps))
(check ["Browser" "Notes" "Editor"] (labels :windows/list))
(check ["󰖯" "󰖯" "󰖯"] (mapv :icon (results :windows/list)))
(check "Editor · current" (:subtitle (last (results :windows/list))))
(check ["niri" "msg" "action" "focus-window" "--id" "4"] (argv :windows))
(check ["★ two words" "abc"] (labels :projects))
(check "/home/me/two words" (last (argv :projects)))
(check ["a file" "x\ny"] (labels :files))
(check ["xdg-open" "/home/me/a file"] (argv :files))
(check ["Cafe: Free" "$Home\\net"] (labels :wifi/networks))
(check ["kitty" "nmcli" "--ask" "device" "wifi" "connect" "Cafe: Free"] (argv :wifi))
(check ["bluetoothctl" "disconnect" "01:23:45:67:89:AB"] (argv :bluetooth/devices))
(check ["Output: speaker" "Input: mic"] (labels :sound/devices))
(check ["tailscale" "switch" "12ab"] (argv :tailscale/networks))
(check "Stop recording" (first (labels :record/status)))
(check ["Switch to work" "Add account"] (labels :claude/accounts))
(check ["Authorize work"] (labels :mail/accounts))
(check :wifi (get-in (first (results :connect/status)) [:action :menu]))
(check ["noctalia" "msg" "wifi-toggle"] (get-in (first (results :connect/status)) [:alt-action :argv]))
(check ["❖K  Show keys" "✦T  kitty" "❖⇧Left  move column left"] (labels :keys/bindings))
(check [] (p/rows-with (assoc io :run (fn [_] "not JSON")) :windows))
(check [] (p/rows :unknown))
(def networks
  (p/rows-with (assoc io :run (fn [args]
                                (if (= "radio" (second args)) "enabled\n"
                                    (str ":Café\\: A\\\\B:AA\\:BB\\:CC\\:DD\\:EE\\:01:90:WPA2:wlan0\n"
                                         "*:Café\\: A\\\\B:AA\\:BB\\:CC\\:DD\\:EE\\:02:50:WPA2:wlan0\n"
                                         ":Open:AA\\:BB\\:CC\\:DD\\:EE\\:03:70::wlan1\n"
                                         ":Invalid:bad:12::wlan0\n")))) :wifi))
(check ["Café: A\\B" "Open" "Wi-Fi: On"] (mapv :label networks))
(check ["connected" "available" nil] (mapv :network networks))
(check ["kitty" "nmcli" "--ask" "device" "wifi" "connect" "AA:BB:CC:DD:EE:03" "ifname" "wlan1"]
       (get-in networks [1 :action :argv]))
(check "connected · 50% · WPA2 · wlan0" (get-in networks [0 :subtitle]))
(check "Café: A\\B" (get-in networks [0 :action :prompt]))
(check ["nmcli" "device" "disconnect" "wlan0"] (get-in networks [0 :action :items 0 :action :argv]))
(check [1 1 2] (mapv :section networks))

(defn device [label address paired connected]
  {"org.bluez.Device1" {"Alias" {"data" label} "Address" {"data" address}
                         "Paired" {"data" paired} "Connected" {"data" connected}}})
(def inventory
  (ec.data.json/encode
   {"data" [{"/org/bluez/hci0" {"org.bluez.Adapter1" {"Powered" {"data" true}}}
             "/org/bluez/hci0/dev_A" (device "Buds" "01:02:03:04:05:06" true false)
             "/org/bluez/hci0/dev_B" (device "Mouse" "01:02:03:04:05:07" true true)
             "/org/bluez/hci0/dev_C" (device "New" "01:02:03:04:05:08" false false)}]}))
(def devices (p/rows-with (assoc io :run (fn [_] inventory)) :bluetooth/devices))
(check ["Bluetooth: On" "Mouse" "Buds" "New"] (mapv :label devices))
(check ["turn off" "disconnect" "connect" "pair and connect"] (mapv :hint devices))
(check ["bluetoothctl" "--timeout" "25" "connect" "/org/bluez/hci0/dev_A"] (get-in devices [2 :action :argv]))
(check ["kitty" "bluetoothctl" "--agent" "KeyboardDisplay" "--timeout" "90" "pair" "/org/bluez/hci0/dev_C"]
       (get-in devices [3 :action :argv]))

(def audio
  (p/rows-with (assoc io :run (fn [args]
                                (case (last args)
                                  "sinks" "[{\"name\":\"usb\",\"description\":\"USB Digital Stereo\"},{\"name\":\"card\",\"mute\":true,\"properties\":{\"device.bus\":\"pci\"},\"active_port\":\"jack\",\"ports\":[{\"name\":\"jack\",\"description\":\"Headphones\"}]}]"
                                  "sources" "[{\"name\":\"mic\"},{\"name\":\"loop\",\"monitor_source\":\"card\"}]"
                                  "get-default-sink" "card\n"
                                  "get-default-source" "mic"))) :sound))
(check ["Output: Headphones" "Switch output to USB" "Input: mic" "Open sound settings"] (mapv :label audio))
(check "unmute sound" (get-in audio [0 :hint]))
(check ["noctalia" "msg" "volume-mute"] (get-in audio [0 :action :argv]))
(check ["pactl" "set-default-sink" "usb"] (get-in audio [1 :action :argv]))
(check ["noctalia" "msg" "mic-mute"] (get-in audio [2 :action :argv]))

(def active
  (p/rows-with
   (assoc io
          :read (fn [path] (if (= path "/tmp/noctalia-cast-mirror/mirror.json")
                             "{\"kind\":\"extend\",\"output\":\"TV\"}" ""))
          :run (fn [args]
                 (case (first args)
                   "systemctl" "active\n"
                   "systemd-inhibit" "noctalia user idle Caffeine block"
                   "mullvad" "Connected to server"
                   "noctalia" "on"
                   "/home/me/dotfiles/bin/menu/wf_recorder.clj"
                   "{:recording true :transcriptions [{:file \"/a b/movie.mp4\" :progress 40}]}")))
   :live))
(check ["Stop recording" "Stop extra screen" "Stop backup" "Turn off Do not disturb"
        "Turn off Caffeine" "Disconnect Mullvad" "Transcribing movie.mp4 · 40%"] (mapv :label active))
(check (argv :record/status) (get-in active [0 :action :argv]))
(check ["xdg-open" "/a b"] (get-in (last active) [:action :argv]))
(check [] (p/rows-with (assoc io :run (fn [_] "")) :live))
(println "Provider tests passed")
