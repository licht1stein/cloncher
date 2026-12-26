(ns record-test (:require [record-logic :as logic] [clojure.string :as s]))

;; Directory expansion & default recording paths
(assert (= "/home/me/Videos/2026-12-22_12-00-00.mp4"
           (logic/default-recording-path "/home/me" "2026-12-22_12-00-00" "mp4")))
(assert (= "/home/me/Captures/2026-12-22_12-00-00.mp3"
           (logic/default-recording-path "/home/me" "~/Captures/" "2026-12-22_12-00-00" "mp3")))

;; Safe rename keeps parent dir and extension, prepends YYYY-MM-DD_ date prefix, strips path separators
(assert (= "/home/me/Videos/2026-12-22_demo-call.mp4"
           (logic/named-path "/home/me/Videos/2026-12-22_12-00-00.mp4" "demo/call")))
(assert (= "/home/me/Videos/2026-12-22_demo.mp4"
           (logic/named-path "/home/me/Videos/2026-12-22_12-00-00.mp4" "demo.mp4")))
(assert (= "/home/me/Videos/2026-12-22_demo.mp4"
           (logic/named-path "/home/me/Videos/2026-12-22_12-00-00.mp4" "2026-12-22_demo")))
(assert (= "/home/me/Videos/2026-12-22_12-00-00.mp4"
           (logic/named-path "/home/me/Videos/2026-12-22_12-00-00.mp4" "  ")))
(assert (= "/home/me/Videos/2026-12-22_12-00-00.mp4"
           (logic/named-path "/home/me/Videos/2026-12-22_12-00-00.mp4" "..")))

;; wf-recorder arg builder
(assert (= ["-o" "DP-1" "-f" "/tmp/a.mp4"]
           (logic/build-recording-args {:output "DP-1" :filename "/tmp/a.mp4"})))
(assert (= ["-o" "DP-1" "-f" "/tmp/a.mp4" "-g" "10,20 300x200" "--audio=wf_recorder_mix.monitor"]
           (logic/build-recording-args {:output "DP-1" :filename "/tmp/a.mp4"
                                        :geometry "10,20 300x200"
                                        :mic-source "wf_recorder_mix.monitor"})))

;; Playback monitor routing excludes mix sink and easyeffects
(let [sinks [{"index" 1 "name" "alsa_out" "monitor_source" "alsa_out.monitor"}
             {"index" 2 "name" "wf_recorder_mix" "monitor_source" "wf_recorder_mix.monitor"}]
      streams [{"sink" 1 "properties" {"application.name" "Firefox"}}
               {"sink" 2 "properties" {"application.name" "easyeffects"}}]]
  (assert (= #{"alsa_out.monitor"} (logic/playback-monitors sinks streams "alsa_out"))))

;; Module short-list parsing
(let [mods "12\tmodule-loopback\tsource=alsa_out.monitor sink=wf_recorder_mix_playback latency_msec=20\n13\tmodule-null-sink\tsink_name=wf_recorder_mix\n"]
  (assert (= {"alsa_out.monitor" "12"} (logic/parse-output-monitor-modules mods)))
  (assert (= ["12" "13"] (logic/mix-module-indices mods))))

;; Niri window geometry (floating / explicit tile_pos)
(let [win {"id" 7 "workspace_id" 2
           "layout" {"tile_pos_in_workspace_view" [100 50]
                     "window_offset_in_tile" [4 4]
                     "window_size" [800 600]
                     "tile_size" [808 608]}}
      ws [{"id" 2 "output" "DP-1"}]
      outs {"DP-1" {"logical" {"x" 0 "y" 0 "width" 1920 "height" 1080}}}]
  (assert (= {:output "DP-1" :geometry "104,54 800x600"}
             (logic/window-geometry win ws outs [win]))))

;; Speaker diarization parsing, attribution, and formatting
(let [turns (logic/parse-speaker-turns "0.00 -- 2.50 speaker_0\n2.60 -- 5.00 speaker_1\n")]
  (assert (= 2 (count turns)))
  (assert (= 0 (logic/segment-speaker turns 0.2 1.8)))
  (assert (= 1 (logic/segment-speaker turns 3.0 4.5)))
  (let [out (logic/speaker-transcript turns
              [{:start 0.2 :end 1.8 :speaker 0 :text "Hello"}
               {:start 2.0 :end 2.4 :speaker 0 :text "world."}
               {:start 3.0 :end 4.5 :speaker 1 :text "Hi there."}])]
    (assert (s/includes? out "[00:00:00] [Speaker 1]\nHello world."))
    (assert (s/includes? out "[00:00:03] [Speaker 2]\nHi there."))))

;; Whisper progress & CLI parsing
(assert (= 42 (logic/whisper-progress "whisper_print_progress_callback: progress =  42%")))
(assert (= {:cmd "region" :edn? false :mic? true :camera? true :mic-device nil :dir "/tmp/v"
            :file nil :has-audio? false :language nil :speakers nil}
           (logic/parse-args ["region" "--mic" "--camera" "--dir" "/tmp/v"])))
(assert (= {:cmd "window" :edn? false :mic? false :camera? false :mic-device nil :dir nil
            :file nil :has-audio? false :language nil :speakers nil}
           (logic/parse-args ["window" "--no-mic" "--no-camera"])))

;; Virtual output & background workspace recording laws
(let [outs {"DP-1" {"name" "DP-1" "modes" []}
            "Virtual-1" {"name" "Virtual-1"
                         "modes" [{"width" 1920 "height" 1080 "refresh_rate" 60000}]}}
      virt (logic/virtual-output outs)]
  (assert (= "Virtual-1" (get virt "name")))
  (assert (= ["output" "Virtual-1" "mode" "1920x1080@60.000"]
             (logic/virtual-mode-args virt 1920 1080)))
  (assert (= ["output" "Virtual-1" "custom-mode" "2560x1440@60"]
             (logic/virtual-mode-args virt 2560 1440))))

(let [ws [{"idx" 2 "name" "work" "output" "DP-1" "is_focused" false}
          {"idx" 1 "name" nil "output" "DP-1" "is_focused" true}]
      items (logic/workspace-picker-items ws)]
  (assert (= "1" (:ref (first items))))
  (assert (= "work" (:ref (second items))))
  (assert (s/includes? (:label (first items)) "current")))

(assert (= [["niri" "msg" "action" "move-workspace-to-monitor" "--reference" "work" "DP-1"]
            ["niri" "msg" "output" "Virtual-1" "off"]]
           (logic/workspace-restore-cmds {:workspace-ref "work"
                                          :origin-output "DP-1"
                                          :virtual-output "Virtual-1"})))
(assert (= [] (logic/workspace-restore-cmds {:workspace-ref "work"
                                             :origin-output "DP-1"
                                             :virtual-output "DP-1"})))

(println "record tests passed")
