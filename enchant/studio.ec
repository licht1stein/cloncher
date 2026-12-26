(ns studio
  "Live Surface + Wand dev studio for Cloncher.
   Run with: ec run -I enchant enchant/studio.ec
   Opens a local Surface web UI with Wand feedback pins and attaches .enchant/wand/realm.sock."
  (:require [surface :as s]
            [dev.wand :as wand]
            [catalog :as catalog]
            [matching :as matching]
            [scene :as scene]
            [screenshot-logic :as shot]
            [clojure.string :as str]))

(defonce config
  (let [user-cfg (str (ec.sys/env "HOME") "/.config/cloncher/config.edn")
        path (or (ec.sys/env "CLONCHER_CONFIG")
                 (if (ec.io.files/file? user-cfg) user-cfg "resources/cloncher/default.edn"))]
    (catalog/load-config path)))

(defonce state
  (atom {:tab :launcher
         :menu-stack [:main]
         :query ""
         :selected 0
         :shot-tool :arrow
         :shot-color 0
         :shot-stamps 1}))

(defn- current-menu-id [st]
  (peek (:menu-stack st)))

(defn- menu-items [menu-id]
  (let [menu (get-in config [:menus menu-id])]
    (vec (keep (fn [item]
                 (when (:label item)
                   {:label (:label item)
                    :icon (or (:icon item) "•")
                    :subtitle (or (:subtitle item) "")
                    :shortcut (or (:key item) "")
                    :action (:action item)}))
               (:items menu)))))

(defn- all-searchable-items []
  (vec (for [[mid menu] (:menus config)
             :when (not= false (:searchable? menu))
             item (:items menu)
             :when (:label item)]
         {:label (:label item)
          :icon (or (:icon item) "•")
          :subtitle (or (:subtitle item) (or (:title menu) (name mid)))
          :shortcut (or (:key item) "")
          :action (:action item)
          :path (or (:title menu) (name mid))})))

(defn- visible-rows [st]
  (let [q (str/trim (:query st))]
    (if (seq q)
      (vec (take 14 (matching/rank q (all-searchable-items))))
      (menu-items (current-menu-id st)))))

(defn- theme-css []
  (let [bg (get scene/colors "terminal_background" "#0a1512")
        fg (get scene/colors "terminal_foreground" "#dae5df")
        sel-bg (get scene/colors "terminal_selection_bg" "#344c42")
        muted (get scene/colors "terminal_bright_black" "#80968e")
        surf (get scene/colors "surface_container_low" "#1f2c27")
        outline (get scene/colors "outline_variant" "#344c42")
        primary (get scene/colors "primary" "#b9d65b")
        on-primary (get scene/colors "on_primary" "#233600")]
    (str "body{margin:0;background:" bg ";color:" fg ";font-family:'JetBrainsMono Nerd Font','JetBrains Mono',monospace;}"
         ".studio-shell{max-width:740px;margin:48px auto;padding:0 20px;}"
         ".studio-tabs{display:flex;gap:8px;margin-bottom:18px;align-items:center;}"
         ".tab-btn{background:" surf ";color:" fg ";border:1px solid " outline ";border-radius:10px;padding:8px 14px;font:inherit;font-size:13px;cursor:pointer;}"
         ".tab-btn.active{background:" primary ";color:" on-primary ";border-color:" primary ";font-weight:700;}"
         ".studio-badge{margin-left:auto;font-size:12px;color:" muted ";}"
         ".panel{background:" bg ";border:1px solid " outline ";border-radius:16px;overflow:hidden;box-shadow:0 20px 60px rgba(0,0,0,.45);}"
         ".search-bar{display:flex;align-items:center;gap:10px;padding:14px 18px;border-bottom:1px solid " outline ";background:" surf ";}"
         ".prompt{color:" primary ";font-weight:700;}"
         ".search-input{flex:1;background:transparent;border:0;outline:none;color:" fg ";font:inherit;font-size:15px;}"
         ".crumb{font-size:12px;color:" muted ";background:" bg ";border:1px solid " outline ";border-radius:6px;padding:3px 8px;cursor:pointer;}"
         ".rows{padding:6px;}"
         ".row{display:flex;align-items:center;gap:12px;padding:10px 14px;border-radius:10px;cursor:pointer;transition:background .08s;}"
         ".row.selected{background:" sel-bg ";}"
         ".row-icon{width:22px;text-align:center;color:" primary ";font-size:15px;}"
         ".row-main{flex:1;min-width:0;}"
         ".row-label{font-size:14px;font-weight:600;color:" fg ";}"
         ".row-sub{font-size:12px;color:" muted ";margin-left:8px;}"
         ".row-key{font-size:11px;color:" muted ";background:" surf ";border:1px solid " outline ";border-radius:6px;padding:2px 7px;}"
         ".empty{padding:28px;text-align:center;color:" muted ";font-size:13px;}"
         ".shot-stage{padding:24px;display:flex;flex-direction:column;gap:18px;}"
         ".shot-toolbar{display:flex;flex-wrap:wrap;align-items:center;justify-content:center;gap:6px;background:" surf ";border:1px solid " outline ";border-radius:12px;padding:7px 10px;}"
         ".shot-btn{min-width:36px;height:32px;display:inline-flex;align-items:center;justify-content:center;background:" bg ";color:" fg ";border:1px solid " outline ";border-radius:8px;padding:0 10px;font:inherit;font-size:16px;cursor:pointer;}"
         ".shot-btn.active{background:" primary ";color:" on-primary ";border-color:" primary ";font-weight:700;}"
         ".shot-sep{width:1px;height:22px;background:" outline ";margin:0 4px;}"
         ".color-dot{width:22px;height:22px;border-radius:999px;border:2px solid transparent;cursor:pointer;}"
         ".color-dot.active{border-color:#ffffff;transform:scale(1.1);}"
         ".shot-preview{position:relative;height:260px;border-radius:12px;border:1px solid " outline ";background:linear-gradient(135deg,#121d1a,#192824);padding:20px;display:flex;align-items:center;justify-content:center;}"
         ".textbox-sample{background:#11161ae6;border-radius:10px;padding:10px 16px;color:#ffffff;font-weight:700;font-size:15px;box-shadow:0 4px 14px rgba(0,0,0,.4);}")))

(defn- launcher-view [st]
  (let [rows (visible-rows st)
        sel (min (max 0 (:selected st)) (max 0 (dec (count rows))))
        menu-id (current-menu-id st)
        title (or (get-in config [:menus menu-id :title]) (name menu-id))]
    [:section {:key "launcher-panel" :class "panel"}
     [:div {:key "search-bar" :class "search-bar"}
      [:span {:class "prompt"} "❯"]
      [:input {:key "search-input"
               :class "search-input"
               :type "text"
               :value (:query st)
               :placeholder (str "Search " title "...")
               :on-input [:query/change {}]}]
      (when (> (count (:menu-stack st)) 1)
        [:button {:key "back-btn" :class "crumb" :on-click [:menu/back {}]} "← Back"])
      [:span {:key "count-badge" :class "crumb"} (str (count rows) " items")]]
     [:div {:key "rows" :class "rows"}
      (if (empty? rows)
        [:div {:key "empty" :class "empty"} "No matching items"]
        (vec (map-indexed
               (fn [idx row]
                 [:div {:key (str "row-" idx)
                        :class (if (= idx sel) "row selected" "row")
                        :on-click [:row/activate {:idx idx}]}
                  [:span {:class "row-icon"} (:icon row)]
                  [:div {:class "row-main"}
                   [:span {:class "row-label"} (:label row)]
                   (when (seq (:subtitle row))
                     [:span {:class "row-sub"} (:subtitle row)])]
                  (when (seq (:shortcut row))
                    [:span {:class "row-key"} (:shortcut row)])])
               rows)))]]))

(defn- annotator-view [st]
  (let [active-col (:hex (nth shot/palette (:shot-color st)))]
    [:section {:key "annotator-panel" :class "panel"}
     [:div {:class "shot-stage"}
      [:div {:key "shot-preview" :class "shot-preview"}
       [:div {:key "textbox-sample"
              :class "textbox-sample"
              :style (str "border:2px solid " active-col ";")}
        (str "Tool: " (name (:shot-tool st)) " · Stamp #" (:shot-stamps st))]]
      [:div {:key "shot-toolbar" :class "shot-toolbar"}
       (vec (for [btn shot/toolbar-buttons
                  :when (= :tool (:kind btn))]
              (let [t (:tool btn)
                    lbl (if (= :stamp t) (str (:label btn) (:shot-stamps st)) (:label btn))]
                [:button {:key (str "tool-" (name t))
                          :title (:title btn)
                          :aria-label (:title btn)
                          :class (if (= t (:shot-tool st)) "shot-btn active" "shot-btn")
                          :on-click [:shot/tool {:tool t}]}
                 lbl])))
       [:span {:key "sep-1" :class "shot-sep"}]
       (vec (map-indexed
              (fn [idx c]
                [:button {:key (str "col-" idx)
                          :title (:name c)
                          :aria-label (:name c)
                          :class (if (= idx (:shot-color st)) "color-dot active" "color-dot")
                          :style (str "background:" (:hex c) ";")
                          :on-click [:shot/color {:idx idx}]}
                 ""])
              shot/palette))
       [:span {:key "sep-2" :class "shot-sep"}]
       (vec (for [btn shot/toolbar-buttons
                  :when (= :action (:kind btn))]
              [:button {:key (name (:id btn))
                        :title (:title btn)
                        :aria-label (:title btn)
                        :class (if (= :save (:action btn)) "shot-btn active" "shot-btn")}
               (:label btn)]))]]]))

(defn view [_]
  (let [st @state]
    [:main {:key "cloncher-studio" :class "studio-shell"}
     [:nav {:key "studio-tabs" :class "studio-tabs"}
      [:button {:key "tab-launcher"
                :class (if (= :launcher (:tab st)) "tab-btn active" "tab-btn")
                :on-click [:tab/switch {:tab :launcher}]}
       "Launcher"]
      [:button {:key "tab-annotator"
                :class (if (= :annotator (:tab st)) "tab-btn active" "tab-btn")
                :on-click [:tab/switch {:tab :annotator}]}
       "Screenshot Annotator"]
      [:span {:key "studio-badge" :class "studio-badge"} "Cloncher Surface + Wand"]]
     (if (= :launcher (:tab st))
       (launcher-view st)
       (annotator-view st))]))

(def intents
  {:tab/switch
   (fn [_ {:keys [tab]} _]
     (swap! state assoc :tab tab)
     {})

   :query/change
   (fn [_ {:keys [value]} _]
     (swap! state assoc :query (or value "") :selected 0)
     {})

   :menu/back
   (fn [_ _ _]
     (swap! state (fn [st]
                    (if (> (count (:menu-stack st)) 1)
                      (assoc st :menu-stack (pop (:menu-stack st)) :query "" :selected 0)
                      st)))
     {})

   :row/activate
   (fn [_ {:keys [idx]} _]
     (let [st @state
           rows (visible-rows st)
           row (when (and (integer? idx) (>= idx 0) (< idx (count rows))) (nth rows idx))
           submenu (get-in row [:action :menu])]
       (if (and submenu (get-in config [:menus submenu]))
         (swap! state (fn [s]
                        (assoc s :menu-stack (conj (:menu-stack s) submenu)
                                 :query "" :selected 0)))
         (swap! state assoc :selected (or idx 0))))
     {})

   :shot/tool
   (fn [_ {:keys [tool]} _]
     (swap! state assoc :shot-tool tool)
     {})

   :shot/color
   (fn [_ {:keys [idx]} _]
     (swap! state assoc :shot-color idx)
     {})})

(defn start! []
  (let [port (or (try (parse-long (ec.sys/env "CLONCHER_STUDIO_PORT")) (catch _ nil)) 4180)
        server (s/serve! {:id :cloncher-studio
                          :title "Cloncher Studio"
                          :view view
                          :style (fn [_] (theme-css))
                          :intents intents
                          :host "127.0.0.1"
                          :port port
                          :wand true
                          :review (fn [session] (or (:route session) (name (:tab @state))))
                          :targets [:web]
                          :source-file "enchant/studio.ec"})]
    (wand/serve! server)
    (println (str "Cloncher Surface Studio live at " (:url server) " (Wand realm attached)"))
    server))

(when (= (ec.sys/env "CLONCHER_STUDIO_LIB") nil)
  (start!)
  (loop []
    (ec.system.process/sleep 60000)
    (recur)))
