(ns scene (:require [clojure.string :as s] [apps :as apps]))

(def defaults
  {"terminal_background" "#0a1512" "terminal_foreground" "#dae5df"
   "terminal_selection_bg" "#344c42" "terminal_selection_fg" "#b4cbc2"
   "terminal_bright_black" "#80968e" "surface_container_low" "#1f2c27"
   "outline_variant" "#344c42" "primary" "#b9d65b" "on_primary" "#233600"
   "on_surface_variant" "#b4cbc2" "error" "#ffb4ab"})

(defn palette [css]
  (reduce (fn [colors line]
            (let [[_ token value] (re-find #"^\s*@define-color\s+(\w+)\s+(#[0-9a-fA-F]{6})\s*;" line)]
              (if (contains? defaults token) (assoc colors token value) colors)))
          defaults (s/split-lines css)))

(def colors
  (let [xdg (ec.sys/env "XDG_CONFIG_HOME")
        dir (if (seq xdg) xdg (str (ec.sys/env "HOME") "/.config"))]
    (try (palette (slurp (str dir "/launcher/colors.css"))) (catch _ defaults))))

(defn- color [token] (get colors token))
(defn- box [x y w h radius fill] ["box" x y w h radius fill])
(defn- text [x y w size token value]
  ["text" x y w size (color token) (s/replace (str value) #"[\r\n\t\x00]" " ")])

;; Only load visible artwork. Never interpret a desktop Icon field as a
;; path to read: even absolute names are escaped into the local asset cache.
(def icon-cache (atom {}))
(defn- artwork [icon]
  (if (contains? @icon-cache icon) (get @icon-cache icon)
    (let [spans (try (ec.data.json/decode (slurp (apps/icon-path icon)))
                     (catch _ nil))]
      (swap! icon-cache assoc icon spans)
      spans)))

(defn- app-icon [icon label mid selected]
  (if-let [spans (seq (artwork icon))]
    [["icon" 18 (- mid 10) 20 20
      (color (if selected "terminal_selection_bg" "terminal_background")) [icon spans]]]
    [(box 18 (- mid 10) 20 20 5 (color "primary"))
     (text 24 (- mid 7) 14 12 "on_primary" (s/upper-case (or (first (seq label)) "?")))]))

(defn- panel [width height radius]
  [(box 0 0 width height radius (str (color "outline_variant") "ab"))
   (box 1 1 (- width 2) (- height 2) (dec radius) (str (color "terminal_background") "de"))])

(defn- entry [query cursor title y]
  (let [chars (vec (seq query))
        end (min (count chars) (max 0 (or cursor (count chars))))
        start (max 0 (- end 73))
        value (if (seq chars) (s/join "" (subvec chars start)) (str title "…"))]
    [(text 13 (+ y 10) 16 15 "primary" "❯")
     (text 30 (+ y 11) 596 13 (if (seq chars) "terminal_foreground" "terminal_bright_black") value)
     (box (+ 29 (* 8 (- end start))) (+ y 11) 1 18 0 (color "terminal_foreground"))]))

(defn- mode-label [mode title root? query]
  (or (when (or root? (= mode "expression"))
        (some (fn [[prefix label]] (when (s/starts-with? query prefix) label))
              [[">>>" "HISTORY"] [">>" "KITTY HISTORY"] [">" "COMMAND"]
               ["(" "LISP"] ["=" "CALC"]]))
      (when (contains? #{"apps" "files" "projects" "file" "project" "project-add"} mode)
        (s/upper-case (s/replace mode "-" " ")))
      (if root? "" (if (seq title) (s/upper-case title) "PICK"))))

(defn- footer [{:keys [message matches pos query jump codes pending progress]} y mode]
  (let [n (count matches)
        [_ _ _ action alt] (get-in message [8 (get matches pos)])
        error (when (= query (get message 5)) (get message 13))
        hint (cond
               progress "Waiting for scan results…"
               pending "Searching…"
               (seq error) error
               (some? jump) (str "Select label " jump " · Esc cancel")
               (zero? n) "No matches"
               :else (s/join "  " (remove nil? [(when (seq action) (str "↵ " action))
                                                  (when (seq alt) (str "^↵ " alt))
                                                  (when (get message 7) "⌫ back")
                                                  (if (seq codes) ";label select" "↵ select")])))
        badge (if (seq mode) (+ 20 (* 8 (min 24 (count (seq mode))))) 0)
        total (cond
                (= "wifi" (get message 11))
                (let [networks (count (filter #(get-in message [14 % 4]) matches))]
                  (str networks (if (= 1 networks) " network" " networks")))
                (and (= mode "APPS") (> n 0)) (str n "/" (count (get message 3))))
        right (- 630 (* 8 (count total)))]
    (concat [(box 1 y 638 21 10 (str (color "surface_container_low") "78"))]
            (when (seq mode)
              [(box 1 y badge 21 10 (color "primary"))
               (box 1 y badge 11 0 (color "primary"))
               (box 12 y (- badge 11) 21 0 (color "primary"))
               (text 11 (+ y 2) (- badge 18) 13 "on_primary" mode)])
            [(text (+ badge 11) (+ y 2) (- right badge 21) 13
                   (if (seq error) "error" "terminal_bright_black") hint)]
            (when total [(text right (+ y 2) (- 632 right) 13 "terminal_foreground" total)]))))

(defn preview-path [{:keys [mode message matches pos]}]
  (when (contains? #{"files" "clipboard"} mode)
    (get-in message [10 (get matches pos)])))

;; Details and ranking use source indices; shortcuts use unscrolled match positions.
(defn- row [{:keys [message matches pos codes jump progress live-count] :as state} [y commands hits] i]
  (let [index (get matches i)
        prior (when (not= i live-count) (get matches (dec i)))
        [icon label subtitle _ _ section app] (get-in message [8 index])
        previous (get-in message [8 prior])
        network (get-in message [14 index 4])
        ranking (get-in message [14 prior])
        toggle (get-in message [15 index])
        divider (and prior (or (and app (not (get previous 6)))
                               (and (get ranking 1) (not (get-in message [14 index 1])))
                               (not= (boolean network) (boolean (get ranking 4)))))
        gap (cond divider 13 (and prior (> (or section 0) (or (get previous 5) 0))) 1 :else 0)
        top (+ y gap)
        emoji (and (>= i (or live-count 0)) (not network) (not app) (re-find #"[←-⯿🀀-🫿]" (str icon)))
        height (cond app 27 emoji 41 :else 24)
        mid (+ top (quot height 2))
        selected (= i pos)
        busy (and selected progress)
        code (or (get codes i) "")
        prefix (or jump "")
        suffix (when (s/starts-with? code prefix) (subs code (count prefix)))
        preview (preview-path state)
        edge (if preview 362 626)
        toggle? (some? toggle)
        sw-w 30
        sw-x (- edge 34 sw-w)
        right-pad (if toggle? (+ 44 sw-w) 40)
        sub-width (min (if preview 96 (if toggle? 220 288)) (* 8 (count (seq subtitle))))
        left (- edge right-pad sub-width)
        background (if selected (conj commands (box 6 top (+ edge 2) height 5 (color "terminal_selection_bg")))
                       commands)
        switch-cmds (when toggle?
                      (if toggle
                        [(box sw-x (- mid 8) sw-w 16 8 (color "primary"))
                         (box (+ sw-x 16) (- mid 6) 12 12 6 (color "on_primary"))]
                        [(box sw-x (- mid 8) sw-w 16 8 (color "outline_variant"))
                         (box (inc sw-x) (- mid 7) (- sw-w 2) 14 7
                              (color (if selected "terminal_selection_bg" "surface_container_low")))
                         (box (+ sw-x 2) (- mid 6) 12 12 6 (color "terminal_bright_black"))]))]
    [(+ top height)
     (into (if (and app (not busy)) (into background (app-icon icon label mid selected)) background)
           (concat
             (remove nil?
               [(when divider (box 14 (+ y 6) (- edge 14) 1 0 (str (color "outline_variant") "ab")))
                (cond busy ["spinner" 28 mid 6 2 0 (color "primary")]
                      (and (not app) (seq icon))
                      (text (if emoji 14 21) (- mid (if emoji 17 11)) 32 (if emoji 26 16) "primary" icon))
                (text 53 (- mid 9) (- left 62) 13
                      (cond (= network "connected") "primary"
                            selected "terminal_selection_fg" :else "terminal_foreground")
                      (or busy label (get-in message [3 index])))
                (when (seq subtitle) (text left (- mid 9) (+ sub-width 2) 13 "terminal_bright_black" subtitle))
                (when (seq suffix)
                  (let [w (min 32 (+ 2 (* 6 (count (seq suffix)))))]
                    (text (- edge w) (- mid 7) w 10 "terminal_bright_black" suffix)))])
             switch-cmds))
     (conj hits [top (+ top height) i])]))

(defn- layout [{:keys [matches pos live-count message query pending] :as state}]
  ;; Keep the whole main menu and all active transient/live rows visible.
  ;; Only search results and submenus use a nine-row page.
  (let [n (count matches) live (or live-count 0) pos (or pos 0)
        [end actions hits] (reduce (partial row state) [6 [] []] (range 0 live))
        extra (if (pos? live) (+ end 6) 0)
        above (if (pos? live)
                (conj actions (box 14 (dec extra) 612 1 0 (str (color "outline_variant") "ab")))
                actions)
        main? (and (= "pick" (first message)) (some? (get message 2))
                   (or pending (empty? (s/trim query))))
        start (if main? live (max live (min (- n 9) (- pos 4))))]
    (conj (reduce (partial row state) [(+ extra 40) above hits]
                  (range start (if main? n (min n (+ start 9))))) extra)))

(defn hit [state x y]
  (when (and (>= x 6) (< x (if (preview-path state) 370 634)))
    (some (fn [[top bottom i]] (when (and (>= y top) (< y bottom)) i))
          (nth (layout state) 2))))

;; Wrap by codepoint, keeping the insertion point visible on a six-line page.
(defn- note-lines [draft cursor]
  (let [chars (vec (seq draft))]
    (loop [i 0 start 0 lines [] caret nil]
      (let [ch (get chars i)
            wrap (= 66 (- i start))
            caret (if (and (= i cursor) (not wrap)) [(count lines) (- i start)] caret)]
        (if (or wrap (= ch "\n") (nil? ch))
          (let [lines (conj lines (s/join "" (subvec chars start i)))
                next-i (if wrap i (inc i))]
            (if (and (nil? ch) (not wrap)) [lines caret]
              (recur next-i next-i lines caret)))
          (recur (inc i) start lines caret))))))

(defn- note [{:keys [message query cursor]}]
  (let [draft (or query (get message 1) "")
        error (get message 2)
        n (count (seq draft))
        [lines [line col]] (note-lines draft (min n (max 0 (or cursor n))))
        start (max 0 (- line 5))
        words (count (re-seq #"\S+" draft))]
    ["frame" 720 232
     (vec (concat (panel 720 232 22)
                  [(box 18 14 28 28 8 (color "primary"))
                   (text 25 17 20 16 "on_primary" "")
                   (text 56 18 300 15 "terminal_foreground" "Scratchpad")]
                  (map-indexed (fn [i value] (text 22 (+ 47 (* i 24)) 676 17 "terminal_foreground" value))
                               (take 6 (drop start lines)))
                  [(box (+ 21 (* 10 col)) (+ 47 (* 24 (- line start))) 2 22 0 (color "primary"))
                   (box 1 192 718 39 19 (str (color "terminal_background") "78"))
                   (text 22 203 528 12 (if (seq error) "error" "terminal_bright_black")
                         (if (seq error) error (str words (if (= words 1) " word" " words"))))
                   (text 566 203 140 12 "on_surface_variant" "Ctrl Enter  save")]))]))

(defn- preview-pane [path [loaded detail lines image] line]
  (let [ready (= path loaded)]
    (concat [(box 373 40 259 300 8 (color "surface_container_low"))
             (text 384 48 237 12 "on_surface_variant" (if ready detail "Loading preview…"))]
            (when ready
              (if (seq image) image
                (mapcat (fn [[i value]]
                          [(text 383 (+ 73 (* i 16)) 20 11 "terminal_bright_black" (str (+ line i 1)))
                           (text 405 (+ 73 (* i 16)) 217 11 "terminal_foreground" value)])
                        (map-indexed vector (take 16 (drop line lines)))))))))

(defn frame [{:keys [message matches pos query cursor mode] :as state}]
  (if (= mode "note") (note state)
    (let [input (= mode "input")
          root (some? (get message 2))
          title (s/trim (s/replace (str (get message 1)) #"…+$" ""))
          placeholder (cond root "Search" (seq title) title :else "Filter")
          [bottom rows _ extra] (layout state)
          path (preview-path state)
          bottom (if path (max 346 bottom) bottom)
          height (if input 41 (+ bottom 22))
          frame ["frame" 640 height
                 (vec (concat (panel 640 height 12) (entry query cursor placeholder extra)
                              (when-not input
                                (concat rows
                                        (when path (preview-pane path (:sample state) (or (:line state) 0)))
                                        (footer state bottom (mode-label mode title root query))))))]]
      (if (pos? extra) (conj frame extra) frame))))
