(ns scene (:require [clojure.string :as s]))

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

(defn- panel [width height radius]
  [(box 0 0 width height radius (str (color "outline_variant") "ab"))
   (box 1 1 (- width 2) (- height 2) (dec radius) (str (color "terminal_background") "de"))])

(defn- entry [query cursor title]
  (let [chars (vec (seq query))
        end (min (count chars) (max 0 (or cursor (count chars))))
        start (max 0 (- end 73))
        value (if (seq chars) (s/join "" (subvec chars start)) (str title "…"))]
    [(text 13 10 16 15 "primary" "❯")
     (text 30 11 596 13 (if (seq chars) "terminal_foreground" "terminal_bright_black") value)
     (box (+ 29 (* 8 (- end start))) 11 1 18 0 (color "terminal_foreground"))]))

(defn- mode-label [mode title root? query]
  (or (when (or root? (= mode "expression"))
        (some (fn [[prefix label]] (when (s/starts-with? query prefix) label))
              [[">>>" "HISTORY"] [">>" "KITTY HISTORY"] [">" "COMMAND"]
               ["(" "LISP"] ["=" "CALC"]]))
      (when (contains? #{"apps" "files" "projects" "file" "project" "project-add"} mode)
        (s/upper-case (s/replace mode "-" " ")))
      (if root? "" (if (seq title) (s/upper-case title) "PICK"))))

(defn- footer [{:keys [message matches pos query jump codes pending]} y mode]
  (let [n (count matches)
        [_ _ _ action alt] (get-in message [8 (get matches pos)])
        error (when (= query (get message 5)) (get message 13))
        hint (cond
               pending "Searching…"
               (seq error) error
               (some? jump) (str "Select label " jump " · Esc cancel")
               (zero? n) "No matches"
               :else (s/join "  " (remove nil? [(when (seq action) (str "↵ " action))
                                                  (when (seq alt) (str "^↵ " alt))
                                                  (when (get message 7) "⌫ back")
                                                  (if (seq codes) ";label select" "↵ select")])))
        badge (if (seq mode) (+ 20 (* 8 (min 24 (count (seq mode))))) 0)
        total (when (and (= mode "APPS") (> n 0)) (str n "/" (count (get message 3))))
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

;; Details and ranking use source indices; shortcuts use unscrolled match positions.
(defn- row [{:keys [message matches pos codes jump]} [y commands hits] i]
  (let [index (get matches i)
        prior (get matches (dec i))
        [icon label subtitle _ _ section app] (get-in message [8 index])
        previous (get-in message [8 prior])
        network (get-in message [14 index 4])
        ranking (get-in message [14 prior])
        divider (and prior (or (and app (not (get previous 6)))
                               (and (get ranking 1) (not (get-in message [14 index 1])))
                               (not= (boolean network) (boolean (get ranking 4)))))
        gap (cond divider 13 (and prior (> (or section 0) (or (get previous 5) 0))) 1 :else 0)
        top (+ y gap)
        emoji (and (not network) (not app) (re-find #"[←-⯿🀀-🫿]" (str icon)))
        glyph (if (and app (re-find #"^(/|[\x00-\x7f]+$)" (str icon))) "" icon)
        height (cond app 27 emoji 41 :else 24)
        mid (+ top (quot height 2))
        selected (= i pos)
        code (or (get codes i) "")
        prefix (or jump "")
        suffix (when (s/starts-with? code prefix) (subs code (count prefix)))
        sub-width (min 288 (* 8 (count (seq subtitle))))
        left (- 586 sub-width)]
    [(+ top height)
     (into commands
           (remove nil?
             [(when divider (box 14 (+ y 6) 612 1 0 (str (color "outline_variant") "ab")))
              (when selected (box 6 top 628 height 5 (color "terminal_selection_bg")))
              (when (seq glyph)
                (text (if emoji 14 21) (- mid (if emoji 17 11)) 32 (if emoji 26 16) "primary" glyph))
              (text 53 (- mid 9) (- left 62) 13
                    (cond (= network "connected") "primary"
                          selected "terminal_selection_fg" :else "terminal_foreground")
                    (or label (get-in message [3 index])))
              (when (seq subtitle) (text left (- mid 9) (+ sub-width 2) 13 "terminal_bright_black" subtitle))
              (when (seq suffix)
                (let [w (min 32 (+ 2 (* 6 (count (seq suffix)))))]
                  (text (- 626 w) (- mid 7) w 10 "terminal_bright_black" suffix)))]))
     (conj hits [top (+ top height) i])]))

(defn- layout [{:keys [matches pos] :as state}]
  (let [n (count matches)
        start (max 0 (min (- n 9) (- (or pos 0) 4)))]
    (reduce (partial row state) [40 [] []] (range start (min n (+ start 9))))))

(defn hit [state x y]
  (when (and (>= x 6) (< x 634))
    (some (fn [[top bottom i]] (when (and (>= y top) (< y bottom)) i))
          (last (layout state)))))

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

(defn frame [{:keys [message matches pos query cursor mode] :as state}]
  (if (= mode "note") (note state)
    (let [input (= mode "input")
          root (some? (get message 2))
          title (s/trim (s/replace (str (get message 1)) #"…+$" ""))
          placeholder (cond root "Search" (seq title) title :else "Filter")
          [bottom rows] (layout state)
          height (if input 41 (+ bottom 22))]
      ["frame" 640 height
       (vec (concat (panel 640 height 12) (entry query cursor placeholder)
                    (when-not input
                      (concat rows (footer state bottom (mode-label mode title root query))))))])))
