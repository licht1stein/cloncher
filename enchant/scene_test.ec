(ns scene-test (:require [scene :as scene] [logic :as l] [clojure.string :as s]))

(def labels (mapv #(str "item " %) (range 20)))
(def details (mapv (fn [i] [(if (= i 4) "🙂" "") (get labels i) "subtitle"
                            (str "open " i) "copy" (quot i 3) (> i 12)]) (range 20)))
(def ranking (mapv (fn [i] [false (= i 2) 0 0 (get {0 "connected" 1 "available"} i)]) (range 20)))
(def picker {:mode "main" :query "" :cursor 0 :pos 0 :jump nil
             :message ["pick" "Launcher" 9 labels [] "" 0 true details [] [] "main" [] "" ranking]
             :matches [1 0 3] :codes ["as" "ad" "f"]})

(defn checked [state]
  (let [[op w h commands] (scene/frame state)]
    (assert (and (= op "frame") (vector? commands) (every? integer? [w h])))
    (doseq [[kind x y width height arg value :as cmd] commands]
      (assert (and (= 7 (count cmd)) (every? integer? [x y width height])
                   (>= x 0) (>= y 0) (> width 0) (> height 0)
                   (<= (+ x width) w) (<= (+ y height) h)
                   (case kind
                     "text" (and (string? value) (not (re-find #"[\r\n\t]" value))
                                 (re-matches #"#[0-9a-fA-F]{6}" arg))
                     "box" (and (integer? arg) (>= arg 0)
                                (re-matches #"#[0-9a-fA-F]{6}([0-9a-fA-F]{2})?" value))
                     false)) (str cmd)))
    commands))

(defn texts [commands] (mapv last (filter #(= "text" (first %)) commands)))
(defn find-text [commands value] (first (filter #(= value (last %)) commands)))

(let [css "@define-color primary #123aBc;\n@define-color error red;\n@define-color bogus #abcdef;"]
  (assert (= (assoc scene/defaults "primary" "#123aBc") (scene/palette css))))

(let [commands (checked picker)
      jump (checked (assoc picker :jump "a"))]
  (assert (= 1 (scene/hit picker 6 64)))
  (assert (nil? (scene/hit picker 6 90))) ;; separator below the networks
  (assert (= 2 (scene/hit picker 633 101)))
  (assert (nil? (scene/hit picker 634 101)))
  (assert (= (get scene/colors "primary") (get (find-text commands "item 0") 5)))
  (assert (= 1 (count (filter #(and (= "box" (first %)) (= 1 (get % 4))) commands))))
  (assert (find-text commands "↵ open 1  ^↵ copy  ⌫ back  ;label select"))
  (assert (find-text commands "Search…"))
  (assert (find-text jump "Select label a · Esc cancel"))
  (assert (and (find-text jump "s") (find-text jump "d") (not (find-text jump "f")))))

;; Enumerate every valid selection for empty, short, full and scrolled windows.
(let [cases (vec (for [n [0 1 8 9 10 20] pos (range (max 1 n))] [n pos]))
      answers (l/run* (inc (count cases)) (fn [q] (l/disj* (mapv #(l/=== q %) cases))))]
  (assert (= (count cases) (count answers)))
  (doseq [[n pos] answers]
    (let [matches (vec (reverse (range n)))
          commands (checked (assoc picker :mode "apps" :message (assoc (:message picker) 2 nil)
                                   :pos pos :matches matches
                                   :codes (mapv #(str "key" %) (range n))))
          rows (filter #(s/starts-with? % "item ") (texts commands))]
      (assert (= (min n 9) (count rows)))
      (if (zero? n) (assert (find-text commands "No matches"))
        (let [selected (find-text commands (get labels (get matches pos)))]
          (assert selected)
          (assert (find-text commands (str n "/20")))
          (assert (= (+ 2 (get selected 2)) (get (find-text commands (str "key" pos)) 2))))))))

(doseq [query ["" "é🙂" (s/join "" (repeat 150 "a"))]]
  (let [commands (checked {:mode "input" :message ["input" "Type"] :query query :cursor 2})]
    (assert (= (if (seq query) 45 29) (get (last commands) 1)))
    (assert (not (find-text commands "No matches")))))

(let [draft (s/join "\n" (repeat 10 "hello 🙂"))
      commands (checked {:mode "note" :query draft :message ["note" draft ""]})]
  (assert (find-text commands "20 words"))
  (assert (= 6 (count (filter #(= "hello 🙂" %) (texts commands))))))

(assert (find-text (checked (assoc picker :query ">>>ls")) "HISTORY"))
(assert (find-text (checked (assoc-in picker [:message 13] "retry")) "retry"))

;; Toggle pill affordance (on = primary track + right knob; off = outline track + left knob)
(let [toggles (assoc (vec (repeat 12 nil)) 0 true 1 false)
      commands (checked (assoc picker :message (conj (:message picker) toggles)))
      tracks (filter #(and (= "box" (first %)) (= 30 (nth % 3)) (= 16 (nth % 4)) (= 8 (nth % 5))) commands)
      knobs (filter #(and (= "box" (first %)) (= 12 (nth % 3)) (= 12 (nth % 4)) (= 6 (nth % 5))) commands)]
  (assert (= 2 (count tracks)))
  (assert (= 2 (count knobs)))
  ;; matches is [1 0 3]: row 0 is off (index 1), row 1 is on (index 0)
  (assert (< (nth (first knobs) 1) (nth (second knobs) 1))))

;; All transient/live rows are shown without a 2-row cap
(let [commands (checked (assoc picker :matches [0 1 2 3 4 5] :live-count 4 :pos 4))]
  (doseq [i [0 1 2 3]]
    (assert (find-text commands (str "item " i)))))

;; Clipboard mode shows right-hand preview pane when entry has :preview
(let [previews (assoc (vec (repeat 20 nil)) 1 "clipboard:abc123")
      st (assoc picker :mode "clipboard"
                :message (assoc (:message picker) 10 previews)
                :sample ["clipboard:abc123" "text · 18 B · just now" ["hello clipboard"] []]
                :line 0)
      commands (checked st)]
  (assert (= "clipboard:abc123" (scene/preview-path st)))
  (assert (find-text commands "text · 18 B · just now"))
  (assert (find-text commands "hello clipboard")))

(println "scene tests passed")
