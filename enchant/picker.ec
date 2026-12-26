(ns picker (:require [matching :as matching] [shortcuts :as shortcuts] [scene :as scene]
                     [guards :as guards] [clojure.string :as s]))

;; The display supplies keys, never row IDs. Only the current set of matches
;; can authorize a row selection. An empty page has no selectable position.
(defn clamp [x n]
  (if (neg? x) 0 (if (>= x n) (dec n) x)))

(defn source [state]
  (when (guards/selectable? (:pos state) (count (:matches state)))
    (nth (:matches state) (:pos state))))

(defn- dynamic? [mode] (contains? #{"files" "projects" "expression"} mode))

(defn- filter-page [state selected]
  (let [msg (:message state) labels (nth msg 3) query (:query state)
        blank (empty? (s/trim query)) visible (nth msg 2)
        local (not (or blank (dynamic? (:mode state))))
        ;; Keep only the last few prefixes of this immutable page. Never
        ;; carry cursor state across a provider refresh or navigation.
        history (:history state)
        cached (when local (some #(when (= query (first %)) (second %)) history))
        index (when local (or cached (matching/search msg query (:index state))))
        matches (if local
                  (:matches index)
                  (vec (range (if (and blank visible) visible (count labels)))))
        live (if (and blank visible) (count (take-while #(get-in msg [14 % 1]) matches)) 0)
        codes (shortcuts/codes (mapv #(get-in msg [9 %]) matches) live)
        pos (when selected (first (filter #(= selected (nth matches %)) (range (count matches)))))]
    (assoc state :matches matches :codes codes :pos (or pos 0) :live-count live
           :index (or index (:index state))
           :history (if (and local (not cached))
                      (into [[query index]] (take 5 history)) history))))

(defn start [msg]
  (let [op (first msg) menu (= op "pick")
        query (case op "pick" (nth msg 5) "note" (second msg) "")
        state {:message msg :query query :cursor (count (seq query))
               :mode (if menu (nth msg 11) op) :matches [] :pos 0 :codes []}]
    (if menu (filter-page state (nth msg 6)) state)))

(defn- edit [state text cursor]
  (let [msg (:message state) next (assoc state :query text :cursor cursor :jump nil)]
    (cond
      (not= "pick" (first msg)) next
      (= text (:query state)) next
      (or (dynamic? (:mode state))
          (and (= "initial" (:mode state)) (seq (s/trim text)))
          (and (nth msg 2) (contains? #{"/" "@" "=" ">" "("} (first (seq text)))))
      {:reply ["query" text false [(:query state) (or (source state) 0)]]}
      :else (filter-page next nil))))

(defn- splice [state chars a b text]
  (edit state (str (s/join "" (subvec chars 0 a)) text (s/join "" (subvec chars b)))
        (+ a (count (seq text)))))

(defn- accept [state alt]
  (if-let [row (source state)] {:reply [row (:query state) alt]} state))

(defn- jump [state prefix]
  (let [codes (:codes state)
        pos (first (filter #(s/starts-with? (nth codes %) prefix) (range (count codes))))]
    (if pos
      (let [next (assoc state :pos pos :jump prefix)]
        (if (= prefix (nth codes pos)) (accept next false) next))
      (assoc state :jump nil))))

(defn step [state [key text ctrl alt _ repeated]]
  (let [msg (:message state) menu (= "pick" (first msg))
        note (= "note" (first msg)) q (:query state) chars (vec (seq q))
        p (:cursor state) n (count chars) prefix (:jump state)
        enter (contains? #{"Return" "KP_Enter"} key)
        shortcut (and menu (not= "expression" (:mode state)) (seq (:matches state)))
        motion (or (get {"Up" -1 "Down" 1 "Page_Up" -9 "Page_Down" 9} key)
                   (when ctrl (get {"j" 1 "n" 1 "k" -1 "p" -1} key)))]
    (cond
      ;; Repeats edit and navigate; they must never activate shortcuts,
      ;; toggle modes, or back out of a submenu after clearing its query.
      (and repeated (or enter (= key "Escape")
                        (and menu (or prefix alt (= key "Tab") (= key "semicolon")
                                      (and ctrl (= key "r"))
                                      (and (= key "BackSpace") (zero? n)))))) state
      (= key "Click") (if-let [i (scene/hit state text ctrl)] (assoc state :pos i :jump nil) state)
      (and prefix (or (= key "Escape") (and ctrl (= key "g")))) (assoc state :jump nil)
      (and prefix (= key "BackSpace"))
      (if (empty? prefix) (assoc state :jump nil) (jump state (subs prefix 0 (dec (count prefix)))))
      (or (= key "Escape") (and menu (nth msg 7) (= key "BackSpace") (zero? n))) {:reply nil}
      (and note enter (not ctrl)) (splice state chars p p "\n")
      enter (if menu (accept state ctrl) {:reply q})
      (and shortcut (not ctrl) (= key "semicolon") (nil? prefix)) (assoc state :jump "")
      (and shortcut (not ctrl) (or alt prefix) (re-matches #"[a-zA-Z0-9]" text))
      (jump state (str prefix (s/lower-case text)))
      (and ctrl (contains? #{"Page_Up" "Page_Down"} key) (scene/preview-path state))
      (assoc state :line (max 0 (min (- (count (get-in state [:sample 2])) 16)
                                      (+ (or (:line state) 0) (if (= key "Page_Up") -16 16)))))
      (and menu motion (seq (:matches state)))
      (assoc state :pos (clamp (+ (:pos state) motion) (count (:matches state))))
      (and menu (= key "Tab") (source state))
      (if-let [value (get-in msg [12 (source state)])] (edit state value (count (seq value))) state)
      (and menu ctrl (= key "r") (or (nth msg 2) (= "expression" (:mode state))))
      (let [value (str (if (s/starts-with? q ">>") ">" ">>") (s/join "" (drop-while #(= ">" %) chars)))]
        (edit state value (count (seq value))))
      (= key "Left") (assoc state :cursor (max 0 (dec p)))
      (= key "Right") (assoc state :cursor (min n (inc p)))
      (= key "Home") (assoc state :cursor 0)
      (= key "End") (assoc state :cursor n)
      (and ctrl (= key "u")) (splice state chars 0 p "")
      (and (= key "BackSpace") (pos? p))
      (let [before (reverse (take p chars))
            space? #(contains? matching/spaces %)
            left (if ctrl (count (drop-while #(not (space? %)) (drop-while space? before))) (dec p))]
        (splice state chars left p ""))
      (and (= key "Delete") (< p n)) (splice state chars p (inc p) "")
      (and (not ctrl) (not alt) (seq text) (not (re-find #"[\x00-\x1f\x7f]" text)))
      (splice state chars p p text)
      :else state)))
