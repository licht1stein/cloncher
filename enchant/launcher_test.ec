(ns launcher-test
  (:require [clojure.string :as s] [launcher :as app] [catalog :as c] [window :as w] [session :as session]
            [actions :as actions] [lists :as lists] [providers :as providers] [logic :as l]))

;; The sole activation effect is replaced by a ledger. Never execute a command
;; from the user's configuration, even for a failed assertion.
(def calls (atom []))
(defn record! [_ row] (reset! calls (conj @calls (:action row))))
(def config (c/load-config "resources/cloncher/default.edn"))
(def root (session/open (c/menu config :main)))
(defn pick [state rows reply]
  (reset! calls [])
  (app/choose config state rows reply record!))

(defn check-menu [id menu]
  (let [state (session/open (c/menu config id))
        rows (:items menu)
        wire (ec.data.json/decode (ec.data.json/encode (w/message (session/current state) rows nil false)))]
    (assert (= "pick" (first wire)))
    (doseq [i [3 4 8 9 10 12 14]]
      (assert (= (count rows) (count (nth wire i))) (str "Misaligned picker column " i)))
    (doseq [[i row] (map-indexed vector rows)]
      (let [action (:action row) dest (:menu action) provider (:provider row)]
        (cond
          provider
          (assert (or (contains? providers/aliases provider)
                      (= :timers/active provider)
                      (= [id provider] [:clipboard :clipboard/history])
                      (= [id provider] [:mail-codes :mail/codes])) (str "Uncovered provider " provider))
          (:list row) (lists/validate (get-in config [:lists (:list row)]))
          :else
          (let [after (pick state rows [i "prior" false])
                saved (assoc (session/current state) :query "prior" :selected i)]
            (assert (session/valid? after))
            (assert (= (:label row) (get-in wire [8 i 1])))
            (cond
              (contains? #{:mail-codes} dest)
              (do (assert (= [{:compat ["menu" (name dest)]}] @calls))
                  (assert (= :complete (:status after))))
              dest
              (do (assert (empty? @calls))
                  (assert (= (c/menu config dest) (session/current after)))
                  (assert (= saved (session/current (session/step after {:event :back})))))
              :else
              (do (assert (= [action] @calls))
                  (assert (= (if (:refresh row) :on :complete) (:status after)))
                  (if (:call action)
                    (assert (contains? #{:config/edit :workspace/rename :notes/scratchpad :packages/aur
                                         :wifi/scan :bluetooth/scan :timers/remind :timers/sleep
                                         :screen/screenshot-region :screen/screenshot-window
                                         :screen/screenshot-screen} (:call action)))
                    (assert (every? string? (actions/argv action "fixture"))))))))))))

(doseq [[id menu] (:menus config)] (check-menu id menu))

;; Enumerate both outcomes for every valid source index, including duplicate
;; labels. An out-of-range or ill-typed reply must not cross the effect boundary.
(def options (mapv (fn [n] {:label "Same" :action {:argv ["primary" (str n)]}
                            :alt-action {:argv ["alternate" (str n)]}}) (range 6)))
(doseq [inactive [session/initial (session/step root {:event :complete :reply :done})]]
  (assert (try (pick inactive options [0 "" false]) false (catch _ true)))
  (assert (empty? @calls)))
(let [pairs (vec (for [n (range 6) alt [false true]] [n alt]))
      answers (l/run* 13 (fn [q] (l/disj* (mapv #(l/=== q %) pairs))))]
  (assert (= (set pairs) (set answers)))
  (doseq [[index alt] answers]
    (let [state (pick root options [index "" alt])]
      (assert (= [{:argv [(if alt "alternate" "primary") (str index)]}] @calls))
      (assert (= :complete (:status state))))))

(doseq [reply [nil {} [] [0] [0 "q"] [0 "" nil] [0 "" 1] [0 "" false nil] [-1 "" false]
               [6 "" true] [0.5 "" false] ["0" "" false] [0 0 true] ["query" 2 false]
               ["query" "@" true] ["query" "/" false ["x" -1]] ["exec" "" false]]]
  (assert (try (pick root options reply) false (catch _ true)) (str "Accepted " reply))
  (assert (empty? @calls)))

(doseq [[prefix id] [["/" :files] ["@" :projects]] q ["" "marker"]]
  (let [child (pick root options ["query" (str prefix q) false ["parent" 3]])
        parent (session/current (session/step child {:event :back}))]
    (assert (= id (:id (session/current child))))
    (assert (= q (:query (session/current child))))
    (assert (= ["parent" 3] [(:query parent) (:selected parent)]))
    (assert (empty? @calls))))

(doseq [q ["=2+2" ">echo x" ">>hist" ">>>hist" "(help)"]]
  (let [changed (pick root options ["query" q false])
        restored (pick changed options ["query" "" false])]
    (assert (= :expression (:mode (session/current changed))))
    (assert (nil? (:mode (session/current restored))))
    (assert (empty? @calls))))

(let [child (pick root [{:action {:prompt "Nested" :items options}}] [0 "" false])
      inert (pick child [{:label "Status"}] [0 "" false])]
  (assert (empty? @calls))
  (assert (= :on (:status inert)))
  (doseq [[mode depth] [[:current 2] [:parent 1]]]
    (let [after (pick child [{:action {:argv ["fixture"]} :refresh mode}] [0 "" false])]
      (assert (= [{:argv ["fixture"]}] @calls))
      (assert (= depth (count (:stack after)))))))

;; The protocol projects display fields, not launch instructions or opaque data.
(let [r {:label "Display" :private "omit" :action {:argv ["omit"]} :alt-action {:exec ["omit"]}}
      msg (w/message {:prompt "Test" :opaque "omit"} [r] 1 false)]
  (assert (not (s/includes? (ec.data.json/encode msg) "omit"))))

(println "Launcher: every bundled menu row, protocol projection, routing and isolated activation passed")
