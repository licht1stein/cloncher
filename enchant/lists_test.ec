(ns lists-test
  (:require [lists :as lists] [actions :as actions] [logic :as l]))

(defn- invalid? [spec]
  (try (lists/validate spec) false (catch Exception _ true)))

(doseq [spec [nil {} {:items [] :list {:exec ["true"]}}
              {:items [{:label "Missing id"}]} {:items [{:id " "}]}
              {:list {:exec "ls"}} {:list {:exec ["ls" :id]}}
              {:list {:exec ["ls"] :format :json}}
              {:list {:exec ["ls"] :timeout 0}}
              {:list {:exec ["ls"] :rename {"id" :id}}}
              {:items [] :status {:exec ["ls"] :mark "active"}}
              {:items [] :actions {:go {:exec ["echo" :input]}}}
              {:items [] :actions {:go {:exec ["true"] :run :later}}}
              {:items [] :enter :missing}]]
  (assert (invalid? spec) (str "accepted invalid list: " spec)))

(let [spec {:name :spaces
            :list {:exec ["printf" " msg \nwork\n\nmsg\n"] :format :lines}
            :status {:exec ["echo" "work"] :format :lines :mark {:subtitle "current"}}
            :item {:icon "space"}
            :actions {:open {:exec ["go" :id]}
                      :save {:exec ["save" :id :input] :ask "Save as?"}}
            :alt :save}
      rows (lists/rows spec)
      r (first rows)]
  (assert (= spec (lists/validate spec)))
  (assert (= ["msg" "work"] (mapv :label rows)))
  (assert (= "space" (:icon r)))
  (assert (= "list:spaces:msg" (:row-id r)))
  (assert (nil? (:subtitle r)))
  (assert (= "current" (:subtitle (second rows))))
  (assert (= {:prompt "msg"
              :items [{:label "Open" :action {:argv ["go" "msg"]}}
                      {:label "Save" :action {:ask "Save as?" :argv ["save" "msg" :input]}}]}
             (:action r)))
  (assert (= (get-in r [:action :items 1 :action]) (:alt-action r))))

(let [spec {:list {:exec ["echo" "{:data [{:name :msg :label \"Messaging\" :actions [\"open\"]} {:name 7}]}"]
                   :path [:data] :rename {:name :id}}
            :status {:exec ["echo" "{:msg {:count 5 :kind :chat} 7 {:warn true}}"]}
            :actions {:open {:exec ["~/bin/open" :id :count :kind] :run :terminal}
                      :close {:exec ["close" :id]}}
            :enter :close}
      [a b] (lists/rows spec)]
  (assert (= "Messaging" (:label a)))
  (assert (= "msg" (:search a)))
  (assert (= {:terminal {:argv [(str (ec.sys/env "HOME") "/bin/open") "msg" "5" "chat"]}}
             (get-in a [:action :items 0 :action])))
  (assert (= 1 (count (get-in a [:action :items]))))
  (assert (:warn b))
  (assert (= {:argv ["close" "7"]} (:action b))))

(let [spec {:items [{:id :a :label "Option A" :search "first"}]
            :status {:exec ["echo" "[{:key :a :value \"two words\"}]"] :rename {:key :id}}
            :actions {:go {:exec ["echo" :id :value]}}}
      r (first (lists/rows spec))]
  (assert (= "first a" (:search r)))
  (assert (= {:argv ["echo" "a" "two words"]} (:action r))))

(let [spec {:list {:exec ["date" "+%s%N"] :format :lines :ttl 60}}
      rows (lists/rows spec)]
  (assert (= 1 (count rows)))
  (assert (not (:warn (first rows))))
  (assert (= rows (lists/rows spec))))

(let [rows (lists/rows {:name :half :items [{:id "a"}] :status {:exec ["false"]}})]
  (assert (= ["a" "half: status failed"] (mapv :label rows)))
  (assert (:warn (second rows))))

(doseq [spec [{:list {:exec ["false"]}}
              {:list {:exec ["echo" "{:a 1}"]}}
              {:items [{:id :a}] :actions {:go {:exec ["go" :missing]}}}]]
  (assert (:warn (first (lists/rows spec)))))

;; Expected Enter for [automatic, open, save, menu]. An unavailable
;; explicit choice falls back to a menu, never to a different command.
(def choices [nil :open :save :actions])
(def bindings
  [[[] [nil nil nil nil]]
   [["open"] [:open :open :actions :actions]]
   [[:save] [:save :actions :save :actions]]
   [nil [:actions :open :save :actions]]])

(defn check-binding [available kind action refresh]
  (case kind
    :actions
    (do (assert (nil? refresh))
        (assert (= "row" (:prompt action)))
        (assert (= (mapv #(vector (name %) (when (= :save %) :parent)) available)
                   (mapv #(vector (get-in % [:action :argv 0]) (:refresh %)) (:items action)))))
    nil (assert (and (nil? action) (nil? refresh)) (str "Unexpected binding " (pr-str [action refresh])))
    (do (assert (= {:argv [(name kind) "row"]} action))
        (assert (= (when (= kind :save) :current) refresh)))))

(let [cases (vec (for [[only expected] bindings i (range 4) alt choices]
                   [only (nth choices i) (nth expected i) alt]))
      answers (l/run* 65 (fn [q] (l/disj* (mapv #(l/=== q %) cases))))]
  (assert (= 64 (count (set answers))) (str "Bindings: " (count answers)))
  (doseq [[only enter primary alt] answers]
    (let [available (if (nil? only) [:open :save] (mapv keyword only))
          secondary (when (and (seq available) (not= primary alt)
                               (or (= alt :actions) (some #{alt} available))) alt)
          r (first (lists/rows {:items [{:id "row" :actions only}]
                                :actions {:open {:exec ["open" :id] :then :close}
                                          :save {:exec ["save" :id] :then :refresh}}
                                :enter enter :alt alt}))]
      (assert (not (:warn r)) (pr-str r))
      (check-binding available primary (:action r) (:refresh r))
      (check-binding available secondary (:alt-action r) (:alt-refresh r)))))

;; Configured paths expand once; item fields and answers are data.
(doseq [mode [:wait :background :terminal]]
  (let [r (first (lists/rows {:items [{:id "~/item" :value "a b"}]
                              :actions {:go {:run mode :ask "Name?"
                                             :exec ["~/bin/go" :id :value :input]}}}))
        prefix (if (= mode :terminal) ["kitty" "--"] [])]
    (assert (= "Name?" (get-in r [:action :ask])))
    (assert (= (into prefix [(str (ec.sys/env "HOME") "/bin/go") "~/item" "a b" "~/answer"])
               (actions/argv (:action r) "~/answer")) (str "Changed item data: " mode))))
(println "List tests including 64 generated bindings and 3 argv modes passed")
