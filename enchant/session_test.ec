(ns session-test
  (:require [session :as s] [scenario :as sc] [logic :as logic]))

;; Only synthetic fixtures enter scenario's detailed, in-memory trace.
;; Use session/record for real events.
(def world
  {:kind :model
   :open (fn [_] (atom s/initial))
   :step! (fn [h action]
            (let [state (swap! h s/step (nth action 2))]
              {:ok (s/valid? state)}))
   :claim! (fn [h _ claim ctx] (claim @h ctx))
   :observe (fn [h _ lens] (lens @h))
   :close! (fn [h] @h)})

(def start {:event :open :view {:query ""}})
(def edit {:event :view :view {:query "next"}})
(def result {:event :async :generation 1 :view {:rows [1]}})

(defn race [order]
  (let [early (= :before order)
        change (sc/does :user edit)
        delivery (sc/does :worker result)]
    (sc/run-world
      {:name order
       :steps [(sc/does :user start)
               (if early delivery change)
               (sc/sees :user (fn [state _]
                                (= (s/current state) (:view (if early result edit))))
                        "A fresh result is visible")
               (if early change delivery)
               (sc/sees :user (fn [state _]
                                (and (= (:view edit) (s/current state))
                                     (= 1 (:focus state))))
                        "The edit wins in either order")
               (sc/witness :user identity :edited)
               delivery
               (sc/sees :user (fn [state ctx] (= state (:edited (:witnesses ctx))))
                        "A duplicate cannot overwrite the edit")]}
      world)))

(let [orders (logic/run* 2 (fn [q] (logic/disj2 (logic/=== q :before)
                                                 (logic/=== q :after))))]
  (assert (= #{:before :after} (set orders)) "Both delivery orders required")
  (doseq [order orders]
    (let [run (race order)]
      (assert (and (:ok run) (= 3 (count (:verdicts run))))))))

(let [root (s/open (:view start))
      child (s/step root {:event :push :view {:kind :child}})
      filled (s/step child {:event :fill :view {:query "path/"}})
      back (s/step filled {:event :back})
      changed (s/step back {:event :reconfigure :views [{:kind :new}]})
      done (s/step changed {:event :complete :reply :picked})
      off (s/step done {:event :off})
      reopened (s/step off start)]
  (assert (= root (s/step root {:event :back})))
  (assert (= [1 2 3 4 5 5 5 6] (mapv :focus [root child filled back changed done off reopened])))
  (assert (= {:query "path/"} (s/current filled)))
  (assert (= (s/current root) (s/current back)))
  (assert (= {:kind :new} (s/current changed)))
  (assert (= :complete (:status done)))
  (assert (= :picked (:reply done)))
  (assert (= done (s/step done {:event :complete :reply :other})))
  (assert (= done (s/step done edit)))
  (assert (= :off (:status off)))
  (assert (nil? (s/current off)))
  (assert (not (contains? off :reply)))
  (assert (not (contains? (s/step done start) :reply)))
  (assert (= off (s/step off edit)))
  (doseq [state [child filled back changed done off reopened]]
    (assert (s/valid? state))
    (assert (= state (s/step state result)))
    (assert (= state (s/step state {:event :complete :generation 1 :reply :late})))))

(let [events [{:event :open :view {:query "private"} :extra "private"}
              {:event :reconfigure :views [{:rows ["private"]} {:path "private"}]}
              result {:event :complete :reply "private"}]
      log (s/record events)]
  (assert (= [{:event :open :view {}}
              {:event :reconfigure :views [{} {}]}
              {:event :async :generation 3 :view {}}
              {:event :complete :reply nil}] log))
  (assert (= log (s/record log)))
  (assert (= {:status :complete :stack [{} {}] :generation 3 :focus 2 :reply nil}
             (s/replay log))))

(doseq [e [{:event :unknown} {:event :push} {:event :reconfigure :views []}
           {:event :view :view 3} {:event :complete} {:event :async :view {}}]]
  (assert (not (s/valid-event? e)))
  (assert (try (s/step s/initial e) false (catch _ true))))
(assert (not (s/valid? (assoc s/initial :status :on))))
(assert (not (s/valid? (assoc s/initial :reply :unexpected))))
(println "session: navigation, async races, replay and validation passed")
