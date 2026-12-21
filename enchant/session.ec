(ns session (:require [guards :as guards]))

;; Views and replies belong to the host. Only navigation and job lifetime
;; belong here. :focus is a UI signal; :generation also changes on edits.
(def initial {:status :off :stack [] :focus 0 :generation 0})

(defn current [state] (peek (:stack state)))

(defn- views? [xs]
  (and (vector? xs) (> (count xs) 0) (every? map? xs)))

(defn valid? [state]
  (and (map? state)
       (integer? (:focus state)) (integer? (:generation state))
       (guards/counters? (:focus state) (:generation state))
       (= (= :complete (:status state)) (contains? state :reply))
       (case (:status state)
         :off (= [] (:stack state))
         :on (views? (:stack state))
         :complete (views? (:stack state))
         false)))

(defn valid-event? [e]
  (and (map? e)
       (or (not (contains? e :generation))
           (and (integer? (:generation e)) (>= (:generation e) 0)))
       (case (:event e)
         :open (map? (:view e))
         :push (map? (:view e))
         :view (map? (:view e))
         :fill (map? (:view e))
         :async (and (contains? e :generation) (map? (:view e)))
         :reconfigure (views? (:views e))
         :complete (contains? e :reply)
         :off true
         :back true
         false)))

(defn- navigate [state stack]
  (assoc state :stack stack :focus (inc (:focus state))))

(defn- transition [state e]
  (let [stack (:stack state) view (:view e) op (:event e)]
    (cond
      (= op :open) (navigate (dissoc (assoc state :status :on) :reply) [view])
      (= op :off) (when (not= :off (:status state))
                    (dissoc (assoc state :status :off :stack []) :reply))
      (not= :on (:status state)) nil
      (= op :complete) (assoc state :status :complete :reply (:reply e))
      (= op :push) (navigate state (conj stack view))
      (= op :back) (when (guards/nested? (count stack)) (navigate state (pop stack)))
      (= op :reconfigure) (navigate state (:views e))
      (= op :fill) (navigate state (conj (pop stack) view))
      :else (assoc state :stack (conj (pop stack) view)))))

(defn step
  "Capture :generation when launching a job. Return it on :async (view
   replacement) or any guarded event, including :complete. Reopen with
   :open on the same state so a prior session's token cannot match."
  [state e]
  (assert (valid? state) "Invalid launcher state")
  (assert (valid-event? e) "Invalid launcher event")
  (if (and (contains? e :generation) (not (guards/current? (:generation e) (:generation state))))
    state
    ;; Even an identical replacement consumes the token.
    (if-let [next-state (transition state e)]
      (assoc next-state :generation (inc (:generation state)))
      state)))

(defn open [view] (step initial {:event :open :view view}))

;; Replay only the control flow. Build events from scratch so even nested
;; view contents, host extension keys and replies cannot enter a recording.
(defn- redact [state e]
  (let [op (:event e)
        base {:event op}
        safe (cond
               (= :reconfigure op) (assoc base :views (mapv (fn [_] {}) (:views e)))
               (= :complete op) (assoc base :reply nil)
               (contains? #{:open :push :view :fill :async} op) (assoc base :view {})
               :else base)]
    (if (contains? e :generation)
      (assoc safe :generation (if (= (:generation e) (:generation state))
                                (:generation state) (inc (:generation state))))
      safe)))

(defn record [events]
  (:log (reduce (fn [acc e]
                  (let [state (:state acc)]
                    {:state (step state e)
                     :log (conj (:log acc) (redact state e))}))
                {:state initial :log []} events)))

(defn replay [log] (reduce step initial log))
