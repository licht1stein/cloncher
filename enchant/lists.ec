(ns lists
  (:require [clojure.string :as s]
            [clojure.set :as sets]))

(defn- text? [x] (and (string? x) (not (s/blank? x))))

(defn- argv? [xs fields?]
  (and (vector? xs) (text? (first xs))
       (every? #(or (string? %) (and fields? (keyword? %))) xs)))

(defn- scalar [x]
  (cond (keyword? x) (name x)
        (number? x) (str x)
        (string? x) x))

(defn- item-id [x]
  (let [id (scalar x)]
    (assert (text? id) (str "item without an :id: " (pr-str x)))
    id))

(defn- normalize [item]
  (assert (map? item) "item must be a map")
  (let [id (item-id (:id item))]
    (assoc item :id id :label (str (or (:label item) id)))))

(defn- check-command [what cmd]
  (assert (and (map? cmd) (argv? (:exec cmd) false))
          (str what " needs :exec, an argv vector of strings"))
  (assert (contains? #{:edn :lines} (get cmd :format :edn))
          (str what " :format must be :edn or :lines"))
  (doseq [k [:ttl :timeout]]
    (assert (or (nil? (get cmd k)) (pos-int? (get cmd k)))
            (str what " " k " must be a positive whole number of seconds")))
  (assert (or (nil? (:path cmd)) (vector? (:path cmd))) (str what " :path must be a vector"))
  (let [r (:rename cmd)]
    (assert (or (nil? r) (and (map? r) (every? keyword? (keys r)) (every? keyword? (vals r))))
            (str what " :rename must map keywords to keywords"))))

(defn- check-action [k action]
  (assert (keyword? k) "action names must be keywords")
  (assert (and (map? action) (argv? (:exec action) true))
          (str "action " k " needs :exec, an argv vector of strings and item keywords"))
  (doseq [[option modes] [[:run #{:wait :background :terminal}]
                          [:notify #{:output :errors :never}]
                          [:then #{:close :refresh}]]]
    (assert (or (nil? (get action option)) (contains? modes (get action option)))
            (str "action " k " " option " must be one of " modes)))
  (doseq [option [:label :icon :ask]]
    (assert (or (nil? (get action option)) (string? (get action option)))
            (str "action " k " " option " must be a string")))
  (assert (or (:ask action) (not (some #{:input} (:exec action))))
          (str "action " k " uses :input without :ask")))

(defn validate [spec]
  (assert (map? spec) "list must be a map")
  (assert (not= (contains? spec :items) (contains? spec :list))
          "list needs exactly one of :items or :list")
  (if (contains? spec :items)
    (do (assert (vector? (:items spec)) ":items must be a vector of item maps")
        (doseq [item (:items spec)] (normalize item)))
    (check-command :list (:list spec)))
  (assert (or (nil? (:item spec)) (map? (:item spec))) ":item must be a map of row defaults")
  (when-not (nil? (:status spec))
    (check-command :status (:status spec))
    (let [mark (:mark (:status spec))]
      (assert (or (nil? mark) (map? mark)) ":status :mark must be a map")))
  (assert (map? (get spec :actions {})) ":actions must be a map")
  (doseq [[k action] (:actions spec)] (check-action k action))
  (doseq [k [:enter :alt]]
    (let [choice (get spec k)]
      (assert (or (nil? choice) (= :actions choice) (contains? (:actions spec) choice))
              (str k " must name an action or be :actions"))))
  spec)

(defn- expand-home [arg]
  (if (s/starts-with? arg "~/") (str (ec.sys/env "HOME") (subs arg 1)) arg))

(defn- query [cmd default-timeout]
  (let [args (mapv expand-home (:exec cmd))
        seconds (or (:timeout cmd) default-timeout)
        [out code] (ec.sys/cmd "timeout" (into [(str seconds)] args) {:stdin ""})]
    (assert (not= 124 code) (str (first args) " timed out after " seconds " s"))
    (assert (= 0 code) (str (first args) " exited with " code))
    out))

(defn- lines [out]
  (distinct (filter text? (mapv s/trim (s/split-lines out)))))

(defn- data [cmd out]
  (let [value (read-string out)]
    (if (:path cmd) (get-in value (:path cmd)) value)))

(defn- fields [cmd item]
  (assert (map? item) "item fields must be a map")
  (if (:rename cmd) (sets/rename-keys item (:rename cmd)) item))

(defn- read-items [cmd out]
  (if (= :lines (:format cmd))
    (mapv (fn [id] {:id id :label id}) (lines out))
    (let [items (data cmd out)]
      (assert (vector? items) ":list must print an EDN vector of items")
      (mapv #(normalize (fields cmd %)) items))))

(defn- read-status [cmd out]
  (if (= :lines (:format cmd))
    (let [mark (or (:mark cmd) {:subtitle "active"})]
      (into {} (mapv (fn [id] [id mark]) (lines out))))
    (let [value (data cmd out)]
      (assert (or (map? value) (vector? value)) ":status must print an EDN map or vector")
      (if (vector? value)
        (into {} (mapv (fn [item]
                         (let [m (fields cmd item)] [(item-id (:id m)) m])) value))
        (into {} (mapv (fn [[id m]] [(item-id id) (fields cmd m)]) value))))))

;; Only base items are cached. Status is looked up on every open.
(def ^:private cache (atom {}))

(defn- base-items [spec]
  (if-let [cmd (:list spec)]
    (let [key [(:name spec) cmd]
          entry (get @cache key)
          now (ec.core.time/monotonic :millisecond)]
      (if (and entry (< now (:expires entry)))
        (:items entry)
        (let [items (read-items cmd (query cmd 5))]
          (swap! cache assoc key {:items items :expires (+ now (* 1000 (or (:ttl cmd) 60)))})
          items)))
    (mapv normalize (:items spec))))

(defn- argument [item part]
  (cond
    (= :input part) :input
    (string? part) (expand-home part)
    :else (or (scalar (get item part))
              (throw (ex-info (str "Item " (:id item) " has no " part) {})))))

(defn- action-row [spec item k]
  (let [a (get-in spec [:actions k])
        args (mapv #(argument item %) (:exec a))
        action (if (= :terminal (:run a)) {:terminal {:argv args}} {:argv args})]
    (merge {:label (or (:label a) (s/capitalize (name k)))
            :action (if (:ask a) (assoc action :ask (:ask a)) action)}
           (select-keys a [:icon])
           (when (= :refresh (:then a)) {:refresh :parent}))))

(defn- binding-for [spec item available k]
  (cond
    (= k :actions)
    {:action {:prompt (:label item) :items (mapv #(action-row spec item %) available)}
     :hint "actions"}
    (some #{k} available)
    (let [r (action-row spec item k)]
      (merge {:action (:action r) :hint (s/lower-case (:label r))}
             (when (:refresh r) {:refresh :current})))))

(defn- row [spec item]
  (let [only (when (:actions item) (set (mapv scalar (:actions item))))
        available (filterv #(or (nil? only) (contains? only (name %))) (keys (:actions spec)))
        choice (or (:enter spec) (when (= 1 (count available)) (first available)))
        enter (if (some #{choice} available) choice (when (seq available) :actions))
        primary (binding-for spec item available enter)
        alt (when (and (seq available) (:alt spec) (not= enter (:alt spec)))
              (binding-for spec item available (:alt spec)))
        id (:id item)]
    (merge (select-keys item [:label :icon :subtitle :hint :search :state :warn]) primary
           (when (:name spec) {:row-id (str "list:" (name (:name spec)) ":" id)})
           (when (not= id (:label item)) {:search (s/trim (str (:search item) " " id))})
           (when alt {:alt-action (:action alt) :alt-hint (:hint alt) :alt-refresh (:refresh alt)}))))

(defn- failure [spec what e]
  {:label (str (or (get-in spec [:item :label]) (when (:name spec) (name (:name spec))) "List")
               ": " what " failed")
   :subtitle (ex-message e) :warn true :volatile true})

(defn rows [spec]
  (validate spec)
  (let [status (when-let [cmd (:status spec)]
                 (try (read-status cmd (query cmd 2))
                      (catch Exception e {:failure (failure spec "status" e)})))
        defaults (dissoc (:item spec) :id)
        result (try
                 (mapv (fn [item]
                         (let [id (:id item)]
                           (try (row spec (normalize (assoc (merge defaults item (get status id)) :id id)))
                                (catch Exception e (failure spec id e)))))
                       (base-items spec))
                 (catch Exception e [(failure spec "list" e)]))]
    (if (:failure status) (conj result (:failure status)) result)))
