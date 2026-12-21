(ns audit (:require [catalog :as catalog] [preview :as preview] [datom :as d] [logic :as l]))

;; Keep actions, prompt contents and individual keystrokes out of the DB.
;; The indexed edges are enough to inspect navigation in both directions.
(def schema [{:db/ident :edge/from :db/valueType :db.type/keyword :db/index true}
             {:db/ident :edge/to :db/valueType :db.type/keyword :db/index true}])

(defn edges [menus]
  (vec (for [[id menu] menus row (:items menu)
             :let [dest (get-in row [:action :menu])] :when dest] [id dest])))

(defn install [conn links]
  (when (seq links)
    (d/transact! conn
      (vec (mapcat (fn [n]
                     (let [[from to] (nth links n) eid (+ 1000 n)]
                       [[:db/add eid :edge/from from] [:db/add eid :edge/to to]]))
                   (range (count links)))))))

(defn adjacency [db]
  (let [targets (d/datoms db :aevt :edge/to)
        destinations (into {} (mapv (fn [[e _ dest]] [e dest]) targets))
        sources (d/datoms db :aevt :edge/from)]
    (reduce (fn [acc [e _ from]]
              (assoc acc from (conj (get acc from []) (get destinations e)))) {} sources)))

(defn reachable [graph]
  (loop [todo [:main] seen #{}]
    (if (empty? todo) seen
      (let [id (peek todo) tail (pop todo)]
        (if (contains? seen id) (recur tail seen)
          (recur (into tail (get graph id [])) (conj seen id)))))))

;; Ask the same relation for either parents or destinations. Dynamic
;; providers may also link to menus, so missing static paths are advisory.
(defn linko [links from to]
  (l/disj* (mapv (fn [edge] (l/=== [from to] edge)) links)))

(defn inspect [config id]
  (let [menus (:menus config) links (edges menus) conn (d/connect schema)]
    ;; One short-lived in-memory DB per audit; ec-native 0.121.1 lacks
    ;; ec.system/collect required by close!. Process exit releases it.
    (install conn links)
    (let [graph (adjacency (d/db conn)) visited (reachable graph)
          projected (vec (for [[from children] graph to children] [from to]))]
        (catalog/check (= (frequencies links) (frequencies projected))
                       "Datom projection lost or duplicated a menu link")
        {:menus (count menus) :links (count links) :surface-links-ok (preview/check-links config)
         :no-static-path (filterv (fn [k] (not (contains? visited k))) (keys menus))
         :menu id :children (get graph id [])
         :parents (l/run* (count links) (fn [q] (linko links q id)))})))

(let [[path target] (ec.sys/argv) config (catalog/load-config path)
      id (catalog/resolve-menu config target)]
  (prn (inspect config id)))
