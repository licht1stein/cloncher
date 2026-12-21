(ns preview (:require [catalog :as c] [surface.test :as surface]))

;; A read-only Surface projection. Only navigation gets a wire handler;
;; inspecting a menu never runs providers, shell commands or list actions.
(defn path [id] (str "/" (subs (str id) 1)))

(defn render-row [i row]
  (let [dest (get-in row [:action :menu]) key (str "row-" i)]
    (cond dest [:button {:key key :on-click [:go (path dest)]} (c/display row)]
          (:provider row) [:span {:key key} (str "Provider " (:provider row))]
          (:list row) [:span {:key key} (str "List " (:list row))]
          :else [:span {:key key} (c/display row)])))

(defn route [config id]
  (let [view (c/menu config id) rows (:items view)]
    [(path id) (fn [_]
                 [:main [:h1 (:prompt view)]
                  (into [:section] (map-indexed render-row rows))])]))

(defn spec [config]
  {:title "Cloncher menu preview" :home "/main" :state {} :wand false
   :routes (mapv (fn [id] (route config id)) (keys (:menus config)))})

(defn check-links [config]
  (let [model (spec config)]
    (doseq [[id menu] (:menus config)]
      (doseq [[i row] (map-indexed vector (:items menu))]
        (when-let [dest (get-in row [:action :menu])]
          (let [client (surface/mount model {:path (path id)})
                result (surface/click! client {:key (str "row-" i)})]
            (c/check (and (:ok result) (= (path dest) (:route (surface/current-session client))))
                     (str "Broken navigation: " id " → " dest))))))
    true))
