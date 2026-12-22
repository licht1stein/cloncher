(ns catalog-test (:require [catalog :as c]))
(def config (c/load-config "resources/cloncher/default.edn"))
(assert (= "Apps" (:label (first (:items (c/menu config :main))))))
(def all (c/searchable config))
(assert (= ["Screenshot region"] (mapv :label (c/search all "REGION screen"))))
(assert (= ["Blue Sky"] (mapv :label (c/search [{:label "Blue Sky"} {:label "Sky Blue"}] "bs"))))
(assert (= 100 (count (c/search (vec (repeat 100 {:label "Straße"})) "STRASSE"))))
(assert (= "a b" (c/display {:label "a\nb"})))
(doseq [bad ["{}" "{:menus {:main {:items []}}} {}"
             "{:menus {:main {:items [{:label \"bad\" :action {:menu :missing}}]}}}"
             "{:menus {:main {:items [{:list :missing}]}}}"
             "{:menus {:main {:items []}} :file-search {:exclude [:bad]}}"
             "{:menus {:main {:items []}} :file-search {:hidden-folders 1}}"
             "{:menus {:main {:items [nil]}}}"]]
  (assert (try (c/parse-config bad) false (catch _ true)) (str "Accepted " bad)))
(doseq [id (keys (:menus config))]
  (assert (= id (c/resolve-menu config (str id))))
  (assert (= id (c/resolve-menu config (name id)))))
(let [item {:action {:exec ["not-run"]} :label "Visible"}
      config {:menus {:main {:items [item (assoc item :root-only? true) {:provider :dynamic}]}
                      :hidden {:searchable? false :items [(assoc item :label "Not visible")]}}}]
  (assert (= ["Visible"] (mapv :label (c/searchable config)))))
(println "Searchable actions:" (count all))
