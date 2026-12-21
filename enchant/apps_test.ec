(ns apps-test (:require [apps :as a]))

(def stamp ["niri" ["/apps/a.desktop" "/apps/b.desktop"] "metadata"])
(def data {"stamp" stamp "time" 100
           "rows" [["/apps/a.desktop" "A" "a" "edit"] ["/apps/b.desktop" "B" "b" "browse"]]})
(def rows (a/restore data stamp 159))
(assert (= ["gio" "launch" "/apps/a.desktop"] (get-in rows [0 :action :argv])))
(assert (= ["B" "A"] (mapv :label (a/ranked rows {"app:b.desktop" 32}))))
(assert (= 30 (:uses (first (a/ranked rows {"app:b.desktop" 32})))))
(assert (nil? (a/restore data stamp 160)))
(assert (nil? (a/restore data stamp 99)))
(assert (nil? (a/restore data (assoc stamp 2 "edited") 120)))
(assert (nil? (a/restore (assoc data "rows" [["/other" "B" "b" "browse"]]) stamp 100)))
(doseq [bad [nil {} (dissoc data "rows") (assoc data "time" "100")
             (assoc data "rows" [["/apps/a.desktop" nil "a" "edit"]])]]
  (assert (nil? (a/restore bad stamp 101))))
(doseq [[n expected] [[-100 0] [0 0] [12 12] [30 30] [31 30] [nil 0] ["2" 0]]]
  (assert (= expected (:uses (first (a/ranked [(first rows)] {"app:a.desktop" n}))))))
(println "Application cache and ranking passed")
