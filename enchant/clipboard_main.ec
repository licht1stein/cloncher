(ns clipboard-main (:require [clipboard :as clipboard]))

(ec.sys/exit (clipboard/run (ec.sys/argv)))
