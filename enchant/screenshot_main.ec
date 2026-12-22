(ns screenshot-main (:require [screenshot :as s]))

(ec.sys/exit (s/run (ec.sys/argv)))
