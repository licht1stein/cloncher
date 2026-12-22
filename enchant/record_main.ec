(ns record-main (:require [record :as record]))

(ec.sys/exit (record/run (ec.sys/argv)))
