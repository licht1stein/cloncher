(ns main (:require [launcher :as launcher]))

(ec.sys/exit (launcher/dispatch (ec.sys/argv)))
