(ns camera-main (:require [camera :as camera]))

(ec.sys/exit (camera/run (ec.sys/argv)))
