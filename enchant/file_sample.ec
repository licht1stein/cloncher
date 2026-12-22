(ns file-sample (:require [file-preview :as fp]))

(let [path (first (ec.sys/argv))]
  (println (ec.data.json/encode (fp/preview path))))
