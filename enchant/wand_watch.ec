(ns wand-watch
  "Block until Wand feedback revision advances past the given revision, then print new pins and exit."
  (:require [surface.feedback :as fb]))

(let [args (ec.sys/argv)
      root (ec.sys/cwd)
      cur (or (when (seq args) (try (parse-long (first args)) (catch _ nil)))
              (get (fb/request! root nil {"action" "pending"}) "revision" 0))]
  (loop []
    (let [res (fb/request! root nil {"action" "watch" "since" cur "timeout_ms" 25000})
          rev (get res "revision" cur)]
      (if (> rev cur)
        (println (ec.data.json/encode res))
        (recur)))))
