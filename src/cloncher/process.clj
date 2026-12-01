(ns cloncher.process
  "Process calls that preserve the requesting desktop's environment."
  (:require [babashka.process :as process]
            [clojure.java.io :as io]))

(def ^:dynamic *environment* nil)

(defn environment []
  (or *environment* (System/getenv)))

(defn getenv [k]
  (get (environment) k))

(defn- invoke [f args]
  (if *environment*
    (let [[options args] (if (map? (first args)) [(first args) (rest args)] [{} args])]
      (apply f (merge {:env *environment*} options) args))
    (apply f args)))

(defn sh [& args] (invoke process/sh args))
(defn shell [& args] (invoke process/shell args))
(defn process [& args] (invoke process/process args))
(def destroy-tree process/destroy-tree)

(defn- unit-escape
  "systemd-escape: keep [A-Za-z0-9:_] and inner dots, write every other UTF-8 byte as \\xNN."
  [s]
  (apply str (map-indexed (fn [i b]
                            (let [b (bit-and b 0xff) c (char b)]
                              (if (or (<= (int \a) b (int \z)) (<= (int \A) b (int \Z))
                                      (<= (int \0) b (int \9)) (#{\: \_} c) (and (= \. c) (pos? i)))
                                c
                                (format "\\x%02x" b))))
                          (.getBytes (str s) "UTF-8"))))

(defn- user-manager? []
  (and (some-> (getenv "XDG_RUNTIME_DIR") (str "/systemd/private") io/file .exists)
       (some #(.canExecute (io/file % "systemd-run"))
             (some-> (getenv "PATH") (.split ":")))))

(defn scoped
  "Prefix `argv` so it runs in its own transient systemd user scope,
  app-cloncher-<app-id>-<random>.scope under app.slice. A forked process keeps its
  parent's cgroup for life, so without this every app opened from the daemon is
  charged to launcher.service and dies when that service restarts. systemd-run
  --scope execs in place: callers keep the command's environment, output and exit.
  Without a user manager, `argv` runs unchanged."
  [app-id argv]
  (let [argv (vec argv)]
    (if (and (seq argv) (user-manager?))
      (let [id (or (not-empty (str app-id)) (.getName (io/file (first argv))))
            unit (str "app-cloncher-" (unit-escape (subs id 0 (min 60 (count id)))) "-"
                      (subs (str (java.util.UUID/randomUUID)) 0 8) ".scope")]
        (into ["systemd-run" "--user" "--scope" "--quiet" "--collect" "--slice=app.slice"
               (str "--unit=" unit) "--"]
              argv))
      argv)))

(defn self-command
  "The argv that runs this Cloncher build again: the release binary, or Jolt with the source tree."
  []
  (let [exe (.getCanonicalFile (io/file "/proc/self/exe"))]
    (if (= "jolt" (.getName exe))
      (let [resources (.getParentFile (.getParentFile (io/file (io/resource "cloncher/default.edn"))))
            source (io/file (.getParentFile resources) "src")]
        [(str exe) "-Srepro" "-Scp" (str source ":" resources) "-m" "cloncher.main"])
      [(str exe)])))

(defn start-helper!
  "Start this build with `args` as a separate window process. Return its first
  stdout line, or nil when it says nothing within `timeout-ms` (it is then stopped)."
  [args timeout-ms]
  (let [child (apply process
                     {:in :close :out :stream :err :discard
                      :env (merge (environment)
                                  (select-keys (System/getenv) ["CLONCHER_ROOT" "CLONCHER_CUI_LIBRARY"]))}
                     (into (self-command) args))
        reply (future
                (with-open [stream (io/reader (:out child))]
                  (.readLine stream)))
        line (deref reply timeout-ms ::timeout)]
    (if (= ::timeout line)
      (do (.destroy (:proc child)) nil)
      line)))
