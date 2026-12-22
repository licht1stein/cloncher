(ns browse-test (:require [browse :as b]))

(def snapshot
  (str "4\tCode/lib/bindings.clj\u0000"
       "2\t./Downloads/binding.clj\u0000"
       "3\tCode/.config/bindings.edn\u0000"
       "10\t../escape\u0000" "8\t/absolute\u0000"
       "1\tCode/app.clj\u0000"))
(def index (b/parse-snapshot snapshot))
(assert (= ["Downloads/binding.clj" "Code/lib/bindings.clj" "Code/app.clj"] (b/rank index "" true)))
(assert (= ["Code/lib/bindings.clj"] (b/rank index "LIB bindings" true)))
(assert (= ["Code/.config/bindings.edn"] (b/rank index ".conf bindings" true)))
(assert (= ["Downloads/binding.clj" "Code/lib/bindings.clj"] (b/rank index "binding.clj" true)))
(assert (= ["Code/lib/bindings.clj"] (b/rank index "libbind" false)))
(assert (= [] (b/rank index "apppl" false)))
(assert (= ["Code/.config/bindings.edn"] (b/rank index "bindings.edn" true)))
(assert (= ["aa" "axa" "ab/a"]
           (b/rank (b/parse-snapshot "1\taa\u00003\tab/a\u00002\taxa") "aa" false)))
(assert (= 80 (count (b/rank (b/parse-snapshot (apply str (map #(str % "\t" % "\u0000") (range 100)))) "" false))))
(let [many (b/parse-snapshot (str "0\told/test\u0000"
                                  (apply str (map #(str % "\ttest-" % "\u0000") (range 1 101)))))
      hits (b/rank many "test" true)]
  (assert (= 80 (count hits)))
  (assert (= "old/test" (first hits)))
  (assert (= "test-22" (last hits))))

(def calls (atom []))
(def cache (atom []))
(def manifests
  {"/fixture/.emacs.d/projects" "((\"~/Code/My App/\"))"
   "/fixture/Code/My App/bb.edn" "{:tasks {:requires [] -private 1 dev {:doc \"Run dev\" :task (println 1)}}}"
   "/fixture/Code/My App/Justfile" "build arg:\n  echo {{arg}}"
   "/fixture/Code/My App/Makefile" "A:=v\ntest:\nclean:\ntest:\n"})
(def io
  {:env (fn [k] (when (= k "HOME") "/fixture"))
   :dir? (fn [p] (= p "/fixture/Code/My App"))
   :file? (fn [p] (contains? manifests p))
   :read (fn [p] (get manifests p ""))
   :run (fn [argv]
          (swap! calls conj argv)
          (case (first argv)
            "fd" (str snapshot "9\tDownloads/it's \"me\"\n.MP4\u0000")
            "just" "{\"recipes\":{\"_priv\":{},\"ignored\":{\"attributes\":[\"private\"]},\"build\":{\"doc\":\"Build\", \"parameters\":[{\"name\":\"arg\"}]}}}"))})
(defn rows [config id query] (b/rows-with io cache config id query))
(let [roots ["~/abc/other" "~/Zabc" "~/abc-tools" "~/abc" "~/a-b-c"]
      projects (assoc io :dir? (constantly true)
                         :read {"/fixture/.emacs.d/projects" (pr-str (mapv vector roots))})
      hits (b/rows-with projects (atom []) {} :projects "ABC")]
  (assert (= ["abc" "abc-tools" "Zabc" "a-b-c" "other"] (mapv :label hits)))
  (assert (= "/fixture/abc" (get-in hits [0 :action :project]))))

;; A narrower query must find an older entry outside the first page.
(let [source (str "0\told/test-special\u0000"
                  (apply str (map #(str % "\ttest-" % "\u0000") (range 1 101))))
      files (assoc io :enumerate (fn [_] source))
      store (atom [])
      find-paths (fn [q] (mapv :preview (b/rows-with files store {} :files q)))
      page (find-paths "test")]
  (assert (= 80 (count page)))
  (assert (= ["/fixture/old/test-special"] (find-paths "test-special")))
  (assert (= page (find-paths " TEST ")))
  (assert (= 2 (count @(get-in @store [0 :value :queries])))))
(def selected (first (rows {} :projects "myapp")))
(assert (= "My App" (:label selected)))
(assert (= [] (rows {} :projects "xyz")))
(assert (empty? @calls))
(def project (assoc-in selected [:action :items]
                       (b/project-items io (get-in selected [:action :project]) (:label selected))))
(assert (= ["just"] (mapv first @calls)))
(defn submenu [row label]
  (get-in (first (filter #(= label (:label %)) (get-in row [:action :items]))) [:action :items]))
(assert (= ["dev"] (mapv :label (submenu project "Babashka tasks"))))
(assert (= "Run dev" (:subtitle (first (submenu project "Babashka tasks")))))
(assert (= ["test" "clean"] (mapv :label (submenu project "Make targets"))))
(assert (= ["build"] (mapv :label (submenu project "Just recipes"))))
(assert (= "Build · args: arg" (:subtitle (first (submenu project "Just recipes")))))
(assert (= ["kitty" "--directory" "/fixture/Code/My App" "just" "--justfile" "Justfile" "--" "build"]
           (get-in (first (submenu project "Just recipes")) [:action :argv])))
(def view (get-in project [:action :items 0 :action]))
(assert (= :files (:id view)))
(assert (= "/fixture/Code/My App/Code/app.clj" (:preview (first (rows view :files "app")))))
(assert (not (some #(= ".*/" %) (last @calls))))
(def media (first (rows {} :files "mp4")))
(assert (= "/fixture/Downloads/it's \"me\"\n.MP4" (:preview media)))
(assert (= "~/Downloads" (:subtitle media)))
(assert (= ["Open" "Reveal in Dired" "Copy path" "Transcribe"] (mapv :label (get-in media [:action :items]))))
(assert (= (:alt-action media) (get-in media [:action :items 1 :action])))
(doseq [i [0 2 3]] (assert (= (:preview media) (last (get-in media [:action :items i :action :argv])))))
(assert (= [] (rows {} :files "missing")))
(assert (= ["just" "fd" "fd"] (mapv first @calls)))
(assert (some #(= ".*/" %) (last @calls)))
(rows {:file-search {:hidden-folders true :exclude ["skip/"]}} :files "")
(assert (some #(= "skip/" %) (last @calls)))
(assert (not (some #(= ".*/" %) (last @calls))))
(println "Project and file browsing passed")
