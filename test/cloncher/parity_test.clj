(ns cloncher.parity-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing]]
            [cloncher.commands :as commands]
            [cloncher.config :as config]
            [cloncher.edit :as edit]
            [cloncher.files :as files]
            [cloncher.lisp :as lisp]
            [cloncher.lists :as lists]
            [cloncher.machine :as machine]
            [cloncher.main :as app]
            [cloncher.menu :as menu]
            [cloncher.palette :as palette]
            [cloncher.process :as process]
            [cloncher.search :as search]
            [cloncher.sources :as sources]
            [cloncher.view :as view]))

(deftest first-launch-menu-configuration
  (let [directory (fs/create-temp-dir {:prefix "cloncher-test-"})]
    (try
      (binding [process/*environment* {"XDG_CONFIG_HOME" (str directory)}]
        (let [path (config/path)
              launches (mapv (fn [_] (future (config/setup! path))) (range 4))
              original (menu/load-configuration!)]
          (is (every? #(= path @%) launches))
          (is (= config/default-text (slurp (str path))))
          (is (= "Apps" (:label (first (:root-items original)))))
          (is (= ["Scan Wi-Fi networks" "Wi-Fi settings"] (mapv :label (menu/static-items :wifi))))
          (let [custom "{:menus {:main {:prompt \"Custom\" :items [{:id :example :label \"My action\" :action {:exec [\"true\"]}}]}}}"]
            (spit (str path) custom)
            (let [updated (menu/load-configuration!)]
              (is (= "My action" (:label (first (:root-items updated)))))
              (is (not= (:revision original) (:revision updated)))
              (config/setup! path)
              (is (= custom (slurp (str path))))
              (spit (str path) "{:menus {:main {:prompt \"Broken\" :items [{:provider :missing}]}}}")
              (binding [*err* (java.io.StringWriter.)]
                (is (= updated (menu/load-configuration!))))))))
      (finally (fs/delete-tree directory)))))

(deftest compatible-commands
  (is (= {:mode :project-add :path "."} (app/parse-args ["projects" "add"])))
  (is (= {:mode :project-add :path "/tmp"} (app/parse-args ["project-add" "/tmp"])))
  (is (= {:mode :rename-workspace} (app/parse-args ["rename-workspace"])))
  (is (= {:mode :control} (app/parse-args ["screenshot" "/tmp/panel.png"])))
  (is (= {:mode :secret :prompt "Wi-Fi"} (app/parse-args ["secret" "-p" "Wi-Fi"]))))

(deftest picker-rows-and-quick-jump
  (let [line "👩‍✈️  pilot\ttravel · people"
        row (search/line-row line)]
    (is (= line (:value row)))
    (is (= "👩‍✈️" (:icon row)))
    (is (= "travel · people" (:subtitle row)))
    (is (= "󰀻" (:icon (search/line-row "󰀻 App")))))
  (let [rows (search/label-rows (mapv #(hash-map :label (str %)) (range 110)))
        codes (mapv :shortcut rows)]
    (is (= ["aaa" "aas" "aad"] (subvec codes 0 3)))
    (is (= (count rows) (count (distinct codes))))
    (is (= 1 (:exact (search/jump rows "aas"))))))

(deftest prefixed-search-keeps-the-parent-query
  (doseq [[prefix kind] [["/" :files] ["@" :projects]]
          query ["" "marker"]]
    (let [parent {:kind :root :query query :index 2}
          {:keys [view open]} (#'app/handle-typing parent (str prefix query) 1 {} {})
          root (machine/transition machine/initial {:event :open :view view})
          nested (machine/transition root {:event :push :view open})]
      (is (= {:kind kind :initial-query query} open))
      (is (= parent (machine/current (machine/transition nested {:event :back})))))))

(deftest ranked-file-snapshot
  (let [index (files/parse-snapshot
                (str "4\tCode/lib/bindings.clj\u0000"
                     "2\tDownloads/binding.clj\u0000"
                     "3\tCode/.config/bindings.edn\u0000"
                     "10\t../escape\u0000"
                     "8\t/absolute\u0000"
                     "1\tCode/app.clj\u0000"))]
    (is (= ["Downloads/binding.clj" "Code/lib/bindings.clj" "Code/app.clj"]
           (files/rank index "" true)))
    (is (= ["Code/lib/bindings.clj"] (files/rank index "lib bindings" true)))
    (is (= ["Code/.config/bindings.edn"] (files/rank index ".conf bindings" true)))
    (is (= ["Downloads/binding.clj" "Code/lib/bindings.clj"] (files/rank index "binding.clj" true)))))

(deftest file-index-shares-directories
  (let [index (files/parse-snapshot
                (str "5\tREADME.md\u0000"
                     "4\tCode/Lib/Bindings.clj\u0000"
                     "3\tCode/Lib/core.clj\u0000"
                     "2\t.zshrc\u0000"
                     "1\tCode/.github/ci.yml"))]
    (is (= 5 (:count index)))
    (is (= 3 (alength (:dirs index))) "one entry per directory, the root included")
    (is (= ["README.md" "Code/Lib/Bindings.clj" "Code/Lib/core.clj"] (files/rank index "" true)))
    (is (= ["Code/Lib/Bindings.clj"] (files/rank index "libbind" true)) "a match may cross the slash")
    (is (= ["Code/Lib/Bindings.clj" "Code/Lib/core.clj"] (files/rank index "code/lib" true)))
    (is (= [".zshrc"] (files/rank index ".zsh" true)))
    (is (= ["Code/.github/ci.yml"] (files/rank index ".github ci" true)))))

(defn- thrown-message [f]
  (try (f) nil (catch Exception error (ex-message error))))

(deftest list-config-is-checked-when-loaded
  (let [compile #(thrown-message (fn [] (lists/compile-list :sample %)))]
    (is (re-find #"exactly one of :items" (compile {})))
    (is (re-find #"exactly one of :items" (compile {:items [] :list {:exec ["true"]}})))
    (is (re-find #"item without an :id" (compile {:items [{:label "No id"}]})))
    (is (re-find #":list needs :exec" (compile {:list {:exec "ls"}})))
    (is (re-find #"must be :edn or :lines" (compile {:list {:exec ["ls"] :format :json}})))
    (is (re-find #"uses :input without :ask" (compile {:items [] :actions {:go {:exec ["echo" :input]}}})))
    (is (re-find #":run must be one of" (compile {:items [] :actions {:go {:exec ["true"] :run :later}}})))
    (is (re-find #":enter must name an action" (compile {:items [] :enter :missing})))
    (is (nil? (compile {:items [{:id "a"}] :actions {:go {:exec ["echo" :id]}} :enter :go}))))
  (is (re-find #"Invalid list in menu :main"
               (thrown-message #(#'menu/compile-configuration
                                 "{:menus {:main {:prompt \"Main\" :items [{:list :missing}]}}}")))))

(deftest list-output-formats
  (is (= [{:id "msg" :label "msg"} {:id "work" :label "work"}]
         (lists/read-items :ws {:format :lines} "msg\n\nwork\nmsg\n")))
  (is (= [{:id "msg" :label "msg" :open? true}]
         (lists/read-items :ws {:format :edn :path [:data] :rename {:name :id}}
                           "{:out nil :data [{:name \"msg\" :open? true}]}")))
  (is (= {"balanced" {:subtitle "current"}}
         (lists/read-status :pp {:format :lines :mark {:subtitle "current"}} "balanced\n")))
  (is (= {"a" {:subtitle "up"} "7" {:warn true}}
         (lists/read-status :s {:format :edn} "{:a {:subtitle \"up\"} 7 {:warn true}}")))
  (is (= {"a" {:id "a" :subtitle "up"}}
         (lists/read-status :s {:format :edn} "[{:id \"a\" :subtitle \"up\"}]")))
  (is (re-find #"EDN vector" (thrown-message #(lists/read-items :s {:format :edn} "{:a 1}")))))

(deftest list-actions-fill-in-item-fields
  (binding [process/*environment* {"HOME" "/home/me"}]
    (is (= ["open" "msg" "5" "name" "/home/me/x" "typed"]
           (lists/argv ["open" :id :count :kind "~/x" :input]
                       {:id "msg" :count 5 :kind :name} "typed")))
    (is (re-find #"has no :dir" (thrown-message #(lists/argv ["cd" :dir] {:id "msg"} nil))))))

(defn- script! [directory name body]
  (let [file (fs/path directory name)]
    (spit (str file) (str "#!/bin/sh\n" body "\n"))
    (fs/set-posix-file-permissions file "rwx------")
    (str file)))

(deftest list-rows-run-commands
  (let [directory (fs/create-temp-dir {:prefix "cloncher-lists-"})
        log (str (fs/path directory "log"))]
    (try
      ;; Commands resolve on the JVM's own PATH, so fakes are named by absolute
      ;; path: a bare name would reach the real tool and change this machine.
      (binding [process/*environment* {"PATH" (System/getenv "PATH") "HOME" (str directory)}]
        (testing "the bundled power profiles"
          (let [fake (script! directory "powerprofilesctl"
                              (str "case \"$1\" in get) echo balanced;; set) echo \"$2\" > " log ";; esac"))
                configuration (-> (menu/configuration)
                                  (update-in [:lists :power-profiles :status :exec] assoc 0 fake)
                                  (update-in [:lists :power-profiles :actions :switch :exec] assoc 0 fake))
                rows (binding [menu/*configuration* configuration] (menu/get-menu-items :power-profile))
                by-label (into {} (map (juxt :label identity)) rows)]
            (is (= ["Performance" "Balanced" "Power saver"] (mapv :label rows)))
            (is (= "current" (:subtitle (by-label "Balanced"))))
            (is (nil? (:subtitle (by-label "Performance"))))
            (is (= "switch" (:hint (by-label "Performance"))))
            (is (= "list:power-profiles:performance" (:row-id (by-label "Performance"))))
            ((:action (by-label "Performance")))
            (is (= "performance\n" (slurp log)))
            (is (= (mapv :label rows)
                   (mapv :label (with-redefs [lists/rows (fn [spec _] (:items spec))]
                                  (menu/get-power-profile-items))))
                "the old provider name shows the bundled list")))
        (testing "a :list command runs once until its ttl passes"
          (let [spaces (script! directory "spaces" (str "echo run >> " log "-spaces; printf 'msg\\nwork\\n'"))
                spec (lists/compile-list :spaces {:list {:exec [spaces] :format :lines}
                                                  :actions {:open {:exec ["true"]} :save {:exec ["true"]}}
                                                  :alt :save})
                rows (lists/rows spec {})]
            (is (= ["msg" "work"] (mapv :label (lists/rows spec {}))))
            (is (= 1 (count (str/split-lines (slurp (str log "-spaces"))))))
            (is (= "actions" (:hint (first rows))) "several actions and no :enter open the action list")
            (is (= ["Open" "Save"] (mapv :label (:items (:action (first rows))))))
            (is (= "save" (:alt-hint (first rows))))))
        (testing "rows are found by id as well as label"
          (let [spec (lists/compile-list :ws {:items [{:id "msg" :label "Messaging" :search "chat"}
                                                      {:id "same"}]})
                [titled plain] (lists/rows spec {})]
            (is (= "Messaging" (:label titled)))
            (is (= "chat msg" (:search titled)))
            (is (nil? (:search plain)) "an id that is the label adds nothing")
            (is (= ["Messaging"] (mapv :label (search/rank "msg" [titled plain] {}))))))
        (testing "failures become warning rows"
          (let [spec (lists/compile-list :broken {:list {:exec ["sh" "-c" "echo nope >&2; exit 3"]}})
                [row] (lists/rows spec {})]
            (is (:warn row))
            (is (= "nope" (:subtitle row))))
          (let [spec (lists/compile-list :half {:items [{:id "a"}]
                                                :status {:exec ["sh" "-c" "exit 4"]}})
                rows (lists/rows spec {})]
            (is (= ["a" "half: status failed"] (mapv :label rows)))
            (is (= "sh exited with 4" (:subtitle (second rows)))))))
      (finally (fs/delete-tree directory)))))

(deftest file-search-settings-shape-the-home-index
  (let [home (fs/create-temp-dir {:prefix "cloncher-home-"})
        touch! (fn [path] (fs/create-dirs (fs/parent (fs/path home path))) (spit (str (fs/path home path)) "x"))]
    (try
      (run! touch! ["notes/plan.txt" ".config/app/plan.toml" ".planrc"
                    "proj/node_modules/pkg/plan.js" "proj/build/plan.o" "Mail/cur/plan"])
      (binding [process/*environment* {"HOME" (str home) "PATH" (System/getenv "PATH")
                                       "XDG_CACHE_HOME" (str (fs/path home "cache"))}]
        (let [found (fn [root query settings]
                      (set (map #(str (fs/relativize home (:file %))) (files/rows root query settings))))]
          (is (= #{"notes/plan.txt" "Mail/cur/plan"} (found nil "plan" nil)))
          (is (= #{".planrc"} (found nil ".plan" nil)) "hidden files at the top stay")
          (is (= #{} (found nil ".config plan" nil)))
          (is (= #{"notes/plan.txt"} (found nil "plan" {:exclude ["/Mail/"]})))
          (is (= #{".config/app/plan.toml"} (found nil ".config plan" {:hidden-folders true})))
          (is (= #{".config/app/plan.toml"} (found (str home) ".config plan" nil))
              "project file search keeps hidden folders")))
      (finally (fs/delete-tree home)))))

(deftest app-catalog-picks-up-installs-before-expiry
  (let [directory (fs/create-temp-dir {:prefix "cloncher-apps-"})
        apps (fs/create-dirs (fs/path directory "applications"))
        write-app! (fn [file label]
                     (spit (str file) (str "[Desktop Entry]\nType=Application\nName=" label "\nExec=true\n")))
        installed (fs/path apps "new.desktop")]
    (try
      (binding [process/*environment* {"HOME" (str directory)
                                       "XDG_CURRENT_DESKTOP" "test"
                                       "XDG_DATA_HOME" (str directory)
                                       "XDG_DATA_DIRS" (str directory)}]
        (write-app! (fs/path apps "existing.desktop") "Existing App")
        (is (= ["Existing App"] (mapv :label (sources/apps))))
        (write-app! installed "New App")
        (is (= ["Existing App" "New App"] (mapv :label (sources/apps))))
        (fs/delete installed)
        (is (= ["Existing App"] (mapv :label (sources/apps)))))
      (finally (fs/delete-tree directory)))))

(deftest shell-histories-and-expressions
  (is (= ["echo first\necho second" "pwd"]
         (sources/parse-histfile ": 100:0;echo first\\\necho second\n: 110:0;pwd")))
  (is (= {"j" "alias → jolt" "build" "function"}
         (commands/parse-zshrc "alias j='jolt'\nbuild() {\n  echo ignored\n}")))
  (is (= {:text "(λ [])" :caret 4} (edit/paired-edit "(λ )" "(λ [)" 4)))
  (is (= {:text "()" :caret 1} (edit/paired-edit "(())" "())" 1)))
  (is (= [3 4] (lisp/evaluate "(->> [1 2 3] (filter #(> % 1)) (map inc))")))
  (is (thrown? Exception (lisp/evaluate "(slurp \"/tmp/value\")"))))

(deftest palette-and-view-actions
  (let [colors (palette/parse-css "@define-color terminal_background #122334;")]
    (is (= [18 35 52 255 0] (get colors 1))))
  (is (= "Emacs config"
         (:label (menu/resolve-row :main "󱁻  Emacs config\tSystem › Edit config"))))
  (let [root {:kind :root}
        open (machine/transition machine/initial {:event :open :view root})
        nested (machine/transition open {:event :push :view {:kind :apps}})
        back (machine/transition nested {:event :back})
        complete (machine/transition back {:event :complete :reply {:done true}})
        off (machine/transition complete {:event :off})]
    (is (= root (machine/current back)))
    (is (= 3 (:focus back)))
    (is (= :off (:status off)))
    (is (empty? (:stack off)))
    (is (nil? (:reply off)))))

(deftest window-height-follows-results
  (let [two-rows [{:label "One"} {:label "Two"}]
        short (view/result-layout 520 two-rows)
        mixed (view/result-layout 520 [{:label "App" :app? true :live true}
                                       {:label "Emoji" :icon "😀"}])
        full (view/result-layout 520 (repeat 80 {:label "Result"}))]
    (is (= 62 (:height (view/result-layout 520 []))))
    (is (= {:page-size 2 :height 110} short))
    (is (= 143 (:height mixed)))
    (is (= {:page-size 19 :height 518 :virtual-row-height 24} full))
    (is (= 340 (view/window-height short true)))
    (is (= 518 (view/window-height full true)))))

(defn -main [& _]
  (let [{:keys [fail error]} (run-tests 'cloncher.parity-test)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
