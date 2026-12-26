(ns clipboard-test (:require [clipboard-logic :as logic] [clojure.string :as s]))

;; Password-manager exclusion invariant
(assert (logic/password-hint? ["text/plain" "x-kde-passwordManagerHint"]))
(assert (logic/should-ignore? ["text/plain" "x-kde-passwordManagerHint"] "secret" 12))
(assert (logic/should-ignore? ["text/plain" "x-kde-passwordManagerHint"] "" 12))
(assert (not (logic/should-ignore? ["text/plain" "x-kde-passwordManagerHint"] "public" 12)))
(assert (logic/should-ignore? ["text/plain"] nil 0))
(assert (logic/should-ignore? ["text/plain"] nil (+ logic/max-bytes 1)))
(assert (not (logic/should-ignore? ["text/plain;charset=utf-8"] nil 42)))

;; MIME selection prefers UTF-8 text, then images
(assert (= "text/plain;charset=utf-8"
           (logic/pick-mime ["text/html" "text/plain" "text/plain;charset=utf-8"])))
(assert (= "image/png"
           (logic/pick-mime ["image/png" "image/jpeg"])))
(assert (nil? (logic/pick-mime ["application/octet-stream"])))

;; Preview formatting & human sizes
(assert (= "hello world" (logic/text-preview "  hello\n\t  world  " 72)))
(assert (= "abcdefg…" (logic/text-preview "abcdefghijklm" 8)))
(assert (= "Image (PNG · 2 KiB)" (logic/entry-preview "image/png" (s/join "" (repeat 2048 "a")))))
(assert (= "just now" (logic/format-age 1000 970)))
(assert (= "5m ago" (logic/format-age 1000 700)))
(assert (= "2h ago" (logic/format-age 10000 2800)))

;; Deduplication & bounded eviction
(let [e1 {:id "a" :hash "h1" :preview "one"}
      e2 {:id "b" :hash "h2" :preview "two"}
      e3 {:id "c" :hash "h3" :preview "three"}
      r1 (logic/upsert-entry [e2 e1] {:id "a" :hash "h1" :preview "one-updated"} 3)
      r2 (logic/upsert-entry (:entries r1) e3 2)]
  (assert (= ["a" "b"] (mapv :id (:entries r1))))
  (assert (= ["c" "a"] (mapv :id (:entries r2))))
  (assert (= ["b"] (:evicted r2)))
  (assert (= ["a"] (mapv :id (logic/remove-entry (:entries r2) "c")))))

;; Promote selected entry to front of history & per-app paste key sequences
(let [es [{:id "a" :time 10} {:id "b" :time 20} {:id "c" :time 30}]
      p (logic/promote-entry es "c" 99)]
  (assert (= ["c" "a" "b"] (mapv :id p)))
  (assert (= 99 (:time (first p))))
  (assert (= 3 (count p)))
  (assert (= es (logic/promote-entry es "missing" 99))))

(assert (= ["-M" "ctrl" "-M" "shift" "-k" "v" "-m" "shift" "-m" "ctrl"]
           (logic/paste-keys "kitty" "kitty")))
(assert (= ["-M" "ctrl" "-M" "shift" "-k" "v" "-m" "shift" "-m" "ctrl"]
           (logic/paste-keys "pkg" "ghostty")))
(assert (= ["-M" "shift" "-k" "Insert" "-m" "shift"]
           (logic/paste-keys "emacs" "emacs")))
(assert (= ["-M" "ctrl" "-k" "v" "-m" "ctrl"]
           (logic/paste-keys "firefox" "firefox")))
(assert (= ["-M" "ctrl" "-k" "v" "-m" "ctrl"]
           (logic/paste-keys nil nil)))

;; Native AES-256-GCM AEAD envelope laws (roundtrip, binary NUL/0xff safety, fail-closed tamper)
(let [k1 (logic/derive-key "secret-one")
      k2 (logic/derive-key "secret-two")
      nonce (ec.io.crypto/rand-bytes 12)
      payload (str "hello\u0000binary\u00ffworld")
      wire (logic/seal-envelope k1 nonce payload "cloncher:entry:1")]
  (assert (= 64 (count (logic/sha256-hex "abc"))))
  (assert (= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
             (logic/sha256-hex "abc")))
  (assert (= payload (logic/open-envelope k1 wire "cloncher:entry:1")))
  (assert (nil? (logic/open-envelope k2 wire "cloncher:entry:1")))
  (assert (nil? (logic/open-envelope k1 wire "cloncher:entry:2")))
  (assert (nil? (logic/open-envelope k1 (str wire "X") "cloncher:entry:1")))
  (assert (nil? (logic/open-envelope k1 "not-an-envelope" "cloncher:entry:1"))))

;; CLI parsing
(assert (= {:cmd "copy" :edn? false :arg "deadbeef"}
           (logic/parse-args ["copy" "deadbeef"])))
(assert (= {:cmd "list" :edn? true :arg nil}
           (logic/parse-args ["list" "--edn"])))

(println "clipboard tests passed")
