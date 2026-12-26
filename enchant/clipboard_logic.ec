(ns clipboard-logic (:require [clojure.string :as s]))

;; Pure logic for native Enchant encrypted clipboard history:
;; MIME type selection, password-manager exclusion, deduplication,
;; bounded eviction, preview formatting, and CLI parsing.

(def max-entries 200)
(def max-bytes (* 16 1024 1024)) ;; 16 MiB cap per clipboard entry

(def text-types
  ["text/plain;charset=utf-8" "text/plain" "UTF8_STRING" "STRING" "TEXT"])

(def image-types
  ["image/png" "image/jpeg" "image/webp"])

(defn password-hint?
  "True if the offered MIME types include a KDE/Wayland password-manager hint."
  [types]
  (boolean (some #(or (= % "x-kde-passwordManagerHint")
                      (= % "application/x-kde-passwordManagerHint"))
                 types)))

(defn should-ignore?
  "Invariant: never record empty payloads, oversized payloads, or non-public password hints."
  [types hint-value payload-size]
  (or (<= (or payload-size 0) 0)
      (> (or payload-size 0) max-bytes)
      (and (password-hint? types)
           (not= "public" (s/trim (or hint-value ""))))))

(defn pick-mime
  "Choose the preferred MIME type to capture from `wl-paste --list-types`."
  [types]
  (let [ts (set (remove s/blank? (or types [])))]
    (or (first (filter #(contains? ts %) text-types))
        (first (filter #(contains? ts %) image-types))
        (first (filter #(s/starts-with? % "text/plain") types)))))

(defn image-mime? [mime]
  (and (string? mime) (s/starts-with? mime "image/")))

(defn text-preview
  "Collapse newlines/tabs into single spaces and truncate to a crisp single-line label."
  [text max-len]
  (let [clean (s/trim (s/replace (or text "") #"[\r\n\t\x00]+" " "))
        collapsed (s/replace clean #" {2,}" " ")
        lim (max 8 (or max-len 72))]
    (if (> (count collapsed) lim)
      (str (subs collapsed 0 (dec lim)) "…")
      collapsed)))

(defn human-bytes [n]
  (let [b (max 0 (or n 0))]
    (cond (>= b (* 1024 1024)) (str (quot (+ b 524288) (* 1024 1024)) " MiB")
          (>= b 1024) (str (quot (+ b 512) 1024) " KiB")
          :else (str b " B"))))

(defn format-age [now-sec ts-sec]
  (let [diff (max 0 (- (or now-sec 0) (or ts-sec 0)))]
    (cond (< diff 60) "just now"
          (< diff 3600) (str (quot diff 60) "m ago")
          (< diff 86400) (str (quot diff 3600) "h ago")
          :else (str (quot diff 86400) "d ago"))))

(defn entry-preview [mime payload]
  (if (image-mime? mime)
    (str "Image (" (s/upper-case (or (second (s/split mime "/")) "IMG")) " · "
         (human-bytes (ec.data.bytes/size (or payload ""))) ")")
    (text-preview payload 72)))

(defn upsert-entry
  "Insert or promote an entry (deduplicated by :hash) to the front of `entries`,
   capping length at `limit`. Returns {:entries [...] :evicted [id ...]}."
  ([entries entry] (upsert-entry entries entry max-entries))
  ([entries entry limit]
   (let [h (:hash entry)
         kept (vec (remove #(= (:hash %) h) entries))
         merged (into [entry] kept)
         cap (max 1 limit)]
     (if (> (count merged) cap)
       {:entries (subvec merged 0 cap)
        :evicted (mapv :id (subvec merged cap))}
       {:entries merged :evicted []}))))

(defn remove-entry [entries id]
  (vec (remove #(= (:id %) id) entries)))

(defn promote-entry
  "Move entry `id` to the front of `entries` with updated `:time`, preserving length."
  [entries id now-sec]
  (if-let [hit (some #(when (= (:id %) id) %) entries)]
    (into [(assoc hit :time now-sec)] (remove #(= (:id %) id) entries))
    (vec entries)))

(def terminals
  #{"kitty" "foot" "footclient" "Alacritty" "alacritty" "org.wezfurlong.wezterm"
    "wezterm-gui" "com.mitchellh.ghostty" "ghostty"})

(defn paste-keys
  "wtype key sequence for pasting into the focused window:
   terminals take Ctrl+Shift+V, Emacs takes Shift+Insert, everything else Ctrl+V."
  [app-id proc-name]
  (cond
    (or (contains? terminals app-id) (contains? terminals proc-name))
    ["-M" "ctrl" "-M" "shift" "-k" "v" "-m" "shift" "-m" "ctrl"]

    (or (= "emacs" app-id) (= "emacs" proc-name))
    ["-M" "shift" "-k" "Insert" "-m" "shift"]

    :else
    ["-M" "ctrl" "-k" "v" "-m" "ctrl"]))

(defn derive-key
  "Derive a fixed 32-byte AES-256 key from a master secret string."
  [master-secret]
  (ec.io.crypto/sha256 (str (or master-secret ""))))

(defn sha256-hex
  "Lowercase 64-char SHA-256 hex digest using native hardware-accelerated crypto."
  [raw]
  (ec.io.crypto/hex-encode (ec.io.crypto/sha256 (or raw ""))))

(defn seal-envelope
  "Encrypt raw bytes/string with AES-256-GCM bound to `aad`.
   Wire format: ECGC1:<b64-nonce>:<b64-tag>:<b64-ciphertext>."
  [key-bytes nonce raw aad]
  (let [[ct tag] (ec.io.crypto/aes-256-gcm-encrypt key-bytes nonce (or raw "") (or aad ""))]
    (str "ECGC1:"
         (ec.io.crypto/b64-encode nonce) ":"
         (ec.io.crypto/b64-encode tag) ":"
         (ec.io.crypto/b64-encode ct))))

(defn open-envelope
  "Verify and decrypt an ECGC1 AES-256-GCM envelope. Fail-closed: returns nil on any tamper/mismatch."
  [key-bytes wire aad]
  (when (and (string? wire) (s/starts-with? wire "ECGC1:"))
    (let [parts (s/split wire ":")]
      (when (= 4 (count parts))
        (try
          (let [nonce (ec.io.crypto/b64-decode (nth parts 1))
                tag (ec.io.crypto/b64-decode (nth parts 2))
                ct (ec.io.crypto/b64-decode (nth parts 3))]
            (ec.io.crypto/aes-256-gcm-decrypt key-bytes nonce ct (or aad "") tag))
          (catch _ nil))))))

(defn parse-args [args]
  (let [xs (vec args)
        cmd (or (first xs) "list")
        more (if (seq xs) (subvec xs 1) [])]
    (loop [rs more opts {:cmd cmd :edn? false :arg nil}]
      (if (empty? rs)
        opts
        (let [a (first rs) tail (subvec rs 1)]
          (cond
            (= a "--edn") (recur tail (assoc opts :edn? true))
            :else (recur tail (if (nil? (:arg opts)) (assoc opts :arg a) opts))))))))
