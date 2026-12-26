(ns file-preview (:require [clojure.string :as s]))

;; Bounded native Enchant file previews. Archive entries are read as data
;; via zipinfo/bsdtar and are never extracted to disk.
(def max-part 4194304)
(def max-archive-read 16777216)
(def max-archive 134217728)
(def max-image 67108864)
(def max-entries 8192)
(def preview-w 236)
(def preview-h 252)

(def documents
  #{"epub" "docx" "docm" "dotx" "xlsx" "xlsm" "xltx" "pptx" "pptm" "potx" "odt" "ods" "odp"})

(def zip-archives
  #{"zip" "jar" "war" "apk" "whl" "cbz"})

(def tar-archives
  #{"tar" "tgz" "tbz2" "txz" "tzst" "7z" "deb" "iso" "cpio" "ar"})

(def archive-mimes
  #{"application/zip" "application/x-tar" "application/x-7z-compressed"
    "application/vnd.debian.binary-package" "application/x-archive"
    "application/x-cpio" "application/x-iso9660-image"})

(def hex
  (let [digits (vec (seq "0123456789abcdef"))]
    (mapv #(str (nth digits (quot % 16)) (nth digits (mod % 16))) (range 256))))

(defn pixel [rgb i]
  (str "#" (nth hex (ec.data.bytes/at rgb i))
       (nth hex (ec.data.bytes/at rgb (+ i 1)))
       (nth hex (ec.data.bytes/at rgb (+ i 2)))))

(defn human-size [n]
  (let [kib 1024
        mib 1048576
        gib 1073741824
        fmt (fn [val unit]
              (if (pos? unit)
                (let [tenths (quot (+ (* val 10) (quot unit 2)) unit)
                      whole (quot tenths 10)
                      frac (mod tenths 10)]
                  (if (zero? frac) (str whole) (str whole "." frac)))
                "0"))]
    (cond
      (< n kib) (str n " B")
      (< n mib) (str (fmt n kib) " KiB")
      (< n gib) (str (fmt n mib) " MiB")
      :else (str (fmt n gib) " GiB"))))

(defn extension [path]
  (let [name (last (s/split (str path) "/"))
        dot (s/last-index-of name ".")]
    (if (and dot (pos? dot))
      (s/lower-case (subs name (inc dot)))
      "")))

(defn tar-compound? [path]
  (let [low (s/lower-case (last (s/split (str path) "/")))]
    (boolean (re-find #"\.tar\.(gz|bz2|xz|zst|lz|lzma)$" low))))

(defn decoded [value]
  (-> (str value)
      (s/replace "&#39;" "'")
      (s/replace "&apos;" "'")
      (s/replace "&quot;" "\"")
      (s/replace "&lt;" "<")
      (s/replace "&gt;" ">")
      (s/replace "&nbsp;" " ")
      (s/replace "&amp;" "&")))

(defn plain-markup [xml]
  (-> (str xml)
      (s/replace #"(?is)<(?:[\w.-]+:)?(?:script|style|head)(?:\s[^>]*|)>.*?</(?:[\w.-]+:)?(?:script|style|head)\s*>" "")
      (s/replace #"(?is)</(?:[\w.-]+:)?(?:p|h[1-6]|li|tr|row|table-row|section|div)>|<(?:[\w.-]+:)?(?:br|line-break)(?:\s[^>]*|)/?>" "\n")
      (s/replace #"(?s)</(?:[\w.-]+:)?(?:td|tc|c|table-cell)>" "\t")
      (s/replace #"(?s)<[^>]+>" "")
      decoded
      (s/replace #"(?m)^[\t ]+|[\t ]+$" "")
      (s/replace #"\n{3,}" "\n\n")
      s/trim))

(defn normalize-rel-path [parent href]
  (let [combined (if (seq parent) (str parent "/" href) href)
        parts (remove #(or (empty? %) (= "." %)) (s/split combined "/"))]
    (s/join "/"
            (reduce (fn [acc part]
                      (if (= ".." part)
                        (if (seq acc) (pop acc) acc)
                        (conj acc part)))
                    [] parts))))

(defn format-lines [text]
  (if (empty? text)
    []
    (mapv #(s/join "" (take 120 (seq (s/replace % "\t" "  "))))
          (take 60 (s/split-lines text)))))

(defn epub-order [parts read-part]
  (let [container (read-part "META-INF/container.xml")
        manifest-file (when container
                        (second (re-find #"full-path=[\"']([^\"']+)[\"']" container)))
        manifest (when manifest-file (read-part manifest-file))
        cut (when manifest-file (s/last-index-of manifest-file "/"))
        parent (if cut (subs manifest-file 0 cut) "")
        part-set (set parts)
        by-id (into {}
                    (keep (fn [tag]
                            (let [id (second (re-find #"\bid=[\"']([^\"']+)[\"']" tag))
                                  file (second (re-find #"\bhref=[\"']([^\"'#]+)[\"']" tag))]
                              (when (and id file)
                                [id (normalize-rel-path parent (decoded file))])))
                          (re-seq #"<(?:\w+:)?item\s+[^>]*>" (or manifest ""))))
        ordered (keep (fn [[_ id]] (get by-id id))
                      (re-seq #"<(?:\w+:)?itemref\s+[^>]*\bidref=[\"']([^\"']+)[\"']" (or manifest "")))]
    (if (seq ordered)
      (vec ordered)
      (vec (filter #(and (re-find #"(?i)\.x?html?$" %) (contains? part-set %)) parts)))))

(defn spreadsheet-text [xml shared]
  (s/join "\n"
          (take 60
                (keep (fn [[_ attrs content]]
                        (when (seq content)
                          (let [ref (second (re-find #"\br=\"([^\"]+)\"" attrs))
                                raw-val (second (re-find #"(?s)<v>(.*?)</v>" content))
                                value (when raw-val (decoded raw-val))
                                display (if (s/includes? attrs "t=\"s\"")
                                          (let [idx (try (parse-long value) (catch _ -1))]
                                            (or (get shared idx) value))
                                          (or value
                                              (plain-markup (s/replace content #"(?s)<f\b[^>]*>.*?</f>" ""))))]
                            (when (seq display) (str ref "  " display)))))
                      (re-seq #"(?s)<c\b([^>]*?)(?:/>|>(.*?)</c>)" xml)))))

(defn parse-zipinfo [out]
  (vec (keep (fn [line]
               (when-let [[_ size name]
                          (re-find #"^[-d][rwxstST-]{9}\s+\S+\s+\S+\s+(\d+)\s+\S+\s+\d+\s+\S+\s+\S+\s+\S+\s+(.+)$" line)]
                 [name (parse-long size)]))
             (s/split-lines out))))

(defn- safe-entry-name? [name]
  (and (string? name) (seq name)
       (not (re-find #"[\*\?\[]" name))))

(defn- safe-arg-path [path]
  (if (s/starts-with? path "-") (str "./" path) path))

(defn- archive-preview [path ext size]
  (when (> size max-archive)
    (throw "Document exceeds 128 MiB limit"))
  (let [[out code] (ec.sys/cmd "timeout" ["-k" "1" "2" "zipinfo" "-l" "--" path])]
    (when-not (zero? code) (throw "Archive read failed"))
    (let [entries (parse-zipinfo out)]
      (when (> (count entries) max-entries)
        (throw "Too many archive entries"))
      (let [sizes (into {} entries)
            parts (mapv first entries)
            remaining (atom max-archive-read)
            start (ec.core.time/monotonic-time :millisecond)
            read-part (fn [entry]
                        (let [entry-size (get sizes entry)]
                          (when (and entry-size
                                     (safe-entry-name? entry)
                                     (<= entry-size (min max-part @remaining))
                                     (< (- (ec.core.time/monotonic-time :millisecond) start) 2000))
                            (let [[data rc] (ec.sys/cmd "timeout" ["-k" "1" "2" "bsdtar" "-xOf" (safe-arg-path path) "--" entry])]
                              (when (zero? rc)
                                (swap! remaining - (count data))
                                data)))))
            sorted-parts (fn [pattern]
                           (let [matched (filter #(re-matches pattern %) parts)]
                             (mapv second
                                   (sort-by first
                                            (mapv (fn [name]
                                                    [(or (when-let [d (re-find #"\d+" name)]
                                                           (parse-long d))
                                                         0)
                                                     name])
                                                  matched)))))]
        (case ext
          "epub"
          (s/join "\n\n" (map plain-markup (keep read-part (take 8 (epub-order parts read-part)))))
          ("docx" "docm" "dotx")
          (when-let [xml (read-part "word/document.xml")] (plain-markup xml))
          ("xlsx" "xlsm" "xltx")
          (let [shared-xml (or (read-part "xl/sharedStrings.xml") "")
                shared (mapv plain-markup
                             (re-seq #"(?s)<si\b[^>]*>.*?</si>" shared-xml))]
            (s/join "\n\n"
                    (map #(spreadsheet-text % shared)
                         (keep read-part (take 3 (sorted-parts #"xl/worksheets/sheet\d+\.xml"))))))
          ("pptx" "pptm" "potx")
          (s/join "\n\n"
                  (map plain-markup
                       (keep read-part (take 8 (sorted-parts #"ppt/slides/slide\d+\.xml")))))
          ("odt" "ods" "odp")
          (when-let [xml (read-part "content.xml")] (plain-markup xml))
          "")))))

(defn- format-zip-entry [[name size]]
  (if (s/ends-with? name "/")
    (str "       dir  " name)
    (let [sz (human-size size)
          pad (s/join "" (repeat (max 1 (- 10 (count sz))) " "))]
      (str pad sz "  " name))))

(defn- list-zip [path detail]
  (let [[out code] (ec.sys/cmd "timeout" ["-k" "1" "2" "zipinfo" "-l" "--" path])]
    (when-not (zero? code) (throw "Archive listing failed"))
    (let [entries (parse-zipinfo out)
          n (count entries)
          shown (mapv format-zip-entry (take 60 entries))]
      [path (str detail " · " n (if (= 1 n) " entry" " entries")) shown []])))

(defn- list-archive [path detail size]
  (when (> size max-archive)
    (throw "Archive exceeds 128 MiB limit"))
  (let [[out code] (ec.sys/cmd "timeout" ["-k" "1" "2" "bsdtar" "-tf" (safe-arg-path path)])]
    (when-not (zero? code) (throw "Archive listing failed"))
    (let [entries (vec (remove empty? (s/split-lines out)))
          n (count entries)]
      [path (str detail " · " n (if (= 1 n) " entry" " entries"))
       (format-lines (s/join "\n" (take 60 entries))) []])))

(defn format-duration [seconds]
  (let [total (max 0 (int (+ 0.5 seconds)))
        h (quot total 3600)
        m (quot (mod total 3600) 60)
        sec (mod total 60)
        pad2 #(if (< % 10) (str "0" %) (str %))]
    (if (pos? h)
      (str h ":" (pad2 m) ":" (pad2 sec))
      (str m ":" (pad2 sec)))))

(defn safe-file-uri [path]
  (if (s/starts-with? path "/") (str "file:" path) (str "file:./" path)))

(defn- audio-preview [path detail]
  (let [[out code] (ec.sys/cmd "timeout"
                               ["-k" "1" "2" "ffprobe" "-v" "quiet" "-print_format" "json"
                                "-show_format" "-show_streams" (safe-file-uri path)])]
    (when-not (zero? code) (throw "Audio probe failed"))
    (let [info (ec.data.json/decode out)
          fmt (get info "format")
          stream (first (filter #(= "audio" (get % "codec_type")) (get info "streams")))
          tags (into {}
                     (map (fn [[k v]] [(s/lower-case (str k)) (str v)])
                          (merge (get stream "tags") (get fmt "tags"))))
          dur (try (when-let [d (or (get fmt "duration") (get stream "duration"))]
                     (format-duration (parse-double (str d))))
                   (catch _ nil))
          br (try (when-let [b (or (get fmt "bit_rate") (get stream "bit_rate"))]
                    (str (quot (parse-long (str b)) 1000) " kbps"))
                  (catch _ nil))
          sr (when-let [r (get stream "sample_rate")] (str r " Hz"))
          codec (get stream "codec_name")
          ch (or (get stream "channel_layout")
                 (when-let [c (get stream "channels")] (str c " ch")))
          lines (vec (remove nil?
                             [(when-let [v (get tags "title")] (str "Title: " v))
                              (when-let [v (get tags "artist")] (str "Artist: " v))
                              (when-let [v (get tags "album")] (str "Album: " v))
                              (when-let [v (or (get tags "date") (get tags "year"))] (str "Date: " v))
                              (when dur (str "Duration: " dur))
                              (when codec (str "Codec: " (s/join " · " (remove nil? [codec ch sr br]))))]))]
      [path detail lines []])))

(defn read-prefix [path blocks]
  (let [[data code] (ec.sys/cmd "dd" [(str "if=" path) "iflag=nofollow,nonblock"
                                     "bs=65536" (str "count=" blocks) "status=none"])]
    (when-not (zero? code) (throw "Read failed"))
    data))

(defn detect-mime [path]
  (let [[out code] (ec.sys/cmd "timeout" ["2" "file" "--brief" "--mime-type" "--" path])]
    (if (zero? code) (s/trim out) "application/octet-stream")))

(defn- ascii-space? [b]
  (or (= b 32) (= b 10) (= b 13) (= b 9)))

(defn parse-ppm-header [ppm]
  (let [total (ec.data.bytes/size ppm)]
    (when (and (>= total 11)
               (= 80 (ec.data.bytes/at ppm 0))
               (= 54 (ec.data.bytes/at ppm 1))
               (ascii-space? (ec.data.bytes/at ppm 2)))
      (let [read-int (fn [pos]
                       (loop [i pos]
                         (if (and (< i total) (ascii-space? (ec.data.bytes/at ppm i)))
                           (recur (inc i))
                           (loop [j i acc 0 digits 0]
                             (let [b (when (< j total) (ec.data.bytes/at ppm j))]
                               (if (and b (>= b 48) (<= b 57))
                                 (recur (inc j) (+ (* acc 10) (- b 48)) (inc digits))
                                 (when (pos? digits) [acc j])))))))]
        (when-let [[w i1] (read-int 3)]
          (when-let [[h i2] (read-int i1)]
            (when-let [[maxv i3] (read-int i2)]
              (when (and (= maxv 255) (< i3 total) (ascii-space? (ec.data.bytes/at ppm i3)))
                (let [offset (inc i3)]
                  (when (and (pos? w) (pos? h) (= total (+ offset (* w h 3))))
                    [w h offset]))))))))))

(defn ppm->boxes [ppm]
  (let [[w h offset] (or (parse-ppm-header ppm) (throw "Decode failed"))
        x0 (+ 384 (quot (- preview-w w) 2))
        y0 (+ 79 (quot (- preview-h h) 2))]
    (loop [x 0 y 0 start 0 color nil runs []]
      (if (= y h)
        runs
        (let [ink (when (< x w) (pixel ppm (+ offset (* 3 (+ x (* y w))))))
              next (if (and color (not= ink color))
                     (conj runs ["box" (+ x0 start) (+ y0 y) (- x start) 1 0 color])
                     runs)]
          (if ink
            (recur (inc x) y (if (= ink color) start x) ink next)
            (recur 0 (inc y) 0 nil next)))))))

(defn- thumbnail [path pdf?]
  (let [vf (str "scale=" preview-w ":" preview-h ":flags=lanczos:force_original_aspect_ratio=decrease")
        [ppm code]
        (if pdf?
          (let [[png rc] (ec.sys/cmd "timeout"
                                     ["-k" "1" "5" "pdftoppm" "-f" "1" "-l" "1"
                                      "-singlefile" "-scale-to" "504" "-png" "--" path])]
            (when-not (zero? rc) (throw "PDF decode failed"))
            (ec.sys/cmd "timeout"
                        ["-k" "1" "5" "ffmpeg" "-v" "quiet" "-protocol_whitelist" "pipe"
                         "-threads" "1" "-i" "pipe:0" "-frames:v" "1" "-vf" vf
                         "-threads" "1" "-pix_fmt" "rgb24" "-vcodec" "ppm" "-f" "image2pipe" "pipe:1"]
                        {:stdin png}))
          (ec.sys/cmd "timeout"
                      ["-k" "1" "5" "ffmpeg" "-v" "quiet" "-nostdin"
                       "-protocol_whitelist" "file,pipe" "-threads" "1"
                       "-i" (safe-file-uri path) "-frames:v" "1" "-vf" vf
                       "-threads" "1" "-pix_fmt" "rgb24" "-vcodec" "ppm" "-f" "image2pipe" "pipe:1"]))]
    (when-not (zero? code) (throw "Decode failed"))
    (ppm->boxes ppm)))

(defn sample [path]
  (let [[status info] (ec.io.files/lstat path)]
    (when-not (= :ok status) (throw "Not accessible"))
    (cond
      (:symlink? info)
      (let [[target rc] (ec.sys/cmd "readlink" ["--", path])]
        [path "Symlink" (if (zero? rc) [(str "→ " (s/trim target))] []) []])

      (not (:file? info))
      (throw "Not a regular file")

      (zero? (:size info))
      [path "0 B · Empty" [] []]

      :else
      (let [size (:size info)
            mime (detect-mime path)
            ext (extension path)
            detail (str (human-size size) " · " mime)]
        (cond
          (contains? documents ext)
          (let [text (or (archive-preview path ext size) "")]
            [path detail (format-lines text) []])

          (or (contains? zip-archives ext) (= mime "application/zip"))
          (list-zip path detail)

          (or (contains? tar-archives ext) (tar-compound? path) (contains? archive-mimes mime))
          (list-archive path detail size)

          (= mime "application/pdf")
          [path detail [] (thumbnail path true)]

          (and (s/starts-with? mime "image/") (not= mime "image/svg+xml"))
          (if (> size max-image)
            [path (str detail " · Too large") [] []]
            [path detail [] (thumbnail path false)])

          (s/starts-with? mime "video/")
          [path detail [] (thumbnail path false)]

          (s/starts-with? mime "audio/")
          (audio-preview path detail)

          :else
          (let [data (read-prefix path 1)]
            (if (s/includes? data "\u0000")
              [path (str detail " · Binary") [] []]
              (let [[clean _] (ec.sys/cmd "iconv" ["-c" "-f" "UTF-8" "-t" "UTF-8"] {:stdin data})]
                [path detail (format-lines clean) []]))))))))

(defn preview [path]
  (try (sample path)
       (catch _ [path "Preview unavailable" [] []])))
