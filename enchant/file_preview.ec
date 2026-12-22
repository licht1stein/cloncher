(ns file-preview (:require [ec.str :as s]))

;; Bounded native Enchant file previews. Archive entries are read as data
;; via zipinfo/bsdtar and are never extracted to disk.
(def max-part 4194304)
(def max-archive-read 16777216)
(def max-archive 134217728)
(def max-image 67108864)
(def max-entries 8192)

(def documents
  #{"epub" "docx" "docm" "dotx" "xlsx" "xlsm" "xltx" "pptx" "pptm" "potx" "odt" "ods" "odp"})

(def hex
  (let [digits (vec (seq "0123456789abcdef"))]
    (mapv #(str (nth digits (quot % 16)) (nth digits (mod % 16))) (range 256))))

(defn pixel [rgb i]
  (str "#" (nth hex (ec.data.bytes/at rgb i))
       (nth hex (ec.data.bytes/at rgb (+ i 1)))
       (nth hex (ec.data.bytes/at rgb (+ i 2)))))

(defn extension [path]
  (let [name (last (s/split (str path) "/"))
        dot (s/last-index-of name ".")]
    (if (and dot (pos? dot))
      (s/lower-case (subs name (inc dot)))
      "")))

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
                            (let [[data rc] (ec.sys/cmd "timeout" ["-k" "1" "2" "bsdtar" "-xOf" path "--" entry])]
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

(defn read-prefix [path blocks]
  (let [[data code] (ec.sys/cmd "dd" [(str "if=" path) "iflag=nofollow,nonblock"
                                     "bs=65536" (str "count=" blocks) "status=none"])]
    (when-not (zero? code) (throw "Read failed"))
    data))

(defn detect-mime [path]
  (let [[out code] (ec.sys/cmd "timeout" ["2" "file" "--brief" "--mime-type" "--" path])]
    (if (zero? code) (s/trim out) "application/octet-stream")))

(defn safe-file-uri [path]
  (if (s/starts-with? path "/") (str "file:" path) (str "file:./" path)))

(defn rgb->boxes [rgb]
  (when-not (= (count rgb) (* 118 126 3)) (throw "Decode failed"))
  (loop [x 0 y 0 start 0 color nil runs []]
    (if (= y 126)
      runs
      (let [ink (when (< x 118) (pixel rgb (* 3 (+ x (* y 118)))))
            next (if (and color (not= ink color))
                   (conj runs ["box" (+ 384 (* 2 start)) (+ 79 (* 2 y)) (* 2 (- x start)) 2 0 color])
                   runs)]
        (if ink
          (recur (inc x) y (if (= ink color) start x) ink next)
          (recur 0 (inc y) 0 nil next))))))

(defn- thumbnail [path pdf?]
  (let [vf "scale=118:126:force_original_aspect_ratio=decrease,pad=118:126:(ow-iw)/2:(oh-ih)/2:0x1f2c27"
        [rgb code]
        (if pdf?
          (let [[png rc] (ec.sys/cmd "timeout"
                                     ["-k" "1" "5" "pdftoppm" "-f" "1" "-l" "1"
                                      "-singlefile" "-scale-to" "252" "-png" "--" path])]
            (when-not (zero? rc) (throw "PDF decode failed"))
            (ec.sys/cmd "timeout"
                        ["-k" "1" "5" "ffmpeg" "-v" "quiet" "-protocol_whitelist" "pipe"
                         "-threads" "1" "-i" "pipe:0" "-frames:v" "1" "-vf" vf
                         "-threads" "1" "-pix_fmt" "rgb24" "-f" "rawvideo" "pipe:1"]
                        {:stdin png}))
          (ec.sys/cmd "timeout"
                      ["-k" "1" "5" "ffmpeg" "-v" "quiet" "-nostdin"
                       "-protocol_whitelist" "file,pipe" "-threads" "1"
                       "-i" (safe-file-uri path) "-frames:v" "1" "-vf" vf
                       "-threads" "1" "-pix_fmt" "rgb24" "-f" "rawvideo" "pipe:1"]))]
    (when-not (zero? code) (throw "Decode failed"))
    (rgb->boxes rgb)))

(defn sample [path]
  (let [[status info] (ec.io.files/lstat path)]
    (when-not (and (= :ok status) (:file? info)) (throw "Not a regular file"))
    (let [size (:size info)]
      (if (zero? size)
        [path (str size " B · Empty") [] []]
        (let [mime (detect-mime path)
              ext (extension path)
              detail (str size " B · " mime)]
          (cond
            (contains? documents ext)
            (let [text (or (archive-preview path ext size) "")]
              [path detail (format-lines text) []])

            (= mime "application/pdf")
            [path detail [] (thumbnail path true)]

            (and (s/starts-with? mime "image/") (not= mime "image/svg+xml"))
            (if (> size max-image)
              [path (str detail " · Too large") [] []]
              [path detail [] (thumbnail path false)])

            (s/starts-with? mime "video/")
            [path detail [] (thumbnail path false)]

            :else
            (let [data (read-prefix path 1)]
              (if (s/includes? data "\u0000")
                [path (str detail " · Binary") [] []]
                (let [[clean _] (ec.sys/cmd "iconv" ["-c" "-f" "UTF-8" "-t" "UTF-8"] {:stdin data})]
                  [path detail (format-lines clean) []])))))))))

(defn preview [path]
  (try (sample path)
       (catch _ [path "Preview unavailable" [] []])))
