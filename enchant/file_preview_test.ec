(ns file-preview-test (:require [file-preview :as fp] [clojure.string :as s]))

;; Pure helper checks
(assert (= "0 B" (fp/human-size 0)))
(assert (= "512 B" (fp/human-size 512)))
(assert (= "1.5 KiB" (fp/human-size 1536)))
(assert (= "2 MiB" (fp/human-size 2097152)))
(assert (= "0:05" (fp/format-duration 5.1)))
(assert (= "1:02:03" (fp/format-duration 3723.0)))
(assert (= "pdf" (fp/extension "/tmp/dir.v1/Report.PDF")))
(assert (= "" (fp/extension "/tmp/dir.v1/Makefile")))
(assert (= "" (fp/extension "/tmp/.hidden")))
(assert (fp/tar-compound? "/tmp/backup.tar.gz"))
(assert (fp/tar-compound? "/tmp/archive.TAR.ZST"))
(assert (not (fp/tar-compound? "/tmp/notes.txt")))
(assert (= "a < b & 'c' \"d\" e" (fp/decoded "a &lt; b &amp; &#39;c&#39; &quot;d&quot;&nbsp;e")))
(assert (= "Title\nBody cell\tval"
           (fp/plain-markup "<head><style>x{}</style></head><h1>Title</h1><p>Body cell</td><td>val</p>")))
(assert (= "text/ch1.xhtml" (fp/normalize-rel-path "OEBPS" "../text/ch1.xhtml")))
(assert (= "OEBPS/ch1.xhtml" (fp/normalize-rel-path "OEBPS" "./ch1.xhtml")))
(assert (= "file:/tmp/a:b.mp4" (fp/safe-file-uri "/tmp/a:b.mp4")))
(assert (= "file:./-weird.mp4" (fp/safe-file-uri "-weird.mp4")))
(assert (= [["a.txt" 5] ["dir/b c.xml" 120]]
           (fp/parse-zipinfo
             (str "Archive:  t.zip\n"
                  "Zip file size: 187 bytes, number of entries: 2\n"
                  "-rw-r--r--  2.0 unx        5 bX        7 defN 26-Dec-22 10:08 a.txt\n"
                  "-rw-r--r--  2.0 unx      120 bX       80 defN 26-Dec-22 10:08 dir/b c.xml\n"
                  "2 files, 125 bytes uncompressed\n"))))

(let [sheet "<sheetData><row><c r=\"A1\" t=\"s\"><v>0</v></c><c r=\"B1\"><v>42</v></c><c r=\"C1\"><f>SUM(B1)</f><is><t>ok</t></is></c></row></sheetData>"]
  (assert (= "A1  Revenue\nB1  42\nC1  ok" (fp/spreadsheet-text sheet ["Revenue"]))))

(let [files {"META-INF/container.xml" "<container><rootfile full-path=\"OEBPS/content.opf\"/></container>"
             "OEBPS/content.opf" "<package><manifest><item id=\"c2\" href=\"ch2.xhtml\"/><item id=\"c1\" href=\"ch1.xhtml\"/></manifest><spine><itemref idref=\"c1\"/><itemref idref=\"c2\"/></spine></package>"}]
  (assert (= ["OEBPS/ch1.xhtml" "OEBPS/ch2.xhtml"]
             (fp/epub-order ["META-INF/container.xml" "OEBPS/content.opf" "OEBPS/ch1.xhtml" "OEBPS/ch2.xhtml"]
                            #(get files %)))))

(defn- make-archive [dir archive format entries]
  (let [stage (str dir "/stage-" (ec.core.time/monotonic-time :nanosecond))]
    (doseq [[rel content] entries]
      (let [full (str stage "/" rel)
            cut (s/last-index-of full "/")
            parent (subs full 0 cut)]
        (ec.sys/cmd "mkdir" ["-p" parent])
        (spit full content)))
    (let [args (if (= format :zip)
                 (into ["--format" "zip" "-cf" archive "-C" stage] (mapv first entries))
                 (into ["-czf" archive "-C" stage] (mapv first entries)))
          [_ rc] (ec.sys/cmd "bsdtar" args)]
      (assert (zero? rc) (str "Failed to create archive " archive)))
    (ec.sys/cmd "rm" ["-rf" stage])))

(let [[raw _] (ec.sys/cmd "mktemp" ["-d"])
      dir (s/trim raw)]
  (try
    ;; Text file: tabs expanded, lines capped at 60, line length capped at 120
    (let [txt (str dir "/notes.txt")
          long-line (s/join "" (repeat 150 "x"))
          body (s/join "\n" (concat [(str "a\tb") long-line] (mapv #(str "row " %) (range 70))))]
      (spit txt body)
      (let [[p detail lines image] (fp/preview txt)]
        (assert (= txt p))
        (assert (s/includes? detail "text/plain"))
        (assert (= 60 (count lines)))
        (assert (= "a  b" (first lines)))
        (assert (= 120 (count (second lines))))
        (assert (empty? image))))

    ;; Empty file
    (let [empty-file (str dir "/empty.txt")]
      (spit empty-file "")
      (let [[p detail lines image] (fp/preview empty-file)]
        (assert (= empty-file p))
        (assert (= "0 B · Empty" detail))
        (assert (empty? lines))
        (assert (empty? image))))

    ;; Binary file
    (let [bin-file (str dir "/data.bin")]
      (ec.sys/cmd "dd" ["if=/dev/zero" (str "of=" bin-file) "bs=32" "count=1" "status=none"])
      (let [[p detail lines image] (fp/preview bin-file)]
        (assert (= bin-file p))
        (assert (s/includes? detail "Binary"))
        (assert (empty? lines))
        (assert (empty? image))))

    ;; Symlink shows target without following
    (let [link (str dir "/link.txt")]
      (ec.sys/cmd "ln" ["-s" (str dir "/notes.txt") link])
      (let [[p detail lines image] (fp/preview link)]
        (assert (= link p))
        (assert (= "Symlink" detail))
        (assert (= [(str "→ " dir "/notes.txt")] lines))
        (assert (empty? image))))

    ;; Zip archive lists entries with sizes
    (let [z (str dir "/bundle.zip")]
      (make-archive dir z :zip [["README.md" "hello world"]
                                ["src/app.ec" "(println 1)"]])
      (let [[p detail lines image] (fp/preview z)]
        (assert (= z p))
        (assert (s/includes? detail "2 entries"))
        (assert (= 2 (count lines)))
        (assert (some #(s/includes? % "README.md") lines))
        (assert (some #(s/includes? % "src/app.ec") lines))
        (assert (empty? image))))

    ;; Tar.gz archive lists entries
    (let [tgz (str dir "/release.tar.gz")]
      (make-archive dir tgz :tgz [["bin/run" "#!/bin/sh"]
                                  ["docs/guide.txt" "hello"]])
      (let [[p detail lines image] (fp/preview tgz)]
        (assert (= tgz p))
        (assert (s/includes? detail "2 entries"))
        (assert (some #(s/includes? % "bin/run") lines))
        (assert (some #(s/includes? % "docs/guide.txt") lines))
        (assert (empty? image))))

    ;; Audio metadata preview
    (let [ogg (str dir "/tone.ogg")
          [_ rc] (ec.sys/cmd "ffmpeg" ["-v" "quiet" "-y" "-f" "lavfi" "-i" "sine=frequency=440:duration=2"
                                       "-metadata" "title=Test Track" "-metadata" "artist=Cloncher" ogg])]
      (assert (zero? rc))
      (let [[p detail lines image] (fp/preview ogg)]
        (assert (= ogg p))
        (assert (s/includes? detail "audio/"))
        (assert (some #(= "Title: Test Track" %) lines))
        (assert (some #(= "Artist: Cloncher" %) lines))
        (assert (some #(s/starts-with? % "Duration: 0:02") lines))
        (assert (empty? image))))

    ;; SVG previewed as text
    (let [svg (str dir "/icon.svg")]
      (spit svg "<svg xmlns=\"http://www.w3.org/2000/svg\"><rect width=\"10\" height=\"10\"/></svg>")
      (let [[p detail lines image] (fp/preview svg)]
        (assert (= svg p))
        (assert (s/includes? detail "image/svg+xml"))
        (assert (s/includes? (first lines) "<svg"))
        (assert (empty? image))))

    ;; PNG image thumbnail at 1px scanline height, centered
    (let [png (str dir "/magenta.png")
          [_ rc] (ec.sys/cmd "magick" ["-size" "400x200" "xc:#ff00ff" png])]
      (assert (zero? rc))
      (let [[p detail lines image] (fp/preview png)]
        (assert (= png p))
        (assert (s/includes? detail "image/png"))
        (assert (empty? lines))
        (assert (= 118 (count image)))
        (assert (every? #(= 1 (nth % 4)) image))
        (assert (some #(and (= "box" (first %)) (= 236 (nth % 3)) (s/starts-with? (last %) "#ff00f")) image))))

    ;; PDF thumbnail
    (let [pdf (str dir "/doc.pdf")
          [_ rc] (ec.sys/cmd "magick" ["-size" "120x120" "xc:#00ff00" pdf])]
      (assert (zero? rc))
      (let [[p detail lines image] (fp/preview pdf)]
        (assert (= pdf p))
        (assert (s/includes? detail "application/pdf"))
        (assert (empty? lines))
        (assert (some #(and (= "box" (first %)) (s/starts-with? (last %) "#00ff")) image))))

    ;; Video thumbnail
    (let [mp4 (str dir "/clip.mp4")
          [_ rc] (ec.sys/cmd "ffmpeg" ["-v" "quiet" "-y" "-f" "lavfi" "-i" "color=c=blue:s=64x64:d=0.2"
                                       "-pix_fmt" "yuv420p" mp4])]
      (assert (zero? rc))
      (let [[p detail lines image] (fp/preview mp4)]
        (assert (= mp4 p))
        (assert (s/includes? detail "video/"))
        (assert (empty? lines))
        (assert (seq image))))

    ;; DOCX document preview
    (let [docx (str dir "/memo.docx")]
      (make-archive dir docx :zip [["word/document.xml" "<w:document><w:body><w:p><w:t>Hello DOCX</w:t></w:p></w:body></w:document>"]])
      (let [[p _ lines image] (fp/preview docx)]
        (assert (= docx p))
        (assert (= ["Hello DOCX"] lines))
        (assert (empty? image))))

    ;; XLSX spreadsheet preview
    (let [xlsx (str dir "/budget.xlsx")]
      (make-archive dir xlsx :zip [["xl/sharedStrings.xml" "<sst><si><t>Total</t></si></sst>"]
                                   ["xl/worksheets/sheet1.xml" "<worksheet><sheetData><row><c r=\"A1\" t=\"s\"><v>0</v></c><c r=\"B1\"><v>99</v></c></row></sheetData></worksheet>"]])
      (let [[p _ lines image] (fp/preview xlsx)]
        (assert (= xlsx p))
        (assert (= ["A1  Total" "B1  99"] lines))
        (assert (empty? image))))

    ;; PPTX slides ordered numerically
    (let [pptx (str dir "/deck.pptx")]
      (make-archive dir pptx :zip [["ppt/slides/slide2.xml" "<p:sld><a:t>Second slide</a:t></p:sld>"]
                                   ["ppt/slides/slide1.xml" "<p:sld><a:t>First slide</a:t></p:sld>"]])
      (let [[p _ lines image] (fp/preview pptx)]
        (assert (= pptx p))
        (assert (= ["First slide" "" "Second slide"] lines))
        (assert (empty? image))))

    ;; ODT document preview
    (let [odt (str dir "/letter.odt")]
      (make-archive dir odt :zip [["content.xml" "<office:text><text:p>OpenDocument hello</text:p></office:text>"]])
      (let [[p _ lines image] (fp/preview odt)]
        (assert (= odt p))
        (assert (= ["OpenDocument hello"] lines))
        (assert (empty? image))))

    ;; EPUB spine order preview
    (let [epub (str dir "/book.epub")]
      (make-archive dir epub :zip [["META-INF/container.xml" "<container><rootfile full-path=\"OEBPS/content.opf\"/></container>"]
                                   ["OEBPS/content.opf" "<package><manifest><item id=\"b\" href=\"p2.xhtml\"/><item id=\"a\" href=\"p1.xhtml\"/></manifest><spine><itemref idref=\"a\"/><itemref idref=\"b\"/></spine></package>"]
                                   ["OEBPS/p2.xhtml" "<html><body><p>Chapter Two</p></body></html>"]
                                   ["OEBPS/p1.xhtml" "<html><body><p>Chapter One</p></body></html>"]])
      (let [[p _ lines image] (fp/preview epub)]
        (assert (= epub p))
        (assert (= ["Chapter One" "" "Chapter Two"] lines))
        (assert (empty? image))))

    ;; Missing file
    (let [missing (str dir "/nope.txt")
          [p detail lines image] (fp/preview missing)]
      (assert (= missing p))
      (assert (= "Preview unavailable" detail))
      (assert (empty? lines))
      (assert (empty? image)))

    (finally
      (ec.sys/cmd "rm" ["-rf" dir]))))

(println "file preview tests passed")
