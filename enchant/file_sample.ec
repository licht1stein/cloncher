(ns file-sample (:require [ec.str :as s]))

;; Run in the existing asynchronous probe slot. File names are never shell
;; input, decoder arguments or URLs. Only regular, non-symlink files qualify.
(defn read-prefix [path blocks]
  (let [[data code] (ec.sys/cmd "dd" [(str "if=" path) "iflag=nofollow,nonblock"
                                     "bs=65536" (str "count=" blocks) "status=none"])]
    (when-not (zero? code) (throw "Read failed"))
    data))

(def hex
  (let [digits (vec (seq "0123456789abcdef"))]
    (mapv #(str (nth digits (quot % 16)) (nth digits (mod % 16))) (range 256))))

(defn pixel [rgb i]
  (str "#" (nth hex (ec.data.bytes/at rgb i))
       (nth hex (ec.data.bytes/at rgb (+ i 1))) (nth hex (ec.data.bytes/at rgb (+ i 2)))))

;; Only codecs are external. Convert fixed-size RGB into the same scanline
;; command format as application artwork, with no image files on disk.
(defn thumbnail [data pdf]
  (let [input (if pdf
                (first (ec.sys/cmd "pdftoppm" ["-singlefile" "-scale-to" "252" "-png" "-"]
                                   {:stdin data})) data)
        [rgb code] (ec.sys/cmd "ffmpeg"
                     ["-v" "quiet" "-protocol_whitelist" "pipe" "-threads" "1" "-i" "pipe:0"
                      "-frames:v" "1" "-vf"
                      "scale=118:126:force_original_aspect_ratio=decrease,pad=118:126:(ow-iw)/2:(oh-ih)/2:0x1f2c27"
                      "-threads" "1" "-pix_fmt" "rgb24" "-f" "rawvideo" "pipe:1"]
                     {:stdin input})]
    (when-not (and (zero? code) (= (count rgb) (* 118 126 3))) (throw "Decode failed"))
    (loop [x 0 y 0 start 0 color nil runs []]
      (if (= y 126) runs
        (let [ink (when (< x 118) (pixel rgb (* 3 (+ x (* y 118)))))
              next (if (and color (not= ink color))
                     (conj runs ["box" (+ 384 (* 2 start)) (+ 79 (* 2 y)) (* 2 (- x start)) 2 0 color])
                     runs)]
          (if ink (recur (inc x) y (if (= ink color) start x) ink next)
            (recur 0 (inc y) 0 nil next)))))))

(defn sample [path]
  (let [[status info] (ec.io.files/lstat path)]
    (when-not (and (= :ok status) (:file? info)) (throw "Not a regular file"))
    (let [size (:size info) detail (str size " B")
          data (read-prefix path 1)
          pdf (s/starts-with? data "%PDF-")
          media (or pdf (contains? #{"png" "jpg" "jpeg" "gif" "webp" "bmp" "tif" "tiff"
                                     "mp4" "webm" "mov" "mkv"}
                                   (s/lower-case (last (s/split path ".")))))]
      (cond
        (zero? size) [path (str detail " · Empty") [] []]
        (and media (> size 16777216)) [path (str detail " · Too large") [] []]
        media [path (str detail (if pdf " · PDF" " · Media")) []
               (thumbnail (if (> size 65536) (read-prefix path 256) data) pdf)]
        (s/includes? data "\u0000") [path (str detail " · Binary") [] []]
        :else
        (let [[clean _] (ec.sys/cmd "iconv" ["-c" "-f" "UTF-8" "-t" "UTF-8"] {:stdin data})]
          [path (str detail " · Text")
           (mapv #(s/join "" (take 120 (seq (s/replace % "\t" "  "))))
                 (take 60 (s/split-lines clean))) []])))))

(let [path (first (ec.sys/argv))]
  (println (ec.data.json/encode (try (sample path) (catch _ [path "Preview unavailable" [] []])))))
