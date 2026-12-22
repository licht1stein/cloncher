(ns screenshot-logic (:require [ec.str :as s]))

;; Pure geometry, SHM format mapping, arrow/stamp/blur rendering args,
;; toolbar layout/hit-testing, and CLI parsing for native Enchant screenshots.

(def shm-formats
  {0 "bgra"           ;; WL_SHM_FORMAT_ARGB8888
   1 "bgr0"           ;; WL_SHM_FORMAT_XRGB8888
   875708993 "rgba"   ;; WL_SHM_FORMAT_ABGR8888 ('AB24')
   875709016 "rgb0"}) ;; WL_SHM_FORMAT_XBGR8888 ('XB24')

(def palette
  [{:key :red    :name "Red"    :hex "#ff5555" :argb 0xffff5555 :hl "\u0022\u0022\u0066\u0066"}
   {:key :green  :name "Green"  :hex "#b9d65b" :argb 0xffb9d65b :hl "\u0024\u0055\u004a\u0066"}
   {:key :yellow :name "Yellow" :hex "#f1fa8c" :argb 0xfff1fa8c :hl "\u0038\u0064\u0060\u0066"}
   {:key :blue   :name "Blue"   :hex "#8be9fd" :argb 0xff8be9fd :hl "\u0065\u005d\u0037\u0066"}])

(def toolbar-w 792)
(def toolbar-h 46)

;; Clickable toolbar buttons in local toolbar coordinates [0..toolbar-w, 0..toolbar-h]
(def toolbar-buttons
  [{:id :tool-arrow     :kind :tool   :tool :arrow     :label "󰁔 Arrow" :x 10  :y 7 :w 86 :h 32}
   {:id :tool-rect      :kind :tool   :tool :rect      :label "󰄱 Rect"  :x 102 :y 7 :w 78 :h 32}
   {:id :tool-stamp     :kind :tool   :tool :stamp     :label "󰎤 #1"    :x 186 :y 7 :w 68 :h 32}
   {:id :tool-highlight :kind :tool   :tool :highlight :label "󰸱 Hi"    :x 260 :y 7 :w 62 :h 32}
   {:id :tool-blur      :kind :tool   :tool :blur      :label "󰂵 Blur"  :x 328 :y 7 :w 74 :h 32}
   {:id :color-0        :kind :color  :idx 0                             :x 420 :y 11 :w 24 :h 24}
   {:id :color-1        :kind :color  :idx 1                             :x 450 :y 11 :w 24 :h 24}
   {:id :color-2        :kind :color  :idx 2                             :x 480 :y 11 :w 24 :h 24}
   {:id :color-3        :kind :color  :idx 3                             :x 510 :y 11 :w 24 :h 24}
   {:id :act-undo       :kind :action :action :undo    :label "󰕌 Undo"  :x 552 :y 7 :w 68 :h 32}
   {:id :act-copy       :kind :action :action :copy    :label "󰆏 Copy"  :x 626 :y 7 :w 68 :h 32}
   {:id :act-save       :kind :action :action :save    :label "󰆓 Save"  :x 700 :y 7 :w 68 :h 32}
   {:id :act-cancel     :kind :action :action :cancel  :label "󰅖"       :x 772 :y 7 :w 14 :h 32}])

(defn toolbar-rect [cw ch]
  {:x (quot (- cw toolbar-w) 2)
   :y (- ch toolbar-h 14)
   :w toolbar-w
   :h toolbar-h})

(defn toolbar-hit [px py cw ch]
  (let [{:keys [x y w h]} (toolbar-rect cw ch)
        lx (- px x)
        ly (- py y)]
    (when (and (>= lx 0) (< lx w) (>= ly 0) (< ly h))
      (first (filter (fn [btn]
                       (and (>= lx (:x btn)) (< lx (+ (:x btn) (:w btn)))
                            (>= ly (:y btn)) (< ly (+ (:y btn) (:h btn)))))
                     toolbar-buttons)))))

(defn pix-fmt [wl-format]
  (get shm-formats wl-format))

(defn pick-buffer [buffers]
  (or (first (filter #(contains? shm-formats (:format %)) buffers))
      nil))

(defn normalize-box [[x1 y1] [x2 y2] max-w max-h]
  (let [clamp (fn [v hi] (max 0 (min hi v)))
        ax (clamp x1 max-w) ay (clamp y1 max-h)
        bx (clamp x2 max-w) by (clamp y2 max-h)
        x (min ax bx) y (min ay by)
        w (- (max ax bx) x) h (- (max ay by) y)]
    {:x x :y y :w w :h h}))

(defn valid-box? [{:keys [w h]}]
  (and (integer? w) (integer? h) (>= w 4) (>= h 4)))

(defn valid-arrow? [[x1 y1] [x2 y2]]
  (let [dx (- x2 x1) dy (- y2 y1)]
    (>= (+ (* dx dx) (* dy dy)) 64)))

(defn next-stamp-number [items]
  (inc (count (filter #(= :stamp (:tool %)) items))))

(defn format-slurp [{:keys [x y w h]}]
  (str x "," y " " w "x" h))

(defn- safe-ratio [num den]
  (let [d (double den)]
    (if (not= d 0) (/ (double num) d) 1.0)))

(defn fit-image
  "Compute centered display rectangle {:x :y :w :h} for an image of size
   (img-w, img-h) inside a logical canvas (cw, ch) with margin and bottom toolbar."
  [img-w img-h cw ch]
  (let [pad 24
        bar 72
        avail-w (max 64 (- cw (* 2 pad)))
        avail-h (max 64 (- ch pad bar))
        scale (min 2.0 (safe-ratio avail-w img-w) (safe-ratio avail-h img-h))
        dw (max 1 (int (+ 0.5 (* img-w scale))))
        dh (max 1 (int (+ 0.5 (* img-h scale))))
        dx (quot (- cw dw) 2)
        dy (+ pad (quot (- avail-h dh) 2))]
    {:x dx :y dy :w dw :h dh}))

(defn display->image-pt [[x y] disp-w disp-h img-w img-h]
  (let [sx (safe-ratio img-w disp-w)
        sy (safe-ratio img-h disp-h)]
    [(max 0 (min img-w (int (+ 0.5 (* x sx)))))
     (max 0 (min img-h (int (+ 0.5 (* y sy)))))]))

(defn display->image-box
  "Map a logical box relative to the displayed image rect back to image pixels."
  [{:keys [x y w h]} disp-w disp-h img-w img-h]
  (let [sx (safe-ratio img-w disp-w)
        sy (safe-ratio img-h disp-h)
        ix (max 0 (min img-w (int (+ 0.5 (* x sx)))))
        iy (max 0 (min img-h (int (+ 0.5 (* y sy)))))
        iw (max 1 (min (- img-w ix) (int (+ 0.5 (* w sx)))))
        ih (max 1 (min (- img-h iy) (int (+ 0.5 (* h sy)))))]
    {:x ix :y iy :w iw :h ih}))

(defn map-item-to-image
  "Map a display-space annotation item into image pixel coordinates."
  [item disp-w disp-h img-w img-h]
  (let [color (:hex (nth palette (:color-idx item)))]
    (case (:tool item)
      :arrow
      (let [[x1 y1] (display->image-pt (:from item) disp-w disp-h img-w img-h)
            [x2 y2] (display->image-pt (:to item) disp-w disp-h img-w img-h)]
        {:tool :arrow :color color :x1 x1 :y1 y1 :x2 x2 :y2 y2})

      :stamp
      (let [[ix iy] (display->image-pt [(:x item) (:y item)] disp-w disp-h img-w img-h)]
        {:tool :stamp :color color :x ix :y iy :n (:n item)})

      (assoc (display->image-box item disp-w disp-h img-w img-h)
             :tool (:tool item) :color color))))

(defn arrow-geometry
  "Compute shaft end and barbed chevron arrowhead vertices for an arrow from (x1,y1) to (x2,y2)."
  [x1 y1 x2 y2 head-len head-w]
  (let [dx (double (- x2 x1))
        dy (double (- y2 y1))
        dist (ec.math/sqrt (+ (* dx dx) (* dy dy)))]
    (if (not= dist 0)
      (let [ux (/ dx dist)
            uy (/ dy dist)
            px (- 0.0 uy)
            py ux
            hl (min (double head-len) (* dist 0.42))
            hw (* hl (safe-ratio head-w head-len))
            ;; Barbed notch sits 22% forward from the wing base for a sleek chevron head
            notch-len (* hl 0.78)
            nx (- (double x2) (* ux notch-len))
            ny (- (double y2) (* uy notch-len))
            bx (- (double x2) (* ux hl))
            by (- (double y2) (* uy hl))
            lx (int (+ 0.5 (+ bx (* px hw))))
            ly (int (+ 0.5 (+ by (* py hw))))
            rx (int (+ 0.5 (- bx (* px hw))))
            ry (int (+ 0.5 (- by (* py hw))))]
        {:shaft-x2 (int (+ 0.5 nx))
         :shaft-y2 (int (+ 0.5 ny))
         :tip [x2 y2]
         :left [lx ly]
         :notch [(int (+ 0.5 nx)) (int (+ 0.5 ny))]
         :right [rx ry]})
      {:shaft-x2 x2 :shaft-y2 y2 :tip [x2 y2] :left [x2 y2] :notch [x2 y2] :right [x2 y2]})))

(defn arrow-preview-dots
  "Return N evenly spaced [x y] points along an arrow for 120fps subsurface drag preview."
  [[x1 y1] [x2 y2] n]
  (let [steps (max 2 n)]
    (mapv (fn [i]
            (let [t (safe-ratio i steps)]
              [(int (+ 0.5 (+ x1 (* (- x2 x1) t))))
               (int (+ 0.5 (+ y1 (* (- y2 y1) t))))]))
          (range (inc steps)))))

(defn- signed-offset [n]
  (if (>= n 0) (str "+" n) (str n)))

(defn magick-annotation-args
  "Build ImageMagick CLI drawing/pixelate-blur arguments for annotations.
   When overlay? is true (transparent xc:none live preview), :blur renders
   as a frosted translucent box; final export applies unreadable mosaic pixelation."
  ([annotations img-w img-h] (magick-annotation-args annotations img-w img-h false))
  ([annotations img-w img-h overlay?]
   (let [dim (max img-w img-h)
         thick (max 3 (quot dim 340))
         radius (max 6 (quot dim 140))
         sh (max 2 (quot thick 2))
         head-len (max 16 (int (+ 0.5 (* thick 4.2))))
         head-w (max 9 (int (+ 0.5 (* thick 2.2))))
         stamp-r (max 14 (quot dim 115))
         stamp-pt (max 15 (int (+ 0.5 (* stamp-r 1.15))))
         block (max 14 (quot dim 120))
         cx-mid (quot img-w 2)
         cy-mid (quot img-h 2)]
     (reduce
       (fn [acc item]
         (case (:tool item)
           :rect
           (let [{:keys [x y w h color]} item
                 r (min radius (quot w 4) (quot h 4))]
             (into acc ["-fill" "none" "-stroke" "#00000055" "-strokewidth" (str (+ thick 2))
                        "-draw" (str "roundrectangle " (+ x sh) "," (+ y sh) " "
                                     (+ x w sh) "," (+ y h sh) " " r "," r)
                        "-fill" "none" "-stroke" color "-strokewidth" (str thick)
                        "-draw" (str "roundrectangle " x "," y " " (+ x w) "," (+ y h) " " r "," r)]))

           :highlight
           (let [{:keys [x y w h color]} item
                 r (min (max 4 (quot radius 2)) (quot w 4) (quot h 4))]
             (into acc ["-fill" (str color "4a") "-stroke" "none"
                        "-draw" (str "roundrectangle " x "," y " " (+ x w) "," (+ y h) " " r "," r)]))

           :blur
           (let [{:keys [x y w h]} item
                 bw (max 2 (quot w block))
                 bh (max 2 (quot h block))
                 r (min 6 (quot w 4) (quot h 4))]
             (if overlay?
               (into acc ["-fill" "#182420e0" "-stroke" "#344c42" "-strokewidth" "1"
                          "-draw" (str "roundrectangle " x "," y " " (+ x w) "," (+ y h) " " r "," r)])
               (into acc ["(" "+clone" "-crop" (str w "x" h "+" x "+" y) "+repage"
                          "-scale" (str bw "x" bh "!")
                          "-filter" "Point" "-resize" (str w "x" h "!") ")"
                          "-geometry" (str "+" x "+" y) "-composite"])))

           :arrow
           (let [{:keys [x1 y1 x2 y2 color]} item
                 {:keys [shaft-x2 shaft-y2 tip left notch right]}
                 (arrow-geometry x1 y1 x2 y2 head-len head-w)
                 poly (fn [dx dy]
                        (str "polygon " (+ (first tip) dx) "," (+ (second tip) dy) " "
                             (+ (first left) dx) "," (+ (second left) dy) " "
                             (+ (first notch) dx) "," (+ (second notch) dy) " "
                             (+ (first right) dx) "," (+ (second right) dy)))]
             (into acc ["-fill" "#00000050" "-stroke" "#00000050" "-strokewidth" (str (+ thick 2))
                        "-draw" (str "stroke-linecap round line " (+ x1 sh) "," (+ y1 sh)
                                     " " (+ shaft-x2 sh) "," (+ shaft-y2 sh))
                        "-stroke" "none" "-draw" (poly sh sh)
                        "-fill" color "-stroke" color "-strokewidth" (str thick)
                        "-draw" (str "stroke-linecap round line " x1 "," y1 " " shaft-x2 "," shaft-y2)
                        "-stroke" "none" "-draw" (poly 0 0)]))

           :stamp
           (let [{:keys [x y n color]} item
                 dx (- x cx-mid)
                 dy (- y cy-mid)
                 ring (max 2 (quot stamp-r 8))
                 text-color (if (= color "#f1fa8c") "#0a1512" "#ffffff")]
             (into acc ["-fill" "#00000055" "-stroke" "none"
                        "-draw" (str "circle " (+ x sh) "," (+ y sh 1) " " (+ x sh) "," (+ (- y stamp-r) sh 1))
                        "-fill" color "-stroke" "#ffffff" "-strokewidth" (str ring)
                        "-draw" (str "circle " x "," y " " x "," (- y stamp-r))
                        "-fill" text-color "-stroke" "none"
                        "-font" "DejaVu-Sans-Bold" "-pointsize" (str stamp-pt)
                        "-gravity" "Center"
                        "-annotate" (str (signed-offset dx) (signed-offset dy)) (str n)
                        "-gravity" "NorthWest"]))

           acc))
       [] annotations))))

(defn toolbar-magick-args
  "Build HiDPI transparent rounded-pill toolbar draw args using the active theme."
  [tool color-idx items scale font colors]
  (let [s (fn [n] (int (+ 0.5 (* (double scale) (double n)))))
        pw (s toolbar-w)
        ph (s toolbar-h)
        bg (str (get colors "terminal_background" "#0a1512") "ee")
        surface (get colors "surface_container_low" "#1f2c27")
        outline (get colors "outline_variant" "#344c42")
        primary (get colors "primary" "#b9d65b")
        on-primary (get colors "on_primary" "#233600")
        fg (get colors "terminal_foreground" "#dae5df")
        next-n (next-stamp-number items)
        pt (max 11 (s 12.5))
        base ["-size" (str pw "x" ph) "xc:none"
              "-fill" bg "-stroke" outline "-strokewidth" (str (max 1 (s 1)))
              "-draw" (str "roundrectangle " (s 1) "," (s 1) " " (- pw (s 2)) "," (- ph (s 2)) " " (s 12) "," (s 12))
              "-fill" outline "-stroke" "none"
              "-draw" (str "rectangle " (s 410) "," (s 10) " " (s 411) "," (s 36))
              "-draw" (str "rectangle " (s 542) "," (s 10) " " (s 543) "," (s 36))]]
    (reduce
      (fn [acc btn]
        (let [{:keys [kind x y] bw :w bh :h} btn
              x1 (s x) y1 (s y) x2 (s (+ x bw)) y2 (s (+ y bh)) r (s 8)]
          (case kind
            :tool
            (let [active? (= tool (:tool btn))
                  fill (if active? primary surface)
                  ink (if active? on-primary fg)
                  lbl (if (= :stamp (:tool btn)) (str "󰎤 #" next-n) (:label btn))]
              (into acc ["-fill" fill "-stroke" "none"
                         "-draw" (str "roundrectangle " x1 "," y1 " " x2 "," y2 " " r "," r)
                         "-font" font "-pointsize" (str pt) "-fill" ink
                         "-gravity" "NorthWest"
                         "-annotate" (str "+" (+ x1 (s 10)) "+" (+ y1 (s 8))) lbl]))

            :color
            (let [idx (:idx btn)
                  col (nth palette idx)
                  cx (s (+ x 12)) cy (s (+ y 12))
                  outer (s 10) inner (s 8)]
              (into acc (concat
                          (when (= idx color-idx)
                            ["-fill" "#ffffff" "-stroke" "none"
                             "-draw" (str "circle " cx "," cy " " cx "," (- cy outer))])
                          ["-fill" (:hex col) "-stroke" "none"
                           "-draw" (str "circle " cx "," cy " " cx "," (- cy inner))])))

            :action
            (let [act (:action btn)
                  fill (cond (= act :save) primary
                             (= act :copy) outline
                             (= act :cancel) "none"
                             :else surface)
                  ink (if (= act :save) on-primary fg)
                  lbl (if (and (= act :undo) (pos? (count items)))
                        (str "󰕌 " (count items))
                        (:label btn))]
              (into acc (concat
                          (when-not (= fill "none")
                            ["-fill" fill "-stroke" "none"
                             "-draw" (str "roundrectangle " x1 "," y1 " " x2 "," y2 " " r "," r)])
                          ["-font" font "-pointsize" (str pt) "-fill" ink
                           "-gravity" "NorthWest"
                           "-annotate" (str "+" (+ x1 (if (= act :cancel) (s 2) (s 10)))
                                            "+" (+ y1 (s 8))) lbl])))

            acc)))
      base toolbar-buttons)))

(defn select-output [outputs preferred-name]
  (or (when (seq preferred-name)
        (first (filter #(= preferred-name (:name %)) outputs)))
      (first outputs)))

(defn default-output-path [home stamp]
  (str home "/Pictures/Screenshots/screenshot-" stamp ".png"))

(defn parse-args [args]
  (loop [xs (vec args)
         opts {:mode "region" :output nil :copy? true :notify? true
               :annotate? true :delay-ms 0}]
    (if (empty? xs)
      opts
      (let [arg (first xs) more (subvec xs 1)]
        (cond
          (contains? #{"region" "screen" "window" "select"} arg)
          (recur more (assoc opts :mode arg))

          (or (= arg "--output") (= arg "-o"))
          (recur (if (seq more) (subvec more 1) [])
                 (assoc opts :output (first more)))

          (= arg "--no-copy")
          (recur more (assoc opts :copy? false))

          (= arg "--no-notify")
          (recur more (assoc opts :notify? false))

          (= arg "--no-annotate")
          (recur more (assoc opts :annotate? false))

          (= arg "--delay")
          (recur (if (seq more) (subvec more 1) [])
                 (assoc opts :delay-ms (or (try (parse-long (first more)) (catch _ 0)) 0)))

          :else
          (recur more opts))))))
