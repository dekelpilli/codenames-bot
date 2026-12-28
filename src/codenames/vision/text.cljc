(ns codenames.vision.text
  "Finds and reads lines of capital letters by comparing them with letters drawn in the app's fonts.
  An image is a map of :width, :height and :pixels, each pixel packed as 0xAABBGGRR.")

(defn int-buffer [n]
  #?(:clj (int-array n) :cljs (js/Int32Array. n)))

(defn channels [{:keys [width pixels]} x y]
  (let [p (aget ^ints pixels (+ x (* y width)))]
    [(bit-and p 0xff) (bit-and (bit-shift-right p 8) 0xff) (bit-and (bit-shift-right p 16) 0xff)]))

(defn darkness
  "A plane that is high where there is black or strongly coloured ink on a pale background."
  [{:keys [width height pixels]}]
  (let [n      (* width height)
        plane  (int-buffer n)
        pixels ^ints pixels]
    (dotimes [i n]
      (let [p (aget pixels i)
            r (bit-and p 0xff)
            g (bit-and (bit-shift-right p 8) 0xff)
            b (bit-and (bit-shift-right p 16) 0xff)]
        (aset ^ints plane i (int (- 255 (min r (min g b)))))))
    plane))

(defn brightness
  "A plane that is high where there is white or strongly coloured ink on a dark background."
  [{:keys [width height pixels]}]
  (let [n      (* width height)
        plane  (int-buffer n)
        pixels ^ints pixels]
    (dotimes [i n]
      (let [p (aget pixels i)
            r (bit-and p 0xff)
            g (bit-and (bit-shift-right p 8) 0xff)
            b (bit-and (bit-shift-right p 16) 0xff)]
        (aset ^ints plane i (int (max r (max g b))))))
    plane))

(defn enlarge
  "A rectangle of a plane, scaled up smoothly by a whole number."
  [plane width height {:keys [left top right bottom]} scale]
  (let [plane   ^ints plane
        left    (max 0 (long left))
        top     (max 0 (long top))
        right   (min width (long right))
        bottom  (min height (long bottom))
        wide    (* scale (- right left))
        high    (* scale (- bottom top))
        out     (int-buffer (* wide high))
        nearest (fn [v low high] (max low (min (dec high) v)))]
    (dotimes [y high]
      (let [from-y (- (/ (+ y 0.5) scale) 0.5)
            y0     (long (Math/floor from-y))
            part-y (- from-y y0)
            upper  (* width (nearest (+ top y0) top bottom))
            lower  (* width (nearest (+ top y0 1) top bottom))]
        (dotimes [x wide]
          (let [from-x (- (/ (+ x 0.5) scale) 0.5)
                x0     (long (Math/floor from-x))
                part-x (- from-x x0)
                a      (nearest (+ left x0) left right)
                b      (nearest (+ left x0 1) left right)
                across (fn [row] (+ (* (- 1.0 part-x) (aget plane (+ row a)))
                                    (* part-x (aget plane (+ row b)))))]
            (aset ^ints out (+ x (* y wide))
                  (int (+ (* (- 1.0 part-y) (across upper)) (* part-y (across lower)))))))))
    {:plane out :width wide :height high}))

(defn enlarge-image [{:keys [width height pixels]} scale]
  (let [pixels ^ints pixels
        whole  {:left 0 :top 0 :right width :bottom height}
        [r g b] (mapv (fn [shift]
                        (let [plane (int-buffer (alength pixels))]
                          (dotimes [i (alength pixels)]
                            (aset ^ints plane i (int (bit-and (bit-shift-right (aget pixels i) shift) 0xff))))
                          (:plane (enlarge plane width height whole scale))))
                      [0 8 16])
        out    (int-buffer (alength ^ints r))]
    (dotimes [i (alength ^ints out)]
      (aset ^ints out i (int (bit-or (aget ^ints r i)
                                     (bit-shift-left (aget ^ints g i) 8)
                                     (bit-shift-left (aget ^ints b i) 16)))))
    {:width (* width scale) :height (* height scale) :pixels out}))

(def ^:private usual-ink 145)

(defn shapes
  "Labels connected areas of ink between rows `top` and `bottom`, and returns the bounds of those
  no taller than `tallest` and no wider than `widest`."
  [plane width top bottom {:keys [tallest widest ink] :or {ink usual-ink}}]
  (let [ink    (long ink)
        plane  ^ints plane
        width  (long width)
        start  (* width (long top))
        end    (* width (long bottom))
        labels (int-buffer (alength plane))
        stack  (int-buffer (alength plane))
        labels ^ints labels
        stack  ^ints stack]
    (loop [seed start label 1 found (transient [])]
      (if (>= seed end)
        {:labels labels :shapes (persistent! found)}
        (if (or (< (aget plane seed) ink) (not= 0 (aget labels seed)))
          (recur (inc seed) label found)
          (do
            (aset stack 0 (int seed))
            (aset labels seed (int label))
            (let [bounds (loop [depth 1 left width right -1 up bottom down -1 area 0]
                           (if (zero? depth)
                             {:label label :left left :right (inc right) :top up :bottom (inc down) :area area}
                             (let [i     (aget stack (dec depth))
                                   x     (rem i width)
                                   y     (quot i width)
                                   depth (loop [dy -1 depth (dec depth)]
                                           (if (> dy 1)
                                             depth
                                             (recur (inc dy)
                                                    (let [row (+ i (* dy width))]
                                                      (loop [dx -1 depth depth]
                                                        (if (> dx 1)
                                                          depth
                                                          (let [j  (+ row dx)
                                                                x' (+ x dx)]
                                                            (if (and (>= j start) (< j end) (>= x' 0) (< x' width)
                                                                     (= 0 (aget labels j))
                                                                     (>= (aget plane j) ink))
                                                              (do (aset labels j (int label))
                                                                  (aset stack depth (int j))
                                                                  (recur (inc dx) (inc depth)))
                                                              (recur (inc dx) depth)))))))))]
                               (recur (long depth) (min left x) (max right x) (min up y) (max down y) (inc area)))))]
              (recur (inc seed)
                     (inc label)
                     (if (and (<= (- (:right bounds) (:left bounds)) widest)
                              (<= (- (:bottom bounds) (:top bounds)) tallest))
                       (conj! found bounds)
                       found)))))))))

(defn- tall [{:keys [top bottom]}] (- bottom top))

(defn- union [a b]
  {:labels (into (:labels a) (:labels b))
   :left   (min (:left a) (:left b))
   :right  (max (:right a) (:right b))
   :top    (min (:top a) (:top b))
   :bottom (max (:bottom a) (:bottom b))})

(defn- same-line? [line shape]
  (let [size    (:size line)
        overlap (- (min (:bottom line) (:bottom shape)) (max (:top line) (:top shape)))]
    (and (< (* 0.75 size) (tall shape) (* 1.33 size))
         (> overlap (* 0.7 size))
         (< (- (:left shape) (:right line)) (* 1.1 size)))))

(defn- median [xs]
  (nth (sort xs) (quot (count xs) 2)))

(defn- with-marks
  "Adds small marks such as apostrophes to a line, and joins the parts of split characters."
  [line small]
  (let [cap    (median (mapv tall (:characters line)))
        top    (median (mapv :top (:characters line)))
        near?  (fn [{:keys [left right] :as mark}]
                 (and (> right (- (:left line) (* 0.6 cap)))
                      (< left (+ (:right line) (* 0.6 cap)))
                      (> (:top mark) (- top (* 0.45 cap)))
                      (< (:bottom mark) (+ top (* 1.35 cap)))
                      (> (tall mark) (* 0.08 cap))))
        joined (->> (into (:characters line) (filter near?) small)
                    (sort-by :left)
                    (reduce (fn [done {:keys [left right] :as shape}]
                              (let [previous (peek done)
                                    overlap  (when previous (- (min right (:right previous)) left))]
                                (if (and previous (> overlap (* 0.5 (min (- right left) (- (:right previous) (:left previous))))))
                                  (conj (pop done) (union previous shape))
                                  (conj done shape))))
                            []))]
    {:characters joined
     :cap        cap
     :top        top
     :bottom     (+ top cap)
     :left       (:left (first joined))
     :right      (transduce (map :right) max 0 joined)}))

(defn lines
  "Groups shapes into lines of capitals between `least` and `most` pixels tall."
  [shapes least most]
  (let [shapes  (mapv (fn [shape] (assoc shape :labels #{(:label shape)})) shapes)
        letter? (fn [shape] (<= least (tall shape) most))
        small   (filterv #(< (tall %) (* 0.7 most)) shapes)]
    (->> (filterv letter? shapes)
         (sort-by :left)
         (reduce (fn [lines shape]
                   (if-let [i (->> (range (count lines))
                                   (filterv #(same-line? (nth lines %) shape))
                                   (sort-by #(- (:left shape) (:right (nth lines %))))
                                   first)]
                     (update lines i (fn [line]
                                       (-> (update line :characters conj shape)
                                           (assoc :right (max (:right line) (:right shape))))))
                     (conj lines (assoc shape :size (tall shape) :characters [shape]))))
                 [])
         (mapv (fn [line]
                 (let [cap (median (mapv tall (:characters line)))]
                   (with-marks line (filterv #(< (tall %) (* 0.7 cap)) small))))))))

(def columns 10)
(def rows 14)

(defn picture
  "Shrinks a character to a small grid of ink coverage, ignoring its neighbours."
  [{:keys [plane labels width]} {:keys [left right top bottom] own :labels}]
  (let [plane  ^ints plane
        labels ^ints labels
        w      (- right left)
        h      (- bottom top)
        full   (loop [y top full 0]
                 (if (= y bottom)
                   full
                   (recur (inc y)
                          (loop [x left full full]
                            (if (= x right)
                              full
                              (recur (inc x) (long (max full (aget plane (+ x (* y width)))))))))))
        steps  3
        cover  (fn [x y]
                 (let [i     (+ x (* y width))
                       label (aget labels i)]
                   (if (or (= 0 label) (own label))
                     (-> (/ (- (aget plane i) 70.0) (max 1.0 (- full 70.0)))
                         (max 0.0)
                         (min 1.0))
                     0.0)))]
    (double-array
      (for [r (range rows) c (range columns)]
        (/ (reduce +
                   0.0
                   (for [sy (range steps) sx (range steps)
                         :let [x (+ left (* w (/ (+ c (/ (+ sx 0.5) steps)) columns)))
                               y (+ top (* h (/ (+ r (/ (+ sy 0.5) steps)) rows)))]]
                     (cover (long x) (long y))))
           (* steps steps))))))

(defn features [image line {:keys [left right top bottom] :as character}]
  (let [cap (double (:cap line))]
    {:picture (picture image character)
     :wide    (/ (- right left) cap)
     :tall    (/ (- bottom top) cap)
     :drop    (/ (- top (:top line)) cap)}))

(defn- square [x] (* x x))

(defn- difference [a b]
  (let [a-picture ^doubles (:picture a)
        b-picture ^doubles (:picture b)
        size      (alength a-picture)
        shape     (loop [i 0 total 0.0]
                    (if (= i size)
                      (/ total i)
                      (let [d (- (aget a-picture i) (aget b-picture i))]
                        (recur (inc i) (+ total (* d d))))))]
    (+ shape
       (* 0.5 (square (- (:wide a) (:wide b))))
       (square (- (:tall a) (:tall b)))
       (square (- (:drop a) (:drop b))))))

(def ^:private word-gap 0.17)

(defn read-characters
  "The text of a line, and how poorly its worst character matched."
  [image letters line]
  (let [read (mapv (fn [character]
                     (let [found (features image line character)
                           best  (reduce (fn [best letter]
                                           (let [d (difference found letter)]
                                             (if (< d (:difference best)) {:difference d :character (:character letter)} best)))
                                         {:difference 1e9}
                                         letters)]
                       (merge character best)))
                   (:characters line))]
    {:text  (reduce (fn [text [previous {:keys [left character]}]]
                      (str text
                           (when (and previous (> (- left (:right previous)) (* word-gap (:cap line)))) " ")
                           character))
                    ""
                    (mapv vector (cons nil read) read))
     :worst (transduce (map :difference) max 0.0 read)
     :line  line}))
