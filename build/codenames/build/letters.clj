(ns codenames.build.letters
  "Draws the app's capital letters so that the browser can recognise them in screenshots."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [codenames.vision.text :as text])
  (:import (java.awt Color Font RenderingHints)
           (java.awt.image BufferedImage)
           (javax.imageio ImageIO)))

(def characters "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789&'.,!?-:/+#$%ÉÑÍÖÜÇ")

(defn load-font ^Font [file-name]
  (Font/createFont Font/TRUETYPE_FONT (io/file "data/fonts" file-name)))

(defn from-buffered [^BufferedImage image]
  (let [width  (.getWidth image)
        height (.getHeight image)
        argb   (.getRGB image 0 0 width height nil 0 width)
        pixels (int-array (alength argb))]
    (dotimes [i (alength argb)]
      (let [p (aget argb i)]
        (aset pixels i (unchecked-int (bit-or (bit-and p 0xff00)
                                              (bit-and (bit-shift-right p 16) 0xff)
                                              (bit-shift-left (bit-and p 0xff) 16))))))
    {:width width :height height :pixels pixels}))

(defn load-image [file]
  (-> (io/file file) ImageIO/read from-buffered))

(defn draw
  "Black text on white, as an image."
  [^Font font size ^String s]
  (let [font   (.deriveFont font (float size))
        image  (BufferedImage. (int (* size (+ 2 (count s)))) (int (* 2 size)) BufferedImage/TYPE_INT_RGB)
        canvas (.createGraphics image)]
    (doto canvas
      (.setColor Color/WHITE)
      (.fillRect 0 0 (.getWidth image) (.getHeight image))
      (.setRenderingHint RenderingHints/KEY_TEXT_ANTIALIASING RenderingHints/VALUE_TEXT_ANTIALIAS_ON)
      (.setRenderingHint RenderingHints/KEY_FRACTIONALMETRICS RenderingHints/VALUE_FRACTIONALMETRICS_ON)
      (.setColor Color/BLACK)
      (.setFont font)
      (.drawString s (float size) (float (* 1.4 size)))
      .dispose)
    (from-buffered image)))

(defn scan
  "The lines of dark text in an image, with what is needed to read them."
  [{:keys [width height] :as image} least most]
  (let [plane (text/darkness image)
        {:keys [labels shapes]} (text/shapes plane width 0 height {:tallest (* 2 most) :widest (* 3 most)})]
    {:image {:plane plane :labels labels :width width}
     :lines (text/lines shapes least most)}))

(defn- letters
  "Each character is drawn after an H, which gives the height of a capital."
  [font]
  (into []
        (map (fn [character]
               (let [{:keys [image lines]} (scan (draw font 100 (str "H " character)) 40 140)
                     {[_ & drawn] :characters :as line} (first lines)
                     drawn (if (next drawn)
                             (throw (ex-info "Drawn in pieces" {:character character}))
                             (first drawn))]
                 (-> (text/features image (assoc line :cap (- (:bottom (first (:characters line))) (:top (first (:characters line))))
                                                      :top (:top (first (:characters line))))
                                    drawn)
                     (assoc :character (str character))))))
        characters))

(defn alphabets
  "How each character looks on the cards, and in the header and the clue."
  []
  {:cards    (letters (load-font "BarlowCondensed-Bold.ttf"))
   :headings (letters (load-font "Barlow-Black.ttf"))})

(defn- rounded [x]
  (/ (Math/round (* 1000.0 x)) 1000.0))

(defn write! [file]
  (->> (update-vals (alphabets)
                    (partial mapv (fn [letter]
                                    (-> (update letter :picture (partial mapv rounded))
                                        (update :wide rounded)
                                        (update :tall rounded)
                                        (update :drop rounded)))))
       json/write-str
       (spit file)))
