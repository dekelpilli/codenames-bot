(ns codenames.vision-test
  "Reads boards drawn in the style of the app."
  (:require [clojure.test :refer [deftest is testing]]
            [codenames.board :as board]
            [codenames.build.data :as data]
            [codenames.build.letters :as letters]
            [codenames.vision.screen :as screen])
  (:import (java.awt Color Font Graphics2D RenderingHints)
           (java.awt.image BufferedImage)
           (java.util ArrayList Collection Collections Random)))

(def ^:private known-words (into [] (map :word) (#'data/read-cards)))
(def ^:private lexicon (screen/lexicon known-words))
(def ^:private alphabets (delay (letters/alphabets)))
(def ^:private card-font (delay (letters/load-font "BarlowCondensed-Bold.ttf")))
(def ^:private heading-font (delay (letters/load-font "Barlow-Black.ttf")))

(def ^:private colours
  {:red [255 88 66] :blue [0 160 214] :pale [253 212 186] :black [78 78 80] :gold [253 165 55]})
(def ^:private art-colours
  {:red [130 20 5] :blue [62 96 146] :pale [205 200 185] :black [40 40 42] :gold [195 125 10]})

(defn- colour [[r g b]] (Color. (int r) (int g) (int b)))

(defn- write-text [^Graphics2D canvas ^Font font size text x middle]
  (let [metrics (.getFontMetrics canvas (.deriveFont font (float size)))]
    (doto canvas
      (.setFont (.getFont metrics))
      (.drawString ^String text (float x) (float (+ middle (* 0.35 size)))))
    (.stringWidth metrics text)))

(defn- fitting-size [^Graphics2D canvas ^Font font size text room]
  (let [width (.stringWidth (.getFontMetrics canvas (.deriveFont font (float size))) text)]
    (min size (/ (* size room) (double width)))))

(defn- draw-screen
  "Cards are [word colour], with a nil word for one that has been guessed."
  [{:keys [columns cards heading accent clue background opponent]}]
  (let [width   2400
        height  1080
        rows    (/ (count cards) columns)
        spacing (min 150 (/ 600.0 rows))
        left    (- 1200 (* 0.5 columns 2.08 spacing))
        image   (BufferedImage. width height BufferedImage/TYPE_INT_RGB)
        canvas  (.createGraphics image)
        fill    (fn [rgb x y w h]
                  (.setColor canvas (colour rgb))
                  (.fillRoundRect canvas x y w h 10 10))]
    (.setRenderingHint canvas RenderingHints/KEY_TEXT_ANTIALIASING RenderingHints/VALUE_TEXT_ANTIALIAS_ON)
    (.setRenderingHint canvas RenderingHints/KEY_FRACTIONALMETRICS RenderingHints/VALUE_FRACTIONALMETRICS_ON)
    (fill background 0 0 width height)
    (fill [235 238 240] 0 0 width 118)
    (.setColor canvas Color/BLACK)
    (let [used (write-text canvas @heading-font 52 heading 760 72)]
      (when accent
        (.setColor canvas (colour (accent {:red [225 60 40] :blue [0 130 215]})))
        (write-text canvas @heading-font 52 (if clue "MAKE YOUR GUESSES!" "GIVE A CLUE!") (+ 775 used) 72)))
    (when opponent
      (.setColor canvas (colour (opponent {:red [255 90 65] :blue [20 170 235]})))
      (write-text canvas @heading-font 220 "7" 2130 550))
    (dotimes [i (count cards)]
      (let [[word shade] (nth cards i)
            x (+ left (* 2.08 spacing (rem i columns)))
            y (+ 160 (* spacing (quot i columns)))
            w (* 1.99 spacing)
            h (* 0.91 spacing)]
        (if word
          (do
            (fill (mapv #(min 255 (+ 30 %)) (colours shade)) x y w h)
            (fill (colours shade) (+ x (* 0.04 w)) (+ y (* 0.08 h)) (* 0.92 w) (* 0.84 h))
            (fill [254 254 254] (+ x (* 0.06 w)) (+ y (* 0.48 h)) (* 0.88 w) (* 0.4 h))
            (.setColor canvas Color/BLACK)
            (let [size (fitting-size canvas @card-font (* 0.25 spacing) word (* 0.8 w))
                  used (.stringWidth (.getFontMetrics canvas (.deriveFont ^Font @card-font (float size))) word)]
              (write-text canvas @card-font size word (+ x (* 0.5 (- w used))) (+ y (* 0.687 h)))))
          (fill (art-colours shade) x y w h))))
    (when clue
      (fill [240 247 250] 600 850 1200 130)
      (.setColor canvas Color/BLACK)
      (let [[word n] clue
            used (write-text canvas @heading-font 66 word 900 915)]
        (.setColor canvas (colour (get {:red [225 60 40] :blue [0 130 215]} accent [245 130 0])))
        (write-text canvas @heading-font 66 (str n) (+ 925 used) 915)))
    (.dispose canvas)
    (letters/from-buffered image)))

(defn- read-back [screen]
  (screen/read-screen (draw-screen screen) @alphabets lexicon))

(def ^:private give-clue
  {:heading "IT'S YOUR TURN." :accent :blue :background [50 130 160]})

(deftest every-word
  (let [boards (into [] (partition-all 25) known-words)
        misread (->> boards
                     (pmap (fn [words]
                             (let [padded (into (vec words) (take (- 25 (count words))) known-words)
                                   {{:keys [cards]} :board} (read-back (assoc give-clue
                                                                         :columns 5
                                                                         :cards (mapv #(vector % :blue) padded)))]
                               (into [] (keep (fn [[wanted found]] (when (not= wanted found) [wanted found])))
                                     (mapv vector padded (concat (map :word cards) (repeat nil)))))))
                     (into [] cat))]
    (is (= [] misread))))

(def ^:private random (Random. 20261228))

(defn- pick [xs]
  (nth xs (.nextInt ^Random random (count xs))))

(defn- shuffled [xs]
  (let [shuffling (ArrayList. ^Collection xs)]
    (Collections/shuffle shuffling random)
    (vec shuffling)))

(defn- random-cards [n shades]
  (into []
        (comp (filter #(< (count %) 23))
              (take n)
              (map (fn [word] [word (pick shades)])))
        (shuffled known-words)))

(deftest every-layout
  (doseq [[size columns] board/layouts
          team [:red :blue]
          :let [cards (into [["STAR" :red] ["MOON" :blue]] (random-cards (- size 2) [:red :blue :pale :black]))
                other ({:red :blue :blue :red} team)
                {:keys [board problems]} (read-back (assoc give-clue :columns columns :cards cards :accent team))]]
    (is (= {:mode :team-v-team :role :spymaster :team team}
           (select-keys board [:mode :role :team])))
    (is (= #{} problems))
    (is (= []
           (->> (mapv (juxt :word :owner) (:cards board))
                (mapv (fn [[word shade] found]
                        [[word ({team :mine other :theirs :pale :neutral :black :assassin} shade)] found])
                      cards)
                (filterv (partial apply not=))))
        (str size " cards"))))

(deftest late-in-the-game
  (doseq [kept [[0] [12] [24] [6 18] [2 3] [0 24]]
          :let [cards (mapv (fn [i] (if (some #{i} kept) [(nth known-words i) :blue] [nil (pick [:red :blue :pale])]))
                            (range 25))
                {:keys [board]} (read-back (assoc give-clue :columns 5 :cards cards))]]
    (is (= kept (into [] (keep-indexed (fn [i card] (when-not (:revealed? card) i))) (:cards board))) (str kept))
    (is (= (mapv #(nth known-words %) kept) (into [] (comp (remove :revealed?) (map :word)) (:cards board))))))

(deftest modes
  (let [cards (random-cards 20 [:pale])
        guess (assoc give-clue :columns 5 :cards cards :clue ["VOLCANO" 3])]
    (testing "guessing for a team"
      (let [{:keys [board]} (read-back (assoc guess :opponent :red))]
        (is (= {:mode :team-v-team :role :operative :team :blue :clue {:word "VOLCANO" :count 3}}
               (dissoc board :cards)))
        (is (every? #{:unknown} (map :owner (:cards board))))))
    (testing "without an opponent it is a game against the assassin, which is worth checking"
      (let [{:keys [board problems]} (read-back guess)]
        (is (= :team-v-assassin (:mode board)))
        (is (= #{:mode} problems))))
    (testing "a case has a gold number"
      (is (= :case (-> (read-back (assoc guess :accent nil :heading "MAKE YOUR GUESSES.")) :board :mode))))
    (testing "a scenario has gold cards"
      (let [{:keys [board]} (read-back {:heading "FIND THE BEST CLUE!" :background [60 90 125] :columns 4
                                        :cards   (into [["STAR" :gold] ["MOON" :black]] (random-cards 14 [:pale]))})]
        (is (= [:scenario :spymaster] ((juxt :mode :role) board)))
        (is (= {:mine 1 :assassin 1 :neutral 14} (frequencies (map :owner (:cards board)))))))))

(deftest unlisted-words-are-kept
  (let [{:keys [board unsure]} (read-back (assoc give-clue :columns 4 :cards (assoc (random-cards 16 [:blue]) 5 ["ZEBRAFISH" :blue])))]
    (is (= "ZEBRAFISH" (get-in board [:cards 5 :word])))
    (is (= #{5} unsure))))

(deftest other-pictures
  (is (= :no-board (:error (screen/read-screen (letters/draw @heading-font 200 "HOLIDAY PHOTO") @alphabets lexicon)))))
