(ns codenames.vision.screen
  "Works out the state of a game from a screenshot of the app."
  (:require [clojure.string :as str]
            [codenames.board :as board]
            [codenames.vision.text :as text]))

(def ^:private column-ratio
  "Distance between columns, in units of the distance between rows. The same on every screen seen."
  2.08)

(def ^:private card-width 1.99)
(def ^:private card-height 0.91)
(def ^:private text-drop
  "How far a card's word sits below the middle of the card."
  0.17)

(defn- median [xs]
  (nth (sort xs) (quot (count xs) 2)))

(defn- mean [xs]
  (/ (reduce + 0.0 xs) (count xs)))

;; Grid

(defn- middle [{:keys [line]}]
  [(/ (+ (:left line) (:right line)) 2.0)
   (/ (+ (:top line) (:bottom line)) 2.0)])

(defn- lattice
  "The grid through `points` for a row spacing, taking one point as its origin."
  [points spacing [origin-x origin-y]]
  (let [steps   (fn [[x y]]
                  [(/ (- x origin-x) (* column-ratio spacing)) (/ (- y origin-y) spacing)])
        off     (fn [v] (abs (- v (Math/round (double v)))))
        on-grid (filterv (fn [point] (every? #(< (off %) 0.05) (steps point))) points)]
    {:spacing spacing
     :points  on-grid
     :cells   (into #{} (map (fn [point] (mapv #(Math/round (double %)) (steps point)))) on-grid)
     :origin  [origin-x origin-y]}))

(defn- refine
  "Fits the spacing and origin to all the words on the grid by least squares."
  [{:keys [spacing points] [origin-x origin-y] :origin :as grid}]
  (let [samples (into []
                      (mapcat (fn [[x y]]
                                (let [column (Math/round (double (/ (- x origin-x) (* column-ratio spacing))))
                                      row    (Math/round (double (/ (- y origin-y) spacing)))]
                                  [[:x (* column-ratio column) x] [:y row y]])))
                      points)
        centred (into []
                      (mapcat (fn [axis]
                                (let [group (filterv #(= axis (first %)) samples)
                                      step  (mean (mapv second group))
                                      at    (mean (mapv peek group))]
                                  (mapv (fn [[_ s p]] [(- s step) (- p at)]) group))))
                      [:x :y])
        spread  (transduce (map (fn [[s _]] (* s s))) + 0.0 centred)
        spacing (if (zero? spread)
                  spacing
                  (/ (transduce (map (fn [[s p]] (* s p))) + 0.0 centred) spread))
        start   (fn [axis]
                  (mean (into [] (keep (fn [[a s p]] (when (= a axis) (- p (* s spacing))))) samples)))]
    (assoc grid :spacing spacing :origin [(start :x) (start :y)])))

(defn- centre
  "The middle of the card at a grid position."
  [{:keys [spacing] [x y] :origin} [column row]]
  [(+ x (* column column-ratio spacing))
   (+ y (* spacing (- row text-drop)))])

(defn- pixel [{:keys [width height] :as image} x y]
  (let [x (long x) y (long y)]
    (when (and (< -1 x width) (< -1 y height))
      (text/channels image x y))))

(defn- edge?
  "Whether there is a card's outline around a grid position."
  [image {:keys [spacing] :as grid} cell]
  (let [[x y]  (centre grid cell)
        half-w (* 0.5 card-width spacing)
        half-h (* 0.5 card-height spacing)
        gap    (* 0.035 spacing)
        differ (fn [a b]
                 (let [a (pixel image (first a) (second a))
                       b (pixel image (first b) (second b))]
                   (if (and a b (> (reduce + (mapv (comp abs -) a b)) 45)) 1 0)))
        along  (mapv #(/ % 10.0) (range -8 9))
        sides  [(mapv #(differ [(+ x (* % half-w)) (+ (- y half-h) gap)] [(+ x (* % half-w)) (- y half-h gap)]) along)
                (mapv #(differ [(+ x (* % half-w)) (+ y (- half-h gap))] [(+ x (* % half-w)) (+ y half-h gap)]) along)
                (mapv #(differ [(+ (- x half-w) gap) (+ y (* % half-h))] [(- x half-w gap) (+ y (* % half-h))]) along)
                (mapv #(differ [(+ x (- half-w gap)) (+ y (* % half-h))] [(+ x half-w gap) (+ y (* % half-h))]) along)]]
    (every? #(> (mean %) 0.6) sides)))

(defn- lattices
  "Grids that pass through the most card words and match the outlines of their cards, closest first."
  [{:keys [height] :as image} points]
  (let [candidates (into []
                         (for [origin  points
                               spacing (range (* 0.07 height) (* 0.2 height) (* 0.001 height))]
                           (lattice points spacing origin)))
        most       (transduce (map (comp count :cells)) max 0 candidates)]
    ;; Fractions of the true spacing fit the words too, and multiples can fit outlines of other cards.
    (->> (filterv #(= most (count (:cells %))) candidates)
         (mapv refine)
         (sort-by :spacing)
         (partition-by #(-> (/ (:spacing %) (* 0.01 height)) long))
         (into []
               (mapcat (fn [group]
                         (let [fitting (filterv (fn [grid]
                                                  (every? (partial edge? image grid) (eduction (take 4) (:cells grid))))
                                                group)]
                           (cond
                             (empty? fitting) nil
                             ;; One or two words say little about the spacing, so keep every possibility.
                             (< most 3) fitting
                             :else [(nth fitting (quot (count fitting) 2))]))))))))

(defn- pale? [[r g b]]
  (and (> r 235) (> g 215) (> b 150)))

(defn- unguessed?
  "Whether a card still has its pale strip, judged just above and below where the word goes."
  [image {:keys [spacing] :as grid} cell]
  (let [[x y]   (centre grid cell)
        samples (into []
                      (for [dx (range -0.7 0.75 0.1) dy [0.03 0.3]
                            :let [found (pixel image (+ x (* dx spacing)) (+ y (* dy spacing)))]
                            :when found]
                        (if (pale? found) 1 0)))]
    (and (seq samples) (> (mean samples) 0.8))))

(defn- separate?
  "Whether there is a gap beside a card, unlike the wide bar that holds the clue."
  [image {:keys [spacing] :as grid} cell]
  (let [[x y] (centre grid cell)]
    (every? (fn [side]
              (let [found (pixel image (+ x (* side 0.5 column-ratio spacing)) (+ y (* text-drop spacing)))]
                (not (and found (pale? found)))))
            [-1 1])))

(defn- extent [cells]
  (let [columns (mapv first cells)
        rows    (mapv second cells)]
    {:left (reduce min columns) :right (reduce max columns)
     :top  (reduce min rows) :bottom (reduce max rows)}))

(defn- grow
  "Extends the grid over rows and columns where every card has already been guessed."
  [image grid]
  (loop [{:keys [left right top bottom] :as bounds} (extent (:cells grid))]
    (let [columns (range left (inc right))
          rows    (range top (inc bottom))
          full?   (fn [cells]
                    (->> cells
                         (mapv #(if (or (edge? image grid %)
                                        (and (unguessed? image grid %) (separate? image grid %)))
                                  1
                                  0))
                         mean
                         (<= 0.7)))
          grown   (cond
                    (full? (mapv #(vector (dec left) %) rows)) (update bounds :left dec)
                    (full? (mapv #(vector (inc right) %) rows)) (update bounds :right inc)
                    (full? (mapv #(vector % (dec top)) columns)) (update bounds :top dec)
                    (full? (mapv #(vector % (inc bottom)) columns)) (update bounds :bottom inc))]
      (if (and grown (<= (- (:right grown) (:left grown)) 7) (<= (- (:bottom grown) (:top grown)) 7))
        (recur grown)
        bounds))))

(defn- card-count [{:keys [left right top bottom]}]
  (* (inc (- right left)) (inc (- bottom top))))

(defn- layout? [{:keys [left right] :as bounds}]
  (= (inc (- right left)) (board/layouts (card-count bounds))))

;; Colours

(defn- hue-saturation-value [[r g b]]
  (let [high  (max r g b)
        low   (min r g b)
        range (double (- high low))
        hue   (cond
                (zero? range) 0.0
                (= high r) (* 60 (/ (- g b) range))
                (= high g) (* 60 (+ 2 (/ (- b r) range)))
                :else (* 60 (+ 4 (/ (- r g) range))))]
    [(if (neg? hue) (+ 360 hue) hue)
     (if (zero? high) 0.0 (/ range high))
     (/ high 255.0)]))

(defn- colour-name [rgb]
  (let [[hue saturation value] (hue-saturation-value rgb)]
    (cond
      (or (< value 0.25) (and (< saturation 0.2) (< value 0.5))) :black
      (< saturation 0.4) :pale
      (< 170 hue 260) :blue
      (or (< hue 20) (> hue 340)) :red
      (and (< hue 38) (> saturation 0.6)) :gold
      :else :pale)))

(defn- card-colour
  "The colour of the upper part of a card, which has no text on it."
  [image {:keys [spacing] :as grid} cell]
  (let [[x y]   (centre grid cell)
        samples (into []
                      (for [dy (range -0.32 -0.12 0.03) dx (range -0.7 0.75 0.05)
                            :let [found (pixel image (+ x (* dx spacing)) (+ y (* dy spacing)))]
                            :when found]
                        found))]
    (when (seq samples)
      (colour-name (mapv #(median (mapv % samples)) [first second peek])))))

(defn- ink-colours
  "The team colours used in a line of text."
  [image plane line]
  (into #{}
        (keep (fn [{:keys [left right top bottom]}]
                (let [inked (into []
                                  (for [y (range top bottom 2) x (range left right 2)
                                        :when (> (aget ^ints plane (+ x (* y (:width image)))) 200)]
                                    (text/channels image x y)))]
                  (when (seq inked)
                    (#{:red :blue :gold} (colour-name (mapv #(median (mapv % inked)) [first second peek])))))))
        (:characters line)))

;; Words

(defn- plain [s]
  (str/replace s #"(?u)[^\p{L}0-9]" ""))

(defn- alike
  "Treats characters that look the same as equal."
  [s]
  (-> (plain s)
      (str/replace "0" "O")
      (str/replace "1" "I")))

(defn- letters-in-words
  "Corrects digits read inside words, e.g. \"W0RM\"."
  [s]
  (str/replace s #"(?u)(?<=\p{L})0|0(?=\p{L})" "O"))

(def ^:private lookalikes
  [#{\O \D \Q} #{\8 \B} #{\5 \S} #{\2 \Z} #{\I \L \T} #{\V \Y} #{\C \G} #{\F \P} #{\M \N \W \H}])

(defn- substitution [x y]
  (cond
    (= x y) 0
    (some #(and (% x) (% y)) lookalikes) 0.4
    :else 1))

(defn- distance [a b]
  (peek (reduce (fn [row [i x]]
                  (reduce (fn [new-row [j y]]
                            (conj new-row (min (inc (nth new-row j))
                                               (inc (nth row (inc j)))
                                               (+ (nth row j) (substitution x y)))))
                          [(inc i)]
                          (map-indexed vector b)))
                (into [] (range (inc (count b))))
                (map-indexed vector a))))

(def ^:private clear-match 0.06)

(defn lexicon [known-words]
  (into {} (map (juxt alike identity)) known-words))

(defn- match-word
  "The known word for some text, or the text itself with `:unsure?` if there is none."
  [lexicon {:keys [text worst]}]
  (let [found (alike text)]
    (if-let [word (lexicon found)]
      {:word word}
      (let [allowed (max 0.4 (* (if (< worst clear-match) 0.07 0.2) (count found)))
            ;; Long words can be badly misread and still be far closer to one known word than any other.
            limit   (if (< (count found) 10) allowed (* 0.5 (count found)))
            [[d word] [d']] (->> lexicon
                                 (into [] (keep (fn [[k word]]
                                                  (when (<= (abs (- (count k) (count found))) limit)
                                                    (let [d (distance k found)]
                                                      (when (<= d limit) [d word]))))))
                                 (sort-by first))]
        (if (and d (or (nil? d') (< d (if (<= d allowed) d' (* 0.7 d')))))
          {:word word :unsure? (> d 0.8)}
          {:word (letters-in-words text) :unsure? true})))))

(def ^:private inks [145 180 110 205 225])

(defn- read-card
  "Reads one card's word again, enlarged and with different ideas of what counts as ink. This
  separates small letters that touch."
  [{:keys [width height]} plane letters lexicon grid cell]
  (let [spacing (:spacing grid)
        [x y]   (centre grid cell)
        y       (+ y (* text-drop spacing))
        scale   (-> (/ 44.0 (* 0.17 spacing)) Math/ceil long (max 1) (min 4))
        strip   (text/enlarge plane width height
                              {:left (- x (* 0.86 spacing)) :right (+ x (* 0.86 spacing))
                               :top  (- y (* 0.15 spacing)) :bottom (+ y (* 0.15 spacing))}
                              scale)
        tallest (* 0.27 spacing scale)
        attempt (fn [ink]
                  (let [{:keys [labels shapes]} (text/shapes (:plane strip) (:width strip) 0 (:height strip)
                                                             {:tallest tallest :widest (* 1.2 tallest) :ink ink})
                        line (->> (text/lines shapes (* 0.055 spacing scale) tallest)
                                  (sort-by #(- (:left %) (:right %)))
                                  first)]
                    (when line
                      (text/read-characters (assoc strip :labels labels) letters line))))
        reads   (into [] (keep attempt) inks)]
    (or (some (fn [{:keys [text]}] (when-let [word (lexicon (alike text))] {:word word})) reads)
        (when (seq reads)
          (let [length  (comp count alike :text)
                longest (transduce (map length) max 0 reads)]
            (->> (filterv #(>= (length %) (* 0.7 longest)) reads)
                 (apply min-key :worst)
                 (match-word lexicon)))))))

;; State

(def ^:private header-share 0.115)

(def ^:private phrases
  #"GIVEACLUE|BESTCLUE|GUESS|TOFIND|YOURTURN")

(defn- header
  "The text at the top of the screen, which may be light on dark, and the colours it uses."
  [{:keys [width height] :as image} heading-letters]
  (let [bottom  (long (* header-share height))
        shade   (median (mapv (fn [i] (reduce + (text/channels image (long (* i 0.01 width)) (long (* 0.03 height)))))
                              (range 20 80)))
        plane   (if (< shade 380) (text/brightness image) (text/darkness image))
        attempt (fn [ink]
                  (let [{:keys [labels shapes]} (text/shapes plane width 0 bottom
                                                             {:tallest (* 0.06 height) :widest (* 0.05 width) :ink ink})
                        source {:plane plane :labels labels :width width}
                        lines  (->> (text/lines shapes (* 0.024 height) (* 0.05 height))
                                    (sort-by :left)
                                    (into [] (comp (map #(text/read-characters source heading-letters %))
                                                   (filter #(< (:worst %) 0.2)))))]
                    {:text  (plain (str/join (mapv :text lines)))
                     :lines lines}))
        reads   (mapv attempt [145 180 205])
        found   (or (some #(when (re-find phrases (:text %)) %) reads)
                    (first reads))]
    {:text    (:text found)
     :colours (into #{} (mapcat #(ink-colours image plane (:line %))) (:lines found))}))

(defn- clue
  "The clue below the grid, with the colour of its number."
  [image source heading-letters lines below]
  (some (fn [line]
          (let [{:keys [text worst]} (text/read-characters source heading-letters line)
                [_ word n] (re-matches #"(?u)^(.*?\p{L}.*?)(?: ([0-9]))?$" text)]
            (when (and word (< worst 0.2))
              {:word    (str/replace (letters-in-words word) " " "")
               :count   (some-> n parse-long)
               :colours (ink-colours image (:plane source) line)})))
        (filterv (fn [{:keys [top cap]}]
                   (and (> top below) (< (* 0.034 (:height image)) cap (* 0.06 (:height image)))))
                 lines)))

(defn- opponent-score?
  "Whether the opponent's large bright number is beside the cards."
  [{:keys [width height] :as image} {:keys [spacing right]} colour]
  (let [step    (* 0.04 spacing)
        samples (into []
                      (for [y (range (* 0.33 height) (* 0.65 height) step)
                            x (range right width step)]
                        (text/channels image (long x) (long y))))
        bright  (into []
                      (filter (fn [rgb]
                                (let [[_ saturation value] (hue-saturation-value rgb)]
                                  (and (> saturation 0.6) (> value 0.85) (= colour (colour-name rgb))))))
                      samples)]
    (> (* 0.04 0.04 (count bright)) 0.12)))

(defn- infer [image {:keys [header clue cards grid]}]
  (let [{:keys [text colours]} header
        says?     #(str/includes? text %)
        shown     (into #{} (keep :colour) cards)
        team      (or (some #{:red :blue} colours)
                      (some #{:red :blue} (:colours clue)))
        solo?     (or (says? "BESTCLUE") (says? "AGENTSTOFIND") (says? "AGENTTOFIND")
                      (contains? (:colours clue) :gold)
                      (and (nil? team) (not-any? shown [:red :blue])))
        role      (cond
                    (or (says? "GIVEACLUE") (says? "BESTCLUE")) :spymaster
                    (or (says? "GUESS") (says? "TOFIND")) :operative
                    (some (into #{} (comp (remove :revealed?) (map :colour)) cards) [:black :blue :red :gold]) :spymaster
                    :else :operative)
        opponent  ({:red :blue, :blue :red} team)]
    {:role  role
     :team  (when-not solo? team)
     :mode  (cond
              (and solo? (= :spymaster role)) :scenario
              solo? :case
              (nil? team) :team-v-team
              (or (shown opponent) (opponent-score? image grid opponent)) :team-v-team
              :else :team-v-assassin)
     :turn? (or solo? (says? "YOURTURN"))}))

(defn- owner [{:keys [team role]} {:keys [colour revealed?]}]
  (cond
    (and (= :operative role) (not revealed?)) :unknown
    (= colour (or team :gold)) :mine
    (= :black colour) :assassin
    (= :pale colour) :neutral
    (#{:red :blue} colour) :theirs
    :else :unknown))

(defn- read-large
  [{:keys [width height] :as image} letters lexicon]
  (let [plane  (text/darkness image)
        top    (long (* header-share height))
        {:keys [labels shapes]} (text/shapes plane width top height {:tallest (* 0.1 height) :widest (* 0.08 width)})
        source {:plane plane :labels labels :width width}
        lines  (text/lines shapes (* 0.011 height) (* 0.06 height))
        read   (into []
                     (comp (filter #(< (:cap %) (* 0.034 height)))
                           (map #(text/read-characters source (:cards letters) %))
                           (filter (fn [{:keys [text worst]}]
                                     (and (< worst 0.2) (re-find #"(?u)[\p{L}0-9].*[\p{L}0-9]" text)))))
                     lines)
        grids  (->> (lattices image (mapv middle read))
                    (mapv (fn [grid] (assoc grid :bounds (grow image grid)))))
        grid   (or (->> (filterv (comp layout? :bounds) grids)
                        (sort-by (comp - card-count :bounds))
                        first)
                   (first grids))]
    (if-not grid
      {:error :no-board}
      (let [{:keys [left right top bottom]} (:bounds grid)
            columns (inc (- right left))
            rows    (inc (- bottom top))
            spacing (:spacing grid)
            at      (fn [point]
                      (let [[x y] (:origin grid)]
                        [(/ (- (first point) x) (* column-ratio spacing)) (/ (- (second point) y) spacing)]))
            on-card (into {}
                          (keep (fn [found]
                                  (let [[c r] (at (middle found))
                                        cell  [(Math/round (double c)) (Math/round (double r))]]
                                    (when (and (< (abs (- c (first cell))) 0.08) (< (abs (- r (second cell))) 0.08))
                                      [cell found]))))
                          read)
            cards   (into []
                          (for [row (range top (inc bottom)) column (range left (inc right))
                                :let [cell [column row]
                                      found (some->> (on-card cell) (match-word lexicon))
                                      shown? (or found (unguessed? image grid cell))]]
                            (merge {:colour (card-colour image grid cell) :revealed? (not shown?)}
                                   (cond
                                     (and found (not (:unsure? found))) found
                                     shown? (or (read-card image plane (:cards letters) lexicon grid cell)
                                                found
                                                {:word "" :unsure? true})))))
            below   (second (centre grid [left (+ bottom 0.5)]))
            clue    (clue image source (:headings letters) lines below)
            state   (infer image {:header (header image (:headings letters)) :clue  clue
                                  :cards cards
                                  :grid  {:spacing spacing
                                          :right   (+ (first (centre grid [right top])) spacing)}})]
        (if-not (layout? (:bounds grid))
          {:error :odd-board :rows rows :columns columns}
          {:board    {:mode  (:mode state)
                      :role  (:role state)
                      :team  (or (:team state) :red)
                      :cards (mapv (fn [card]
                                     {:word      (:word card "")
                                      :revealed? (:revealed? card)
                                      :owner     (owner state card)})
                                   cards)
                      :clue  {:word  (if (= :operative (:role state)) (:word clue "") "")
                              :count (or (:count clue) 1)}}
           :unsure   (into #{} (keep-indexed (fn [i card] (when (:unsure? card) i))) cards)
           :problems (cond-> #{}
                       (not (:turn? state)) (conj :not-your-turn)
                       (and (nil? (:team state)) (#{:team-v-team :team-v-assassin} (:mode state))) (conj :team)
                       (= :team-v-assassin (:mode state)) (conj :mode)
                       (and (= :operative (:role state)) (nil? clue)) (conj :clue)
                       (and (= :operative (:role state)) clue (nil? (:count clue))) (conj :clue-count))})))))

(def ^:private comfortable-height 900)

(defn read-screen
  "The board in a screenshot, as {:board, :unsure, :problems}, or {:error reason}.
  `letters` holds the drawn alphabets for :cards and :headings."
  [{:keys [height] :as image} letters lexicon]
  (read-large (cond-> image
                (< height comfortable-height) (text/enlarge-image 2))
              letters
              lexicon))
