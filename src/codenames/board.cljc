(ns codenames.board
  "Pure transitions for the board being edited."
  (:require [clojure.string :as str]))

(def layouts
  "Board size to column count. The app names boards by columns then rows, e.g. 6x5."
  (array-map 16 4, 20 5, 25 5, 30 6, 36 6, 42 7, 49 7))

(def blank-card
  {:word "" :owner :unknown :revealed? false})

(defn blank [size]
  {:mode  :team-v-team
   :role  :spymaster
   :team  :red
   :cards (into [] (repeat size blank-card))
   :clue  {:word "" :count 1}})

(defn resize [board size]
  (update board :cards #(into [] (comp cat (take size)) [% (repeat size blank-card)])))

(defn set-word [board i word]
  (assoc-in board [:cards i :word] (str/upper-case word)))

(def ^:private opposite
  {:mine :theirs, :theirs :mine})

(defn set-team
  "Changes sides. Cards keep their colour, so ownership swaps."
  [{:keys [team] :as board} new-team]
  (if (= team new-team)
    board
    (-> (assoc board :team new-team)
        (update :cards (partial mapv (fn [card] (update card :owner #(opposite % %))))))))

(defn paint
  "Applies a brush to a card; repeating the same brush removes it."
  [board i brush]
  (update-in board
             [:cards i]
             (fn [{:keys [owner] :as card}]
               (cond
                 (= :revealed brush) (update card :revealed? not)
                 (= owner brush) (assoc card :owner :unknown)
                 :else (assoc card :owner brush)))))

(defn parse-words
  "Splits pasted text on new lines, or on commas and semicolons if it is all on one line."
  [text]
  (into []
        (comp (map #(str/replace % #"^[\s,;]+|[\s,;]+$" ""))
              (remove str/blank?)
              (map str/upper-case))
        (str/split text (if (-> (str/trim text) (str/includes? "\n"))
                          #"\n"
                          #"[,;]"))))

(defn- fitting-size [n]
  (or (some #(when (<= n %) %) (keys layouts))
      (last (keys layouts))))

(defn fill
  "Starts a new board from a list of words, keeping the game settings."
  [board words]
  (let [size (fitting-size (count words))]
    (-> (assoc board :cards [] :clue {:word "" :count 1})
        (assoc :cards (into [] (comp (take size) (map #(assoc blank-card :word %))) words))
        (resize size))))

(defn deal
  "A random 25-card board with a standard key."
  [board words]
  (let [owners (->> [[9 :mine] [8 :theirs] [7 :neutral] [1 :assassin]]
                    (into [] (mapcat (fn [[n owner]] (repeat n owner))))
                    shuffle)]
    (-> (fill board (into [] (take 25) (shuffle words)))
        (update :cards (partial mapv #(assoc %2 :owner %1) owners)))))

(defn picks-left
  "How many cards the clue still points at. Every card found in a case belongs to its one clue."
  [{:keys [mode clue cards]}]
  (let [n (:count clue)]
    (if (and (= :case mode) (int? n) (pos? n))
      (->> (filterv :revealed? cards)
           count
           (- n)
           (max 1))
      n)))

(defn in-play
  "Indices of the cards that can still be guessed."
  [{:keys [cards]}]
  (into []
        (keep-indexed (fn [i {:keys [word revealed?]}]
                        (when-not (or revealed? (str/blank? word))
                          i)))
        cards))
