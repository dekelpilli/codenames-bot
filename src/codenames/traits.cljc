(ns codenames.traits
  "Clues about what a card is, not what it brings to mind, such as \"places\" or \"plural\"."
  (:require [clojure.string :as str]))

(defn rhyming-keys
  "The cards that rhyme with another of `card-keys`. `rhymes` maps a card key to the ways of saying
  it, each as [ending onset]: the sound from its last stressed vowel on, and the sound before that."
  [rhymes card-keys]
  (let [by-ending (->> (into [] (mapcat (fn [k] (mapv (fn [[ending onset]] [ending onset k]) (rhymes k)))) card-keys)
                       (group-by first))]
    (into #{}
          (comp (filter (fn [sayings] (< 1 (count (into #{} (map second) sayings)))))
                (mapcat (fn [sayings]
                          (for [[_ onset k] sayings
                                :when (some (fn [[_ onset' k']] (and (not= k k') (not= onset onset'))) sayings)]
                            k))))
          (vals by-ending))))

(defn on-board
  "The traits as they apply to the cards in play, whose keys are `card-keys`."
  [traits rhymes card-keys]
  (let [rhyming (rhyming-keys rhymes card-keys)]
    (mapv #(cond-> % (= "rhyming" (:id %)) (update :yes into rhyming)) traits)))

(defn fit
  "Whether a card fits a trait: :yes, :maybe or :no."
  [{:keys [yes maybe]} card-key]
  (cond
    (contains? yes card-key) :yes
    (contains? maybe card-key) :maybe
    :else :no))

(defn overlap
  "How alike two traits are on this board, from 0 to 1: the share of the cards fitting either that fit both."
  [card-keys a b]
  (let [fitting (fn [{:keys [yes]}] (into #{} (filter yes) card-keys))
        either  (into (fitting a) (fitting b))
        both    (filterv (fitting a) (fitting b))]
    (if (seq either)
      (/ (count both) (count either) 1.0)
      0.0)))

(defn for-clue
  "The trait a clue names, if any."
  [traits clue]
  (let [clue (str/lower-case (str/trim clue))]
    (some #(when (contains? (:clues %) clue) %) traits)))
