(ns codenames.build.evaluate
  "Measures how well the scorer predicts the guesses of people playing Codenames Duet."
  (:require [clojure.data.csv :as csv]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [codenames.build.data :as data]
            [codenames.scoring :as scoring]
            [codenames.vectors :as vectors]
            [codenames.words :as words]))

(def ^:private source
  "https://raw.githubusercontent.com/SALT-NLP/codenames/9bf4550e681f7a42ac406439b00b0c717f59f13c/data/generate_guess_task/")

(def ^:private held-out
  "Turns left out when the constants were fitted."
  {"val"  "13572d274f615e2b0717b53eeb58a0817d9ec7acc4aa791f4d559e73810caf8e"
   "test" "dc2528641dcbab97e29ec22078bd3a8a74d39e83097cadc638a6ce4d87797d2e"})

(defn- parse-turn [{:strs [base_text output]}]
  (let [[_ remaining clue] (re-find #"(?s)remaining: \[(.*?)\], hint: (.*)" base_text)]
    {:remaining (into []
                      (map (comp words/word-key #(str/replace % #"^\s*['\"]|['\"]\s*$" "")))
                      (str/split remaining #","))
     :clue      (words/word-key clue)
     :guess     (-> (str/split output #",") first words/word-key)}))

(defn- turns []
  (into []
        (comp (map (fn [[split sha256]]
                     (data/cached (str "human-games/generate_guess_task-" split ".csv")
                                  {:url (str source split ".csv") :sha256 sha256})))
              (mapcat (fn [file]
                        (let [[header & rows] (-> (slurp file) csv/read-csv)]
                          (eduction (map (partial zipmap header)) rows))))
              (map parse-turn)
              (filter (fn [{:keys [remaining guess]}] (some #{guess} remaining))))
        held-out))

(defn- model []
  (let [{:strs [dims cards clues]} (-> (io/file "resources/public/data/vocab.json") slurp json/read-str)
        bytes (-> (io/file "resources/public/data/vectors.bin") .toPath java.nio.file.Files/readAllBytes)]
    {:table     (vectors/table bytes dims (+ (count cards) (count clues)))
     :cards     (into {}
                      (map-indexed (fn [i {:strs [word spread phrases associated]}]
                                     [(words/word-key word) {:row i :spread spread :phrases (into #{} phrases)
                                                            :associated (into #{} associated)}]))
                      cards)
     :clues     (into {} (map-indexed (fn [i clue] [clue i])) clues)}))

(defn- predict [{:keys [table cards clues]} {:keys [remaining clue]}]
  (let [clue-index (clues clue)]
    (-> (into {}
              (map (fn [word]
                     (let [{:keys [row phrases associated] [mean deviation] :spread} (cards word)
                           similarity (vectors/similarity table row (+ (count cards) clue-index))]
                       [word (scoring/strength (/ (- similarity mean) deviation)
                                               (contains? phrases clue-index)
                                               (contains? associated clue-index))])))
              remaining)
        (scoring/rank-guesses 1))))

(defn -main [& _]
  (let [{:keys [clues] :as model} (model)
        results (into []
                      (comp (filter (comp clues :clue))
                            (map (fn [{:keys [guess] :as turn}]
                                   (let [ranked (predict model turn)]
                                     {:first? (= guess (:card (first ranked)))
                                      :share  (some #(when (= guess (:card %)) (:share %)) ranked)}))))
                      (turns))
        average (fn [f] (/ (transduce (map f) + results) (double (count results))))]
    (println (format "%d turns: predicted the first guess %.1f%% of the time, log loss %.3f"
                     (count results)
                     (* 100 (average #(if (:first? %) 1 0)))
                     (average #(- (Math/log (:share %))))))))
