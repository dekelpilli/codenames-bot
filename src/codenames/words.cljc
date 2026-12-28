(ns codenames.words
  (:require [clojure.string :as str]))

(defn word-key
  "Normalises a card or clue to the form used by the embeddings, e.g. \"St. Patrick\" -> \"st_patrick\"."
  [s]
  (-> (str/lower-case s)
      (str/replace #"['’]" "")
      (str/replace #"[^a-z0-9éíñöüç]+" "_")
      (str/replace #"^_+|_+$" "")))

(def ^:private ignored-parts
  #{"the" "and" "for" "with" "from" "you" "are" "all" "your" "who" "out"})

(defn parts [k]
  (str/split k #"_"))

(def ^:private suffixes
  [["ies" "y"] ["ied" "y"] ["ves" "f"] ["sses" "ss"] ["ings" ""] ["ing" ""] ["ers" ""] ["er" ""]
   ["ed" ""] ["es" ""] ["ly" ""] ["s" ""] ["e" ""] ["y" ""]])

(defn- strip-suffix [w]
  (or (some (fn [[suffix replacement]]
              (when (and (str/ends-with? w suffix)
                         (>= (- (count w) (count suffix)) 3))
                (-> (subs w 0 (- (count w) (count suffix)))
                    (str replacement))))
            suffixes)
      w))

(def ^:private irregular
  {"teeth" "tooth", "feet" "foot", "geese" "goose", "mice" "mouse", "lice" "louse", "dice" "die"
   "men" "man", "women" "woman", "children" "child", "people" "person", "oxen" "ox"
   "flew" "fly", "flown" "fly", "fell" "fall", "fallen" "fall", "drove" "drive", "driven" "drive"
   "rang" "ring", "rung" "ring", "sang" "sing", "sung" "sing", "song" "sing", "sank" "sink"
   "struck" "strike", "stuck" "stick", "threw" "throw", "thrown" "throw", "froze" "freeze"
   "frozen" "freeze", "caught" "catch", "bought" "buy", "taught" "teach", "wore" "wear"
   "worn" "wear", "swam" "swim", "swum" "swim", "swung" "swing", "led" "lead", "shot" "shoot"})

(defn- undouble [w]
  (let [n (count w)]
    (if (and (> n 3) (= (nth w (dec n)) (nth w (- n 2))))
      (subs w 0 (dec n))
      w)))

(defn stem
  "A deliberately aggressive stem, used only to decide whether two words are forms of each other."
  [w]
  (-> (irregular w w)
      (str/replace #"our(s|ed|ing)?$" "or$1")
      (str/replace #"([bt])re(s?)$" "$1er$2")
      strip-suffix
      strip-suffix
      undouble))

(defn- related-form? [clue part]
  (or (str/includes? clue part)
      (str/includes? part clue)
      (= (stem clue) (stem part))))

(defn variants?
  "Whether two clues are too alike to be worth suggesting together."
  [a b]
  (or (= (stem a) (stem b))
      (and (or (> (min (count a) (count b)) 3)
               (<= (abs (- (count a) (count b))) 1))
           (or (str/starts-with? a b)
               (str/starts-with? b a)))))

(defn blocking-parts
  "The parts of the visible card keys that a clue may not be a form of."
  [card-keys]
  (into #{}
        (comp (mapcat parts)
              (filter #(> (count %) 2))
              (remove ignored-parts))
        card-keys))

(defn clue-allowed? [blocking clue]
  (and (some? (re-matches #"[a-zéíñöüç]+" clue))
       (not-any? #(related-form? clue %) blocking)))
