(ns codenames.words-test
  (:require [clojure.test :refer [deftest are is testing]]
            [codenames.words :as words]))

(deftest word-keys
  (are [in out] (= out (words/word-key in))
    "STAR" "star"
    "NEW YORK" "new_york"
    "ST. PATRICK" "st_patrick"
    "NICE DAY FOR FISHIN', AIN'T IT?" "nice_day_for_fishin_aint_it"
    "PALÉ" "palé"))

(deftest clue-validity
  (let [blocking (words/blocking-parts ["ambulance" "new_york" "baby" "knife" "run" "tooth" "armor" "the_spy_who_came"])]
    (testing "forms of visible words are rejected"
      (are [clue] (not (words/clue-allowed? blocking clue))
        "ambulances" "ambulance" "yorkshire" "babies" "knives" "running" "spying" "teeth" "armour" "armoured"))
    (testing "malformed clues are rejected"
      (are [clue] (not (words/clue-allowed? blocking clue))
        "ice cream" "mp3" "x-ray"))
    (testing "unrelated words are allowed"
      (are [clue] (words/clue-allowed? blocking clue)
        "hospital" "city" "theatre" "cutlery"))))

(deftest covered-words-do-not-block
  (is (words/clue-allowed? (words/blocking-parts ["star"]) "ambulances")))

(deftest variants
  (is (words/variants? "orchestra" "orchestral"))
  (is (words/variants? "sings" "singing"))
  (is (words/variants? "die" "died"))
  (is (not (words/variants? "car" "carpet")))
  (is (not (words/variants? "river" "ocean"))))

(deftest compounds-of-plurals
  (is (not (words/clue-allowed? (words/blocking-parts ["skates"]) "skateboard")))
  (is (words/clue-allowed? (words/blocking-parts ["skates"]) "roller"))
  (is (words/clue-allowed? (words/blocking-parts ["glass"]) "gladiator")))

(deftest word-families
  (are [card clue] (not (words/clue-allowed? (words/blocking-parts [card]) clue))
    "spy" "spies"
    "bond_spies" "spy"
    "sky" "skies"
    "boardgame_cafe" "game"
    "boardgame_cafe" "games"
    "cowboy" "cows"
    "cowboy" "cowgirl"
    "mexico" "mexican"
    "pirate" "piracy"
    "greece" "greek"
    "polish" "poland"
    "thief" "theft"
    "gravitational" "gravity")
  (are [card clue] (words/clue-allowed? (words/blocking-parts [card]) clue)
    "bond" "spies"
    "sunset" "sunday"
    "shakespeare" "shaking"
    "rome" "romantic"))

(deftest only-visible-cards-block
  (is (not (words/clue-allowed? (words/blocking-parts ["bond" "spy"]) "spies")))
  (is (words/clue-allowed? (words/blocking-parts ["bond" "star"]) "spies")))

(deftest spelling-variants
  (is (not (words/clue-allowed? (words/blocking-parts ["theater"]) "theatre")))
  (is (not (words/clue-allowed? (words/blocking-parts ["center"]) "centre"))))
