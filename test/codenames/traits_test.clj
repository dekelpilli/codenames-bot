(ns codenames.traits-test
  (:require [clojure.test :refer [deftest is testing]]
            [codenames.scoring :as scoring]
            [codenames.traits :as traits]))

(def ^:private rhymes
  {"cat"    [["AE T" "K"]]
   "bat"    [["AE T" "B"]]
   "bored"  [["AO R D" "B"]]
   "board"  [["AO R D" "B"]]
   "tear"   [["IH R" "T"] ["EH R" "T"]]
   "bear"   [["EH R" "B"]]})

(deftest finds-rhymes-among-cards-in-play
  (is (= #{"cat" "bat"} (traits/rhyming-keys rhymes ["cat" "bat" "board" "tipi"])))
  (is (empty? (traits/rhyming-keys rhymes ["cat" "board"])))
  (testing "words that sound the same do not rhyme"
    (is (empty? (traits/rhyming-keys rhymes ["bored" "board"]))))
  (testing "any way of saying a word counts"
    (is (= #{"tear" "bear"} (traits/rhyming-keys rhymes ["tear" "bear"])))))

(deftest finds-how-cards-fit
  (let [[places rhyming] (traits/on-board [{:id "places" :clues #{"places" "place"} :yes #{"rome"} :maybe #{"bank"}}
                                           {:id "rhyming" :clues #{"rhyming"} :yes #{} :maybe #{}}]
                                          rhymes
                                          ["cat" "bat" "rome"])]
    (is (= [:yes :maybe :no] (mapv (partial traits/fit places) ["rome" "bank" "cat"])))
    (is (= [:yes :no] (mapv (partial traits/fit rhyming) ["cat" "rome"])))
    (is (= places (traits/for-clue [places rhyming] " Place ")))
    (is (nil? (traits/for-clue [places rhyming] "planet")))))

(defn- rank [owners fits & {:keys [allowed?] :or {allowed? (constantly true)}}]
  (scoring/rank-clues {:strengths  (mapv (fn [_] (double-array 1)) owners)
                       :owners     owners
                       :clue-count 1
                       :allowed?   (constantly true)
                       :variants?  (constantly false)
                       :traits     {:count     1
                                    :allowed?  allowed?
                                    :strengths (mapv #(double-array [(scoring/trait-strength % 0.0)]) fits)}}))

(defn- trait? [{:keys [clue]}]
  (= 1 clue))

(deftest suggests-traits
  (let [[best] (rank [:mine :mine :mine :theirs :assassin] [:yes :yes :yes :no :no])]
    (is (= [1 3] ((juxt :clue :count) best)))
    (is (= #{0 1 2} (into #{} (:intended best))))
    (is (nil? (:risk best))))
  (testing "a wrong card that fits as well spoils the clue"
    (let [score (fn [fits]
                  (or (some #(when (trait? %) (:score %)) (rank [:mine :mine :theirs :neutral] fits)) 0))]
      (is (> (score [:yes :yes :no :no]) (score [:yes :yes :maybe :no]) (score [:yes :yes :yes :no])))))
  (testing "one fitting card is not enough"
    (is (not-any? trait? (rank [:mine :mine :theirs] [:yes :no :no]))))
  (testing "cards that do not fit are never counted"
    (is (= 2 (-> (rank [:mine :mine :mine :theirs] [:yes :yes :no :no]) first :count))))
  (is (not-any? trait? (rank [:mine :mine :theirs] [:yes :yes :no] :allowed? (constantly false)))))
