(ns codenames.scoring-test
  (:require [clojure.test :refer [deftest is testing]]
            [codenames.scoring :as scoring]))

(defn- rank [owners rows & [options]]
  (scoring/rank-clues {:strengths  (mapv double-array rows)
                       :owners     owners
                       :clue-count (count (first rows))
                       :allowed?   (constantly true)
                       :variants?  (constantly false)
                       :options    options}))

(defn- streaks
  "The chance of picking at least 1, 2, ... own cards before a wrong one, by trying every order."
  [own wrong depth]
  (letfn [(chance [own depth]
            (if (zero? depth)
              1.0
              (let [total (+ wrong (reduce + own))]
                (transduce (map (fn [i]
                                  (* (/ (nth own i) total)
                                     (chance (into (subvec own 0 i) (subvec own (inc i))) (dec depth)))))
                           +
                           0.0
                           (range (count own))))))]
    (mapv #(chance own (inc %)) (range depth))))

(deftest streaks-match-enumeration
  (doseq [[own wrong] [[[5.0 3.0 1.0 0.2] 2.0]
                       [[1.0 1.0 1.0] 0.1]
                       [[20.0 0.5] 1.0]
                       [[0.4 0.3 0.2 0.1 0.1] 4.0]]
          :let [depth    (min 3 (count own))
                actual   (#'scoring/streaks! (double-array own) (count own) wrong
                           (double-array (inc depth)) (double-array depth))
                expected (streaks own wrong depth)]]
    (is (every? #(< (abs %) 0.005) (mapv - actual expected)) (str own))))

(deftest strength-rises-and-levels-off
  (let [gains (->> (mapv #(scoring/strength % false false) [0 2 4 6 8])
                   (partition 2 1)
                   (mapv (fn [[a b]] (- b a))))]
    (is (every? pos? gains))
    (is (apply >= gains)))
  (is (= 0.0 (scoring/strength -2.0 false false)))
  (is (> (scoring/strength 2.0 true false) (scoring/strength 2.0 false false)))
  (testing "a listed association counts however low the similarity, and never lowers a strong one"
    (is (> (scoring/strength 0.0 false true) (scoring/strength 3.0 false false)))
    (is (> (scoring/strength 9.0 false true) (scoring/strength 9.0 false false)))))

(deftest prefers-clues-covering-several-cards
  (let [[best] (rank [:mine :mine :theirs]
                     [[6.0 5.0]
                      [0.0 5.0]
                      [0.0 0.0]])]
    (is (= 1 (:clue best)))
    (is (= 2 (:count best)))
    (is (= #{0 1} (into #{} (:intended best))))))

(deftest avoids-wrong-cards
  (testing "a wrong card closer than ours rules the clue out"
    (is (empty? (rank [:mine :theirs] [[4.0] [5.0]]))))
  (testing "worse mistakes make a clue worth less"
    (let [value #(-> (rank [:mine %] [[5.0] [2.0]]) first :score)]
      (is (> (value :neutral) (value :theirs) (value :assassin)))))
  (testing "the count stops before a card that a wrong one would beat"
    (is (= 1 (-> (rank [:mine :mine :theirs] [[7.0] [1.0] [4.0]])
                 first
                 :count))))
  (testing "a clue unrelated to our cards is not offered when no wrong cards are left"
    (is (empty? (rank [:mine] [[0.0]])))
    (is (seq (rank [:mine] [[5.0]]))))
  (testing "the riskiest wrong card is reported"
    (is (= 2 (-> (rank [:mine :neutral :theirs] [[7.0] [0.0] [2.0]])
                 first
                 :risk
                 :card)))))

(deftest respects-options
  (is (empty? (rank [:mine :neutral] [[7.0] [0.0]] {:min-count 2})))
  (is (= 1 (count (rank [:mine :neutral] [[7.0 6.0 5.0] [0.0 0.0 0.0]] {:limit 1}))))
  (testing "bolder play accepts looser links and higher counts"
    (let [rows   [[6.0] [3.5] [3.2] [2.8]]
          owners [:mine :mine :mine :theirs]
          number #(-> (rank owners rows {:boldness %}) first (:count 0))]
      (is (< (number 0) (number 1))))))

(deftest drops-variants
  (is (= [0] (->> (scoring/rank-clues {:strengths  [(double-array [7.0 6.0]) (double-array [0.0 0.0])]
                                       :owners     [:mine :neutral]
                                       :clue-count 2
                                       :allowed?   (constantly true)
                                       :variants?  (constantly true)})
                  (mapv :clue)))))

(deftest prefers-clearer-clues
  (is (= 1 (-> (rank [:mine :neutral] [[6.0 8.0] [0.0 0.0]]) first :clue))))

(deftest clues-are-spread-over-targets
  (let [clues (rank [:mine :mine :neutral]
                    [[7.0 7.0 7.0 7.0 7.0 0.0]
                     [0.0 0.0 0.0 0.0 0.0 7.0]
                     [4.0 4.0 4.0 4.0 4.0 4.0]])]
    (is (= {[0] 2 [1] 1} (->> (take 3 clues) (mapv :intended) frequencies)))
    (testing "then filled up with more for the same cards"
      (is (= 6 (count clues))))))

(deftest prefers-listed-associations
  (let [clues (fn [rows owners]
                (scoring/rank-clues {:strengths  (mapv double-array rows)
                                     :owners     owners
                                     :clue-count 2
                                     :allowed?   (constantly true)
                                     :linked?    #{1}
                                     :variants?  (constantly false)}))]
    (is (= [1 0] (mapv :clue (clues [[7.0 6.0] [0.0 0.0]] [:mine :neutral]))))
    (testing "without putting them ahead of a good clue for two cards"
      (is (= 0 (:clue (first (clues [[7.0 7.0] [7.0 0.0] [0.0 0.0]] [:mine :mine :neutral]))))))))

(deftest doubts-unlisted-clues
  (let [row (double-array [5.0 5.0])]
    (is (= [5.0 4.0] (vec (scoring/doubtful row 1.0 #{0}))))
    (is (= [5.0 5.0] (vec row)))))

(deftest varies-ideas
  (let [clues (fn [similarity]
                (->> (scoring/rank-clues {:strengths  [(double-array [7.0 6.9 6.5]) (double-array [0.0 0.0 0.0])]
                                          :owners     [:mine :neutral]
                                          :clue-count 3
                                          :allowed?   (constantly true)
                                          :variants?  (constantly false)
                                          :similarity similarity})
                     (mapv :clue)))]
    (is (= [0 1 2] (clues (constantly 0.0))))
    (testing "a different idea comes before one close to the best clue"
      (is (= [0 2 1] (clues #(if (= #{0 1} (hash-set %1 %2)) 0.9 0.0)))))))

(deftest guesses
  (let [strengths {0 0.5, 1 6.0, 2 4.0}
        guess     (partial scoring/rank-guesses strengths)]
    (is (= [1 2 0] (mapv :card (guess 2))))
    (is (= [true true false] (mapv :suggested? (guess 2))))
    (is (< 0.999 (transduce (map :share) + (guess 2)) 1.001))
    (is (= [] (scoring/rank-guesses {} 2)))
    (testing "zero points away from the related words"
      (is (= [0 2 1] (mapv :card (guess 0)))))
    (testing "infinity suggests every related card"
      (is (= [true true false] (mapv :suggested? (guess :infinity)))))))
