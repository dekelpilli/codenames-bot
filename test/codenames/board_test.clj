(ns codenames.board-test
  (:require [clojure.test :refer [deftest is testing]]
            [codenames.board :as board]))

(deftest layouts-match-the-app
  (doseq [[columns rows] [[4 4] [5 4] [5 5] [6 5] [6 6] [7 6] [7 7]]]
    (is (= columns (board/layouts (* columns rows))) (str columns "x" rows))))

(deftest changing-team-keeps-colours
  (let [b (-> (board/blank 20)
              (board/paint 0 :mine)
              (board/paint 1 :theirs)
              (board/paint 2 :assassin)
              (board/set-team :blue))]
    (is (= [:theirs :mine :assassin :unknown]
           (into [] (comp (map :owner) (take 4)) (:cards b))))
    (is (= b (board/set-team b :blue)))))

(deftest painting-toggles
  (let [b (board/blank 20)]
    (is (= b (-> (board/paint b 3 :neutral) (board/paint 3 :neutral))))
    (is (= b (-> (board/paint b 3 :revealed) (board/paint 3 :revealed))))))

(deftest filling
  (is (= ["NEW YORK" "STAR" "PIE"] (board/parse-words "new york\n star,\n\nPie;")))
  (is (= ["STAR" "PIE"] (board/parse-words "star, pie\n")))
  (testing "commas inside a phrase are kept when each phrase has its own line"
    (is (= ["BUY IT, USE IT" "STAR"] (board/parse-words "Buy it, use it\nstar"))))
  (testing "the smallest layout that fits is used"
    (is (= 16 (-> (board/fill (board/blank 25) ["A"]) :cards count)))
    (is (= 30 (-> (board/fill (board/blank 25) (mapv str (range 26))) :cards count)))
    (is (= 49 (-> (board/fill (board/blank 25) (mapv str (range 60))) :cards count)))))

(deftest dealing
  (let [{:keys [cards]} (board/deal (board/blank 25) (mapv str (range 100)))]
    (is (= {:mine 9 :theirs 8 :neutral 7 :assassin 1} (frequencies (map :owner cards))))
    (is (apply distinct? (map :word cards)))))

(deftest cards-in-play
  (is (= [1] (-> (board/fill (board/blank 20) ["A" "B"])
                 (board/paint 0 :revealed)
                 board/in-play))))

(deftest picks-left
  (let [board (-> (board/blank 16)
                  (assoc :mode :case)
                  (assoc-in [:clue :count] 3)
                  (board/paint 0 :revealed))]
    (is (= 2 (board/picks-left board)))
    (is (= 3 (board/picks-left (assoc board :mode :team-v-team))))
    (is (= :infinity (board/picks-left (assoc-in board [:clue :count] :infinity))))))
