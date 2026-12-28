(ns codenames.vectors-test
  (:require [clojure.test :refer [deftest is]]
            [codenames.vectors :as vectors]))

(def ^:private table
  (vectors/table (byte-array [3 4, 6 8, -4 3, -3 -4]) 2 4))

(deftest cosine
  (is (= [1.0 1.0 0.0 -1.0] (vec (vectors/similarities table 0 0 4))))
  (is (= [0.0 -1.0] (vec (vectors/similarities table 1 2 2))))
  (is (= 1.0 (vectors/similarity table 0 1))))

(deftest spread
  (is (= [2.0 1.0] (vectors/mean-and-deviation (double-array [1 3 1 3])))))
