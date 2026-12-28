(ns codenames.scoring
  "Predicts which cards an operative would pick for a clue, and from that the value of giving it.
  The constants were fitted to 6,583 turns played by people.")

(def ^:private slope 1.383)
(def ^:private strong-slope -0.676)
(def ^:private strongest-slope -0.329)
(def ^:private phrase-bonus 0.694)

(def ^:private lapse
  "How often a pick is effectively random."
  0.0234)

(def ^:private later-pick-scale
  "People follow a clue less reliably after their first pick."
  0.6)

(defn strength
  "How strongly a clue points at a card. `z` is their similarity in standard deviations above the
  card's typical similarity, which stops cards that resemble everything from looking related."
  [z phrase?]
  (let [z (max 0.0 z)]
    (cond-> (+ (* slope z)
               (* strong-slope (max 0.0 (- z 3.0)))
               (* strongest-slope (max 0.0 (- z 5.0))))
      phrase? (+ phrase-bonus))))

(def ^:private nodes
  "Gauss-Legendre points and weights on the interval 0 to 1."
  (into []
        (mapcat (fn [[x w]] [[(* 0.5 (- 1.0 x)) (* 0.5 w)] [(* 0.5 (+ 1.0 x)) (* 0.5 w)]]))
        [[0.1834346424956498 0.3626837833783620] [0.5255324099163290 0.3137066458778873]
         [0.7966664774136267 0.2223810344533745] [0.9602898564975363 0.1012285362903763]]))

(def ^:private log-points (double-array (mapv #(Math/log (first %)) nodes)))
(def ^:private point-weights (double-array (mapv second nodes)))

(defn- streaks!
  "Fills `out` with the chance that at least 1, 2, ... of the picks are own cards before a wrong one.
  Picks follow the weights, like a race: each card finishes at a random time, faster if its weight is
  higher, so the chances come from one integral over when the first wrong card finishes."
  [^doubles own own-count wrong ^doubles dist ^doubles out]
  (let [limit (alength out)]
    (dotimes [k limit] (aset out k 0.0))
    (dotimes [p (alength log-points)]
      (let [log-u  (/ (aget log-points p) wrong)
            weight (aget point-weights p)]
        (aset dist 0 1.0)
        (dotimes [k limit] (aset dist (inc k) 0.0))
        (dotimes [i own-count]
          (let [hit (- 1.0 (Math/exp (* (aget own i) log-u)))]
            (loop [k limit]
              (when (pos? k)
                (aset dist k (+ (* (aget dist k) (if (= k limit) 1.0 (- 1.0 hit)))
                                (* (aget dist (dec k)) hit)))
                (recur (dec k))))
            (aset dist 0 (* (aget dist 0) (- 1.0 hit)))))
        (loop [k limit at-least 0.0]
          (when (pos? k)
            (let [at-least (+ at-least (aget dist k))]
              (aset out (dec k) (+ (aget out (dec k)) (* weight at-least)))
              (recur (dec k) at-least))))))
    out))

(defn- weight [strength scale top]
  (Math/exp (* scale (- strength top))))

(defn- column!
  "Copies clue `j` of every row into `out`, returning the largest value."
  [rows ^long j ^doubles out]
  (let [n (alength out)]
    (loop [i 0 top 0.0]
      (if (< i n)
        (let [x (aget ^doubles (aget ^objects rows i) j)]
          (aset out i x)
          (recur (inc i) (if (> x top) x top)))
        top))))

(defn- weights!
  "Turns strengths into pick weights in `out`, returning their total."
  [^doubles strengths scale top ^doubles out]
  (let [n     (alength out)
        scale (double scale)
        top   (double top)]
    (loop [i 0 total 0.0]
      (if (< i n)
        (let [w (Math/exp (* scale (- (aget strengths i) top)))]
          (aset out i w)
          (recur (inc i) (+ total w)))
        total))))

(defn- sum-first [^doubles xs ^long n]
  (loop [i 0 total 0.0]
    (if (< i n)
      (recur (inc i) (+ total (aget xs i)))
      total)))

(defn- noise
  "Weight added to every card so that a fraction `lapse` of picks are random."
  [total n]
  (/ (* lapse total) (* (- 1.0 lapse) n)))

(defn- costs
  "What ending the turn on each kind of card costs, in own cards."
  [boldness]
  (let [between (fn [cautious bold] (+ cautious (* boldness (- bold cautious))))]
    {:theirs   (between 1.8 0.9)
     :both     (between 1.8 0.9)
     :neutral  (between 0.7 0.25)
     :unknown  (between 0.7 0.25)
     :assassin (between 10.0 5.0)}))

(def ^:private common-rank 1500)
(def ^:private rarity-cost 0.1)
(def ^:private likely-first-pick 0.6)
(def ^:private least-first-pick 0.4)
(def ^:private enough-clues 200)
(def ^:private most-cards 6)
(def ^:private stand-in-strength
  "Strength of the wrong card assumed when none are left, so that clues must still be clear."
  1.4)

(defn- rarity [j]
  (->> (/ (inc j) common-rank) Math/log (max 0.0) (* rarity-cost)))

(defn- mean-cost
  "The expected cost of a wrong pick. Wrong cards follow the own cards in `weights`."
  [^doubles weights ^doubles wrong-costs own-count extra wrong]
  (let [extra (double extra)]
    (loop [i 0 total 0.0]
      (if (< i (alength wrong-costs))
        (recur (inc i) (+ total (* (aget wrong-costs i) (+ extra (aget weights (+ own-count i))))))
        (/ total wrong)))))

(defn- best-count
  "The most valuable number of cards for one clue, as [value clue count chance], or nil."
  [j ^doubles chances first-pick cost min-count]
  (let [correction (/ first-pick (aget chances 0))
        fixed-cost (rarity j)]
    (loop [k 0 expected 0.0 best nil]
      (if (= k (alength chances))
        best
        (let [chance   (* correction (aget chances k))
              expected (+ expected chance)
              value    (- expected (* cost (- 1.0 chance)) fixed-cost)]
          (recur (inc k)
                 expected
                 (if (and (>= (inc k) min-count)
                          (pos? value)
                          (or (nil? best) (> value (first best))))
                   [value j (inc k) chance]
                   best)))))))

(defn- score-clues
  "The best count for each worthwhile clue, as [value clue count chance]."
  [strengths owners clue-count {:keys [boldness min-count]} required-first-pick]
  (let [cost-of     (costs boldness)
        mine        (into [] (keep-indexed #(when (= :mine %2) (nth strengths %1))) owners)
        others      (into [] (keep-indexed #(when-let [cost (cost-of %2)] [(nth strengths %1) cost])) owners)
        others      (if (seq others)
                      others
                      [[(double-array (repeat clue-count stand-in-strength)) (cost-of :neutral)]])
        own-count   (count mine)
        rows        (object-array (into mine (map first) others))
        wrong-costs (double-array (mapv second others))
        n           (alength rows)
        limit       (min most-cards own-count)
        column      (double-array n)
        weights     (double-array n)
        own         (double-array own-count)
        dist        (double-array (inc limit))
        chances     (double-array limit)]
    (loop [j 0 scored (transient [])]
      (if (or (= j clue-count) (zero? own-count))
        (persistent! scored)
        (let [top        (column! rows j column)
              total      (weights! column 1.0 top weights)
              first-pick (+ (* (- 1.0 lapse) (/ (sum-first weights own-count) total))
                            (/ (* lapse own-count) n))]
          (if (< first-pick required-first-pick)
            (recur (inc j) scored)
            (let [total (weights! column later-pick-scale top weights)
                  extra (noise total n)
                  wrong (+ (- total (sum-first weights own-count))
                           (* extra (- n own-count)))
                  cost  (mean-cost weights wrong-costs own-count extra wrong)]
              (dotimes [i own-count]
                (aset own i (double (+ extra (aget weights i)))))
              (streaks! own own-count wrong dist chances)
              (recur (inc j)
                     (if-let [best (best-count j chances first-pick cost min-count)]
                       (conj! scored best)
                       scored)))))))))

(defn- worthwhile-clues
  "Scores the clues likely to work, and riskier ones only when there are few of those."
  [strengths owners clue-count options]
  (let [score  (partial score-clues strengths owners clue-count options)
        likely (score likely-first-pick)]
    (if (< (count likely) enough-clues)
      (score least-first-pick)
      likely)))

(def ^:private defaults
  {:boldness  0.5
   :min-count 1
   :limit     10})

(defn- describe [strengths owners [value j k chance]]
  (let [cost-of (costs 0.5)
        ranked  (->> (range (count owners))
                     (mapv (fn [i] {:card     i
                                    :owner    (nth owners i)
                                    :strength (aget ^doubles (nth strengths i) j)}))
                     (sort-by (comp - :strength)))]
    {:clue     j
     :count    k
     :score    value
     :chance   chance
     :intended (into [] (comp (filter #(= :mine (:owner %))) (take k) (map :card)) ranked)
     :risk     (->> (filterv #(cost-of (:owner %)) ranked)
                    first)}))

(defn- per-target
  "How many clues to keep for one set of cards."
  [target]
  (if (= 1 (count target)) 2 3))

(defn rank-clues
  "Ranks clues for a spymaster by the expected value of the turn.
  `strengths` holds one array per card in play, indexed by clue with the commonest clues first;
  `owners` is parallel to it. `allowed?` takes a clue index. `variants?` takes two, and only the
  better of two variants is kept. Only a few clues are kept for any one set of cards."
  [{:keys [strengths owners clue-count allowed? variants? options]}]
  (let [{:keys [limit] :as options} (merge defaults options)]
    (->> (worthwhile-clues strengths owners clue-count options)
         (sort-by (comp - first))
         (reduce (fn [{:keys [targets found] :as acc} [_ j :as scored]]
                   (cond
                     (= limit (count found)) (reduced acc)
                     (or (some #(variants? j (:clue %)) found) (not (allowed? j))) acc
                     :else (let [{:keys [intended] :as clue} (describe strengths owners scored)
                                 target (into #{} intended)]
                             (if (= (per-target target) (targets target 0))
                               acc
                               {:targets (update targets target (fnil inc 0))
                                :found   (conj found clue)}))))
                 {:targets {} :found []})
         :found)))

(def ^:private related
  "Strength above which an unlimited clue is taken to point at a card."
  3.0)

(defn rank-guesses
  "Ranks cards for an operative. `strengths` maps card index to how strongly the clue points at it.
  `picks` is how many cards are left to find, 0 for \"none of ours\", or :infinity.
  Each `:share` is the chance of that card being the best first pick."
  [strengths picks]
  (let [direction (if (= 0 picks) -1 1)
        ranked    (->> (sort-by (comp - (partial * direction) val) strengths)
                       (into []))
        top       (some->> ranked first val (* direction))
        weights   (mapv (fn [[_ s]] (weight (* direction s) 1.0 top)) ranked)
        total     (reduce + weights)
        extra     (noise total (max 1 (count ranked)))
        suggested (case picks
                    0 1
                    :infinity (-> (filterv #(> (val %) related) ranked)
                                  count
                                  (max 1))
                    picks)]
    (into []
          (map-indexed (fn [i [card _]]
                         {:card       card
                          :share      (* (- 1.0 lapse) (/ (+ extra (nth weights i)) total))
                          :suggested? (< i suggested)}))
          ranked)))
