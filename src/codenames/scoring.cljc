(ns codenames.scoring
  "Predicts which cards an operative would pick for a clue, and from that the value of giving it.
  The constants were fitted to 6,583 turns played by people.")

(def ^:private slope 1.383)
(def ^:private strong-slope -0.676)
(def ^:private strongest-slope -0.329)
(def ^:private phrase-bonus 0.694)
(def ^:private least-associated
  "Strength of a listed association before its bonus, however low the similarity."
  4.0)

(def ^:private lapse
  "How often a pick is effectively random."
  0.0234)

(def ^:private later-pick-scale
  "People follow a clue less reliably after their first pick."
  0.6)

(def ^:private later-trait-scale
  "Every card with a trait fits as well as the first."
  1.0)

(defn strength
  "How strongly a clue points at a card. `z` is their similarity in standard deviations above the
  card's typical similarity, which stops cards that resemble everything from looking related.
  `phrase?` is whether they form a known phrase, `associated?` whether people link them."
  [z phrase? associated?]
  (let [z (max 0.0 z)]
    (cond-> (+ (* slope z)
               (* strong-slope (max 0.0 (- z 3.0)))
               (* strongest-slope (max 0.0 (- z 5.0))))
      associated? (max least-associated)
      (or phrase? associated?) (+ phrase-bonus))))

(defn doubtful
  "A copy of a card's strengths, lowered by `doubt` for every clue not `known?` to go with it."
  [^doubles row doubt known?]
  (let [n   (alength row)
        out (double-array n)]
    (dotimes [i n]
      (aset out i (double (- (aget row i) (if (known? i) 0.0 doubt)))))
    out))

;; How strongly a clue that names a trait, such as "places", points at cards that have it. Fitted to
;; the 482 turns people played with such a clue.
(def ^:private fitting-strength 6.0)
(def ^:private arguable-strength 3.0)

(defn trait-strength
  "How strongly a clue that names a trait points at a card. `fit` is :yes, :maybe or :no, and
  `ordinary` is the strength of the same word as a normal clue."
  [fit ordinary]
  (case fit
    :yes   (max fitting-strength ordinary)
    :maybe (max arguable-strength ordinary)
    :no    ordinary))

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

(def ^:private single-rarity-cost
  "Clues for one card are nearly all likely to work, so the obvious ones should come first."
  0.15)
(def ^:private clarity-value
  "What each unit of strength is worth when comparing clues for one card."
  0.2)

(def ^:private likely-first-pick 0.6)
(def ^:private least-first-pick 0.4)
(def ^:private enough-clues 200)
(def ^:private most-cards 6)
(def ^:private stand-in-strength
  "Strength of the wrong card assumed when none are left, so that clues must still be clear."
  1.4)

(defn- rarity [j]
  (->> (/ (inc j) common-rank) Math/log (max 0.0)))

(defn- mean-cost
  "The expected cost of a wrong pick. Wrong cards follow the own cards in `weights`."
  [^doubles weights ^doubles wrong-costs own-count extra wrong]
  (let [extra (double extra)]
    (loop [i 0 total 0.0]
      (if (< i (alength wrong-costs))
        (recur (inc i) (+ total (* (aget wrong-costs i) (+ extra (aget weights (+ own-count i))))))
        (/ total wrong)))))

(defn- best-count
  "The most valuable number of cards for one clue, as [value clue count chance top], or nil.
  `top` is the clue's strength for its closest card."
  [j ^doubles chances first-pick top cost min-count max-count]
  (let [correction (/ first-pick (aget chances 0))
        rare       (rarity j)]
    (loop [k 0 expected 0.0 best nil]
      (if (or (= k (alength chances)) (= k max-count))
        best
        (let [chance   (* correction (aget chances k))
              expected (+ expected chance)
              gain     (- expected (* cost (- 1.0 chance)))
              value    (- gain (* rare (if (zero? k) single-rarity-cost rarity-cost)))]
          (recur (inc k)
                 expected
                 (if (and (>= (inc k) min-count)
                          (pos? gain)
                          (or (nil? best) (> value (first best))))
                   [value j (inc k) chance top]
                   best)))))))

(defn- score-clues
  "The best count for each worthwhile clue, as [value clue count chance top].
  `later-scale` is how reliably people follow a clue after their first pick, compared with that pick,
  and `max-count` takes a clue and gives the most cards it can be for."
  [strengths owners clue-count
   {:keys [boldness min-count later-scale max-count]
    :or   {later-scale later-pick-scale max-count (constantly most-cards)}}
   required-first-pick]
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
            (let [total (weights! column later-scale top weights)
                  extra (noise total n)
                  wrong (+ (- total (sum-first weights own-count))
                           (* extra (- n own-count)))
                  cost  (mean-cost weights wrong-costs own-count extra wrong)]
              (dotimes [i own-count]
                (aset own i (double (+ extra (aget weights i)))))
              (streaks! own own-count wrong dist chances)
              (recur (inc j)
                     (if-let [best (best-count j chances first-pick top cost min-count (max-count j))]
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

(def ^:private link-value
  "What a clue for one card gains for being a listed association of an own card."
  0.4)

(defn- compare-singles
  "Orders the clues for one card by how clear they are and whether they are listed associations.
  The best of them keeps its value, so that they compare fairly with clues for several cards."
  [allowed? linked? scored]
  (let [single? (fn [[_ _ k]] (= 1 k))
        appeal  (fn [[value j :as clue]]
                  (+ value (* clarity-value (peek clue)) (if (linked? j) link-value 0.0)))
        singles (filterv single? scored)
        best    (fn [f]
                  (->> (sort-by (comp - f) singles)
                       (some #(when (allowed? (second %)) (f %)))))]
    (if-let [most-appealing (best appeal)]
      (let [excess (- most-appealing (best first))]
        (mapv #(cond-> % (single? %) (assoc 0 (- (appeal %) excess))) scored))
      scored)))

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

(def ^:private most-considered
  "How many of the best allowed clues to choose the final few from."
  100)
(def ^:private repetition-cost
  "What a clue loses, per unit of similarity, for repeating the idea of a clue already chosen."
  0.25)
(def ^:private distinct-enough
  "Similarity below which two clues count as different ideas."
  0.3)

(defn- choose
  "The next clue: the most valuable one once repetition is counted, putting off clues for sets of
  cards that already have a few."
  [targets candidates]
  (let [full? (fn [{:keys [target]}] (<= (per-target target) (targets target 0)))
        value (fn [{:keys [score repetition]}] (- score (* repetition-cost repetition)))]
    (->> candidates
         (sort-by (juxt full? (comp - value)))
         first)))

(defn- spread-out
  "Picks up to `limit` clues that differ in the cards they are for and in the ideas they use."
  [limit variants? similarity candidates]
  (loop [chosen [] targets {} candidates candidates]
    (if (or (= limit (count chosen)) (empty? candidates))
      chosen
      (let [{:keys [clue target] :as best} (choose targets candidates)]
        (recur (conj chosen (dissoc best :target :repetition))
               (update targets target (fnil inc 0))
               (into []
                     (comp (remove #(or (= clue (:clue %)) (variants? clue (:clue %))))
                           (map (fn [other]
                                  (update other :repetition
                                          max (- (similarity clue (:clue other)) distinct-enough)))))
                     candidates))))))

(def ^:private fewest-for-trait
  "The fewest own cards a clue that names a trait may be for."
  2)

(defn- score-traits
  "Scores clues that name a trait, as candidates numbered from `clue-count` up."
  [{:keys [strengths allowed?] n :count} owners clue-count options]
  (let [own     (into [] (keep-indexed #(when (= :mine %2) (nth strengths %1))) owners)
        fitting (fn [j]
                  (count (filterv #(<= fitting-strength (aget ^doubles % j)) own)))
        options (-> (update options :min-count max fewest-for-trait)
                    (assoc :max-count fitting :later-scale later-trait-scale))]
    (into []
          (comp (filter (comp allowed? second))
                (map (partial describe strengths owners))
                (map (fn [{:keys [risk] :as clue}]
                       (cond-> (update clue :clue + clue-count)
                         (not (pos? (:strength risk 0.0))) (assoc :risk nil)))))
          (when (pos? n)
            (score-clues strengths owners n options least-first-pick)))))

(defn- candidate [suggestion]
  (assoc suggestion :target (into #{} (:intended suggestion)) :repetition 0.0))

(defn rank-clues
  "Ranks clues for a spymaster by the expected value of the turn.
  `strengths` holds one array per card in play, indexed by clue with the commonest clues first;
  `owners` is parallel to it. `allowed?` takes a clue index, as does `linked?`,
  which says whether it is a listed association of an own card. `variants?` takes two, and only the
  better of two variants is kept. `similarity` takes two and is used to vary the ideas offered.
  `traits` holds the `:strengths`, `:count` and `:allowed?` of clues that name a trait, which are
  numbered from `clue-count` up in the results."
  [{:keys [strengths owners clue-count allowed? linked? variants? similarity traits options]
    :or   {linked? (constantly false) similarity (constantly 0.0) traits {:count 0}}}]
  (let [{:keys [limit] :as options} (merge defaults options)]
    (->> (worthwhile-clues strengths owners clue-count options)
         (compare-singles allowed? linked?)
         (sort-by (comp - first))
         (into []
               (comp (filter (comp allowed? second))
                     (take most-considered)
                     (map (comp candidate (partial describe strengths owners)))))
         (into (mapv candidate (score-traits traits owners clue-count options)))
         (spread-out limit variants? similarity))))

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
