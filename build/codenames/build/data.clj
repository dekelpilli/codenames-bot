(ns codenames.build.data
  "Builds the word vectors and vocabulary served to the browser."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [codenames.build.letters :as letters]
            [codenames.vectors :as vectors]
            [codenames.words :as words])
  (:import (java.io OutputStream)
           (java.security DigestInputStream MessageDigest)
           (java.util HexFormat)
           (java.util.zip GZIPInputStream)))

(def ^:private sources
  {"numberbatch-en-19.08.txt.gz"
   {:url    "https://conceptnet.s3.amazonaws.com/downloads/2019/numberbatch/numberbatch-en-19.08.txt.gz"
    :sha256 "90e57611eb71077ada9fd0b011fd0206de8ec13d035aced40b81b1a4d549c6a2"}
   "en_50k.txt"
   {:url    "https://raw.githubusercontent.com/hermitdave/FrequencyWords/072bbed282316a23651aa7068c7173aa7898cf80/content/2018/en/en_50k.txt"
    :sha256 "5351ff405b1126ef555791dd4d9798a48e3e9a501a9fc481a9da957752cfb458"}
   "cmudict.dict"
   {:url    "https://raw.githubusercontent.com/cmusphinx/cmudict/74790861f652b15e4ac49015a90074ad62a27690/cmudict.dict"
    :sha256 "81917843c7f44ce2b094ac63873c2c7a4cf802040792c455ba3ca406891c3d22"}})

(def ^:private dims 300)
(def ^:private suggestable-rank 20000)
(def ^:private lookup-size 35000)

(defn- sha256 [file]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (with-open [in (-> (io/input-stream file) (DigestInputStream. digest))]
      (io/copy in (OutputStream/nullOutputStream)))
    (-> (HexFormat/of) (.formatHex (.digest digest)))))

(defn cached
  "The named file in the cache, downloaded and checked first if needed."
  [file-name {:keys [url] expected :sha256}]
  (let [file (io/file ".cache" file-name)]
    (when-not (.exists file)
      (println "Downloading" file-name)
      (let [partial-file (io/file ".cache" (str file-name ".part"))]
        (io/make-parents file)
        (with-open [in (io/input-stream url)]
          (io/copy in partial-file))
        (let [actual (sha256 partial-file)]
          (when-not (= expected actual)
            (throw (ex-info (str url " did not return the expected file")
                            {:expected expected :actual actual :bytes (.length partial-file)}))))
        (.renameTo partial-file file)))
    file))

(defn- cached-source [file-name]
  (cached file-name (sources file-name)))

(defn- read-lines [file]
  (with-open [reader (io/reader file)]
    (into [] (line-seq reader))))

(defn- read-counts
  "Words with the number beside them, in file order."
  [file separator]
  (into []
        (keep (fn [line]
                (let [[word n] (str/split line separator)]
                  (when n [word (parse-long n)]))))
        (read-lines file)))

(defn- ranks [counts]
  (into {} (map-indexed (fn [i [word]] [word (inc i)])) counts))

(defn- ranked-clues
  "Single words found in both spoken and web text, as [word rank], commonest first."
  [spoken web-ranks]
  (->> (ranks spoken)
       (into [] (keep (fn [[word rank]]
                        (when-let [web-rank (and (re-matches #"[a-z]{3,}" word)
                                                 (web-ranks word))]
                          [word (Math/sqrt (* (double rank) web-rank))]))))
       (sort-by (juxt second first))
       (into [])))

(defn- parse-vector [line start]
  (let [out    (float-array dims)
        values (str/split (subs line start) #" ")]
    (dotimes [i dims]
      (aset out i (Float/parseFloat (nth values i))))
    out))

(defn- phrase-links
  "Card and clue pairs that make up a known phrase, e.g. \"ice_cream\" links ICE with cream."
  [^String phrase card-key? clue?]
  (let [link (fn [card clue] (when (and (card-key? card) (clue? clue)) [card clue]))
        cut  (fn [i] [(subs phrase 0 i) (subs phrase (inc i))])
        i    (.indexOf phrase "_")]
    (when (pos? i)
      (let [[clue card] (cut i)
            [card' clue'] (cut (.lastIndexOf phrase "_"))]
        (into [] (remove nil?) [(link card clue) (link card' clue')])))))

(defn- read-vectors
  "The vectors of the `wanted` words, and a map of card key to the clues it forms a phrase with."
  [file wanted card-key? clue?]
  (with-open [reader (-> (io/input-stream file) GZIPInputStream. io/reader)]
    (reduce (fn [acc ^String line]
              (let [end  (.indexOf line " ")
                    word (subs line 0 end)]
                (cond-> (reduce (fn [acc [card clue]] (update-in acc [:phrases card] (fnil conj #{}) clue))
                                acc
                                (phrase-links word card-key? clue?))
                  (wanted word) (assoc-in [:vectors word] (parse-vector line (inc end))))))
            {:vectors {} :phrases {}}
            (rest (line-seq reader)))))

(defn- unit [^floats v]
  (let [magnitude (Math/sqrt (areduce v i total 0.0 (+ total (* (aget v i) (aget v i)))))]
    (amap v i _ (float (/ (aget v i) magnitude)))))

(defn- weighted-sum [weighted-vectors]
  (let [out (float-array dims)]
    (doseq [[weight ^floats v] weighted-vectors
            i (range dims)]
      (aset out i (float (+ (aget out i) (* weight (aget v i))))))
    out))

(defn- combine
  "Averages word vectors, giving common words less influence."
  [vectors frequency tokens]
  (->> (into []
             (keep (fn [token]
                     (when-let [v (vectors token)]
                       [(/ 1e-3 (+ 1e-3 (frequency token 0.0))) (unit v)])))
             tokens)
       not-empty
       (#(some-> % weighted-sum unit))))

(defn- own-vector [vectors descriptions word]
  (let [k (words/word-key word)]
    (when-not (descriptions word)
      (some->> [k (str/replace k #"^the_" "")]
               (some vectors)
               unit))))

(defn- pieced?
  "Whether a card's vector has to be pieced together from the words in its name."
  [vectors descriptions word]
  (not (or (descriptions word) (own-vector vectors descriptions word))))

(defn- association-weight
  "How much a card's associations count beside its vector. A little helps to predict what people
  guess for core cards. Themed cards' vectors are less reliable, and can have the wrong sense."
  [vectors descriptions {:keys [word collections]}]
  (cond
    (pieced? vectors descriptions word) 1.5
    (or collections (descriptions word)) 1.0
    :else 0.15))

(defn- doubt
  "How much less an unlisted clue should be trusted to point at a card."
  [vectors descriptions {:keys [word collections]}]
  (cond
    (pieced? vectors descriptions word) 1.0
    collections 0.5))

(defn- card-vector
  "A card's own vector, or a mix of the words in its description or name, mixed with its associations."
  [vectors frequency descriptions associations {:keys [word] :as card}]
  (let [base    (or (own-vector vectors descriptions word)
                    (combine vectors frequency (or (descriptions word) (words/parts (words/word-key word)))))
        related (combine vectors frequency (associations word))]
    (if (and base related)
      (unit (weighted-sum [[1.0 base] [(association-weight vectors descriptions card) related]]))
      (or base related))))

(defn- read-word-lists
  "A map of card to a list of words."
  [file]
  (update-vals (-> (slurp file) edn/read-string) #(str/split % #" ")))

(defn- blocked-associations
  "The associated clues that a card's own name rules out, as [card clue]."
  [associations]
  (into []
        (mapcat (fn [[card clues]]
                  (let [blocking (words/blocking-parts [(words/word-key card)])]
                    (into []
                          (comp (remove #(words/clue-allowed? blocking %))
                                (map (fn [clue] [card clue])))
                          clues))))
        associations))

(defn- check-associations [associations cards clue?]
  (let [cards    (into #{} (map :word) cards)
        problems {:unknown-cards (into [] (remove cards) (keys associations))
                  :unknown-clues (into [] (comp cat (remove clue?)) (vals associations))
                  :blocked       (blocked-associations associations)}]
    (when (some seq (vals problems))
      (throw (ex-info "data/associations.edn has unknown words, or clues blocked by their own card" problems)))))

(defn- rhyme
  "The [ending onset] of a pronunciation: the sound from its last stressed vowel on, and the sound
  before that."
  [sounds]
  (let [start (->> (range (count sounds))
                   (filterv #(re-find #"[12]$" (nth sounds %)))
                   peek)]
    (when start
      [(->> (subvec sounds start)
            (mapv #(str/replace % #"\d" ""))
            (str/join " "))
       (nth sounds (dec start) "")])))

(defn- read-rhymes
  "A map of word to the distinct ways it can rhyme, for the `wanted` words."
  [file wanted]
  (-> (reduce (fn [rhymes line]
                (let [[word & sounds] (-> (str/replace line #" #.*" "") (str/split #" "))
                      word (str/replace word #"\(\d+\)$" "")
                      r    (when (wanted word) (rhyme (vec sounds)))]
                  (cond-> rhymes r (update word (fnil conj #{}) r))))
              {}
              (read-lines file))
      (update-vals vec)))

(defn- read-traits
  "The clues that name a trait, each with the indices of the cards that fit it and might fit it."
  [file cards]
  (let [card-index (into {} (map-indexed (fn [i {:keys [word]}] [word i])) cards)
        traits     (-> (slurp file) edn/read-string)
        problems   (into {}
                         (keep (fn [[id {:keys [yes maybe]}]]
                                 (let [all (into yes maybe)
                                       bad (into (filterv (complement card-index) all)
                                                 (comp (filter #(< 1 (val %))) (map key))
                                                 (frequencies all))]
                                   (when (seq bad) [id bad]))))
                         traits)]
    (when (seq problems)
      (throw (ex-info "data/traits.edn has unknown or repeated cards" problems)))
    (mapv (fn [[id trait]]
            (-> (update trait :yes (partial mapv card-index))
                (update :maybe (partial mapv card-index))
                (assoc :id (name id))))
          traits)))

(defn- quantise [^floats v]
  (let [largest (areduce v i m 0.0 (max m (Math/abs (aget v i))))
        out     (byte-array dims)]
    (dotimes [i dims]
      (aset out i (-> (/ (aget v i) largest)
                      (* 127.0)
                      Math/round
                      byte)))
    out))

(defn- read-cards []
  (let [themed (-> (io/file "data/words-en-themed.json") slurp json/read-str)]
    (-> (into [] (map (fn [word] {:word word})) (read-lines "data/words-en.txt"))
        (into (map (fn [[word collections]]
                     {:word (str/upper-case word) :collections collections}))
              (sort-by key themed))
        (into (map (fn [word] {:word word})) (read-lines "data/words-en-seen.txt")))))

(defn- with-links
  "Adds what the scorer needs to know about each card: its typical similarity to a clue, and the
  indices of clues it forms a phrase with or is associated with."
  [cards table suggestable clues phrases associations]
  (let [clue-index (into {} (map-indexed (fn [i clue] [clue i])) clues)
        start      (count cards)]
    (->> (range start)
         (pmap (fn [i]
                 (let [{:keys [word] :as card} (nth cards i)]
                   (assoc card
                     :spread (->> (vectors/similarities table i start suggestable)
                                  vectors/mean-and-deviation
                                  (mapv #(/ (Math/round (* 1e5 (double %))) 1e5)))
                     :phrases (->> (phrases (words/word-key word))
                                   (into [] (keep clue-index))
                                   sort
                                   vec)
                     :associated (into [] (keep clue-index) (associations word))))))
         (into []))))

(defn build []
  (let [spoken       (read-counts (cached-source "en_50k.txt") #" ")
        web-ranks    (into {} (read-counts "data/web-ranks.txt" #" "))
        spoken-total (transduce (map second) + spoken)
        frequency    (into {} (map (fn [[word n]] [word (/ (double n) spoken-total)])) spoken)
        excluded     (into #{} (map str/trim) (concat (read-lines "data/stopwords.txt")
                                                      (read-lines "data/excluded-clues.txt")))
        person?      (into #{} (map str/trim) (read-lines "data/names.txt"))
        descriptions (read-word-lists "data/descriptions.edn")
        associations (read-word-lists "data/associations.edn")
        associated   (into #{} cat (vals associations))
        cards        (read-cards)
        rhymes       (read-rhymes (cached-source "cmudict.dict")
                                  (into #{} (map (comp str/lower-case :word)) cards))
        card-keys    (into #{} (map (comp words/word-key :word)) cards)
        candidates   (ranked-clues spoken web-ranks)
        wanted       (-> (into card-keys (map first) candidates)
                         (into (map #(str/replace % #"^the_" "")) card-keys)
                         (into (mapcat words/parts) card-keys)
                         (into cat (vals descriptions))
                         (into associated))
        {:keys [vectors phrases]} (read-vectors (cached-source "numberbatch-en-19.08.txt.gz")
                                                wanted
                                                card-keys
                                                (into #{} (map first) candidates))
        rows         (mapv #(card-vector vectors frequency descriptions associations %) cards)
        missing      (into [] (keep-indexed #(when-not %2 (:word (nth cards %1)))) rows)
        known        (into [] (comp (filter (comp vectors first)) (take lookup-size)) candidates)
        suggestable? (fn [[word rank]] (and (or (<= rank suggestable-rank) (associated word))
                                          (or (associated word) (not (person? word)))
                                          (not (excluded word))))
        suggestable  (filterv suggestable? known)
        clues        (into (mapv first suggestable) (comp (remove suggestable?) (map first)) known)]
    (check-associations associations cards (into #{} clues))
    (when (seq missing)
      (throw (ex-info (str (count missing) " cards have no vector; add them to data/descriptions.edn")
                      {:missing missing})))
    (let [data (byte-array (* dims (+ (count rows) (count clues))))]
      (reduce (fn [offset row]
                (System/arraycopy (quantise row) 0 data offset dims)
                (+ offset dims))
              0
              (eduction cat [rows (eduction (map (comp unit vectors)) clues)]))
      {:data  data
       :vocab {:dims        dims
               :cards       (with-links (mapv (fn [card]
                                                (let [d (doubt vectors descriptions card)
                                                      r (rhymes (str/lower-case (:word card)))]
                                                  (cond-> card
                                                    d (assoc :doubt d)
                                                    r (assoc :rhymes r))))
                                              cards)
                                        (vectors/table data dims (/ (alength data) dims))
                                        (count suggestable)
                                        clues
                                        phrases
                                        associations)
               :clues       clues
               :traits      (read-traits "data/traits.edn" cards)
               :names       (into [] (keep-indexed (fn [i [word]] (when (person? word) i))) suggestable)
               :suggestable (count suggestable)}})))

(defn -main [& _]
  (let [{:keys [data vocab]} (build)
        dir (io/file "resources/public/data")]
    (.mkdirs dir)
    (with-open [out (io/output-stream (io/file dir "vectors.bin"))]
      (.write out ^bytes data))
    (spit (io/file dir "vocab.json") (json/write-str vocab))
    (letters/write! (io/file dir "letters.json"))
    (println (count (:cards vocab)) "cards," (count (:clues vocab)) "clue words,"
             (:suggestable vocab) "suggestable,"
             (transduce (map (comp count :phrases)) + (:cards vocab)) "phrases,"
             (-> (io/file dir "vectors.bin") .length (/ 1e6)) "MB")
    (shutdown-agents)))
