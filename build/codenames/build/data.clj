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
   "blocked.txt"
   {:url    "https://raw.githubusercontent.com/LDNOOBW/List-of-Dirty-Naughty-Obscene-and-Otherwise-Bad-Words/4638b970cb8d9d82789564fcba1f4a1eb508ff1a/en"
    :sha256 "af851ecef1d5f212caba17339b12ac39cc2fef7d78c74876f67237644fcee8bd"}})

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

(defn- card-vector [vectors frequency descriptions word]
  (let [k (words/word-key word)]
    (if-let [description (descriptions word)]
      (combine vectors frequency (str/split description #" "))
      (or (some-> (vectors k) unit)
          (some-> (vectors (str/replace k #"^the_" "")) unit)
          (combine vectors frequency (words/parts k))))))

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
  indices of clues it forms a phrase with."
  [cards table suggestable clues phrases]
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
                                   vec)))))
         (into []))))

(defn build []
  (let [spoken       (read-counts (cached-source "en_50k.txt") #" ")
        web-ranks    (into {} (read-counts "data/web-ranks.txt" #" "))
        spoken-total (transduce (map second) + spoken)
        frequency    (into {} (map (fn [[word n]] [word (/ (double n) spoken-total)])) spoken)
        excluded     (into #{} (map str/trim) (concat (read-lines (cached-source "blocked.txt"))
                                                      (read-lines "data/stopwords.txt")
                                                      (read-lines "data/excluded-clues.txt")))
        descriptions (-> (slurp "data/descriptions.edn") edn/read-string)
        cards        (read-cards)
        card-keys    (into #{} (map (comp words/word-key :word)) cards)
        candidates   (ranked-clues spoken web-ranks)
        wanted       (-> (into card-keys (map first) candidates)
                         (into (map #(str/replace % #"^the_" "")) card-keys)
                         (into (mapcat words/parts) card-keys)
                         (into (mapcat #(str/split % #" ")) (vals descriptions)))
        {:keys [vectors phrases]} (read-vectors (cached-source "numberbatch-en-19.08.txt.gz")
                                                wanted
                                                card-keys
                                                (into #{} (map first) candidates))
        rows         (mapv #(card-vector vectors frequency descriptions (:word %)) cards)
        missing      (into [] (keep-indexed #(when-not %2 (:word (nth cards %1)))) rows)
        known        (into [] (comp (filter (comp vectors first)) (take lookup-size)) candidates)
        suggestable? (fn [[word rank]] (and (<= rank suggestable-rank) (not (excluded word))))
        suggestable  (filterv suggestable? known)
        clues        (into (mapv first suggestable) (comp (remove suggestable?) (map first)) known)]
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
               :cards       (with-links cards
                                        (vectors/table data dims (/ (alength data) dims))
                                        (count suggestable)
                                        clues
                                        phrases)
               :clues       clues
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
