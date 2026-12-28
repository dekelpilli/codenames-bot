(ns codenames.worker
  "Holds the word vectors and answers suggestion requests off the main thread."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [codenames.board :as board]
            [codenames.scoring :as scoring]
            [codenames.vectors :as vectors]
            [codenames.words :as words]))

(defonce ^:private model (atom nil))
(defonce ^:private strength-rows (atom {}))

(defn- reply! [message]
  (->> (pr-str message)
       (.postMessage js/self)))

(defn- index-by [f from xs]
  (into {} (map-indexed (fn [i x] [(f x) (+ from i)])) xs))

(defn- card-words [^js vocab]
  (mapv (fn [^js card] (.-word card)) (.-cards vocab)))

(defn- build-model [^js vocab buffer]
  (let [cards (card-words vocab)
        clues (.-clues vocab)]
    {:table       (vectors/table (js/Int8Array. buffer) (.-dims vocab) (+ (count cards) (.-length clues)))
     :clues       clues
     :clue-start  (count cards)
     :suggestable (.-suggestable vocab)
     :spreads     (into {} (map (fn [^js card] [(words/word-key (.-word card)) (vec (.-spread card))])) (.-cards vocab))
     :phrases     (into {} (map (fn [^js card] [(words/word-key (.-word card)) (into #{} (.-phrases card))])) (.-cards vocab))
     :rows        (merge (index-by identity (count cards) clues)
                         (index-by words/word-key 0 cards))
     :clue-rows   (index-by identity (count cards) clues)}))

(defn- fetch-ok [url]
  (-> (js/fetch url)
      (.then (fn [^js response]
               (if (.-ok response)
                 response
                 (throw (js/Error. (str url " returned " (.-status response)))))))))

(defn- load! []
  (-> (js/Promise.all #js [(-> (fetch-ok "/data/vocab.json") (.then (fn [^js response] (.json response))))
                           (-> (fetch-ok "/data/vectors.bin") (.then (fn [^js response] (.arrayBuffer response))))])
      (.then (fn [[vocab buffer]]
               (reset! model (build-model vocab buffer))
               (reply! {:type :ready :words (card-words vocab)})))
      (.catch #(reply! {:type :failed :reason (.-message %)}))))

(defn- strength-row!
  "How strongly each suggestable clue points at a card."
  [k]
  (or (@strength-rows k)
      (let [{:keys [table rows clue-start suggestable phrases]} @model
            row      (vectors/similarities table (rows k) clue-start suggestable)
            [mean deviation] (vectors/mean-and-deviation row)
            phrased? (phrases k #{})]
        (dotimes [i suggestable]
          (aset row i (scoring/strength (/ (- (aget row i) mean) deviation) (phrased? i))))
        (swap! strength-rows assoc k row)
        row)))

(defn- strength
  "How strongly any known clue points at a card."
  [clue-row k]
  (let [{:keys [table rows clue-start suggestable phrases spreads]} @model
        [mean deviation] (or (spreads k)
                             (-> (vectors/similarities table (rows k) clue-start suggestable)
                                 vectors/mean-and-deviation))
        similarity (vectors/similarity table clue-row (rows k))]
    (scoring/strength (/ (- similarity mean) deviation)
                      (contains? (phrases k) (- clue-row clue-start)))))

(defn- playable
  "Splits the cards in play into those the model knows, as [index key], and the unknown words."
  [{:keys [cards] :as state}]
  (let [{:keys [rows]} @model
        keyed (mapv (fn [i] [i (words/word-key (get-in cards [i :word]))]) (board/in-play state))]
    {:known   (filterv (comp rows second) keyed)
     :unknown (into [] (comp (remove (comp rows second)) (map #(get-in cards [(first %) :word]))) keyed)
     :keys    (mapv second keyed)}))

(defn- suggest-clues [{:keys [cards mode] :as state} {:keys [boldness hidden]}]
  (let [{:keys [clues suggestable]} @model
        {:keys [known unknown] visible :keys} (playable state)
        blocking (words/blocking-parts visible)
        card     (comp first known)]
    {:unknown unknown
     :clues   (->> (scoring/rank-clues
                     {:strengths  (mapv (comp strength-row! second) known)
                      :owners     (mapv #(get-in cards [(first %) :owner]) known)
                      :clue-count suggestable
                      :allowed?   (fn [i]
                                    (let [clue (aget clues i)]
                                      (and (not (contains? hidden clue))
                                           (words/clue-allowed? blocking clue))))
                      :variants?  #(words/variants? (aget clues %1) (aget clues %2))
                      :options    {:boldness  boldness
                                   :min-count (if (= :scenario mode) 2 1)}})
                   (mapv (fn [suggestion]
                           (-> (update suggestion :clue #(aget clues %))
                               (update :intended (partial mapv card))
                               (update :risk #(some-> % (update :card card)))))))}))

(defn- suggest-guesses [{:keys [clue] :as state}]
  (let [{:keys [rows clue-rows]} @model
        {:keys [known unknown]} (playable state)
        clue-key (words/word-key (:word clue))
        clue-row (or (clue-rows clue-key) (rows clue-key))]
    (cond
      (str/blank? clue-key) {:unknown unknown}
      (nil? clue-row)       {:unknown unknown :unknown-clue? true}
      :else                 {:unknown unknown
                             :guesses (-> (into {} (map (fn [[i k]] [i (strength clue-row k)])) known)
                                          (scoring/rank-guesses (board/picks-left state)))})))

(defn- handle! [{:keys [id state options]}]
  (let [started (js/performance.now)
        result  (if (= :spymaster (:role state))
                  (suggest-clues state options)
                  (suggest-guesses state))]
    (reply! (assoc result
              :type :suggestions
              :id id
              :elapsed (- (js/performance.now) started)))))

(defn init []
  (.addEventListener js/self "message" #(-> (.-data %) reader/read-string handle!))
  (load!))
