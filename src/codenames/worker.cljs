(ns codenames.worker
  "Holds the word vectors and answers suggestion requests off the main thread."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [codenames.board :as board]
            [codenames.scoring :as scoring]
            [codenames.traits :as traits]
            [codenames.vectors :as vectors]
            [codenames.vision.screen :as screen]
            [codenames.words :as words]))

(defonce ^:private model (atom nil))
(defonce ^:private strength-rows (atom {}))
(defonce ^:private alphabets (atom nil))

(defn- reply! [message]
  (->> (pr-str message)
       (.postMessage js/self)))

(defn- index-by [f from xs]
  (into {} (map-indexed (fn [i x] [(f x) (+ from i)])) xs))

(defn- card-words [^js vocab]
  (mapv (fn [^js card] (.-word card)) (.-cards vocab)))

(defn- read-traits [^js vocab keys]
  (let [card-keys (fn [indices] (into #{} (map keys) indices))]
    (mapv (fn [^js trait]
            {:id    (.-id trait)
             :clue  (aget (.-clues trait) 0)
             :clues (into #{} (.-clues trait))
             :about (.-about trait)
             :yes   (card-keys (.-yes trait))
             :maybe (card-keys (.-maybe trait))})
          (.-traits vocab))))

(defn- build-model [^js vocab buffer]
  (let [cards (card-words vocab)
        clues (.-clues vocab)]
    {:card-words  cards
     :table       (vectors/table (js/Int8Array. buffer) (.-dims vocab) (+ (count cards) (.-length clues)))
     :clues       clues
     :clue-start  (count cards)
     :names       (into #{} (.-names vocab))
     :suggestable (.-suggestable vocab)
     :spreads     (into {} (map (fn [^js card] [(words/word-key (.-word card)) (vec (.-spread card))])) (.-cards vocab))
     :phrases     (into {} (map (fn [^js card] [(words/word-key (.-word card)) (into #{} (.-phrases card))])) (.-cards vocab))
     :doubts      (into {} (keep (fn [^js card] (when-let [doubt (.-doubt card)] [(words/word-key (.-word card)) doubt]))) (.-cards vocab))
     :associated  (into {} (map (fn [^js card] [(words/word-key (.-word card)) (into #{} (.-associated card))])) (.-cards vocab))
     :traits      (read-traits vocab (mapv words/word-key cards))
     :rhymes      (into {} (keep (fn [^js card] (when-let [rhymes (.-rhymes card)] [(words/word-key (.-word card)) (mapv vec rhymes)]))) (.-cards vocab))
     :rows        (merge (index-by identity (count cards) clues)
                         (index-by words/word-key 0 cards))
     :clue-rows   (index-by identity (count cards) clues)}))

(defn- fetch-ok [url]
  (-> (js/fetch url)
      (.then (fn [^js response]
               (if (.-ok response)
                 response
                 (throw (js/Error. (str url " returned " (.-status response)))))))))

(defn- alphabet [^js letters]
  (mapv (fn [^js letter]
          (-> (js->clj letter :keywordize-keys true)
              (assoc :picture (js/Float64Array. (.-picture letter)))))
        letters))

(defn- load-alphabets!
  "Fetches the pictures of the app's letters the first time a screenshot needs them."
  []
  (if-let [loaded @alphabets]
    (js/Promise.resolve loaded)
    (-> (fetch-ok "/data/letters.json")
        (.then (fn [^js response] (.json response)))
        (.then (fn [^js letters]
                 (reset! alphabets {:cards    (alphabet (.-cards letters))
                                    :headings (alphabet (.-headings letters))}))))))

(defn- decode [file]
  (-> (js/createImageBitmap file)
      (.then (fn [^js bitmap]
               (let [width   (.-width bitmap)
                     height  (.-height bitmap)
                     context (-> (js/OffscreenCanvas. width height)
                                 (.getContext "2d" #js {:willReadFrequently true}))]
                 (.drawImage context bitmap 0 0)
                 (.close bitmap)
                 {:width  width
                  :height height
                  :pixels (js/Int32Array. (.. context (getImageData 0 0 width height) -data -buffer))})))
      (.catch #(throw (ex-info "Not a picture" {:error :not-a-picture})))))

(defn- read-screenshot! [id file]
  (-> (js/Promise.all #js [(load-alphabets!) (decode file)])
      (.then (fn [[letters image]]
               (->> (screen/read-screen image letters (screen/lexicon (:card-words @model)))
                    (merge {:type :screenshot :id id})
                    reply!)))
      (.catch (fn [error]
                (when-not (ex-data error)
                  (js/console.error error))
                (reply! {:type :screenshot :id id :error (:error (ex-data error) :failed)})))))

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
      (let [{:keys [table rows clue-start suggestable phrases associated]} @model
            row      (vectors/similarities table (rows k) clue-start suggestable)
            [mean deviation] (vectors/mean-and-deviation row)
            phrased? (phrases k #{})
            linked?  (associated k #{})]
        (dotimes [i suggestable]
          (aset row i (scoring/strength (/ (- (aget row i) mean) deviation) (phrased? i) (linked? i))))
        (swap! strength-rows assoc k row)
        row)))

(defn- own-strength-row!
  "How strongly each suggestable clue can be relied on to point at an own card."
  [k]
  (let [{:keys [doubts phrases associated]} @model]
    (if-let [doubt (doubts k)]
      (or (@strength-rows [:own k])
          (let [row (scoring/doubtful (strength-row! k) doubt (into (phrases k #{}) (associated k)))]
            (swap! strength-rows assoc [:own k] row)
            row))
      (strength-row! k))))

(defn- strength
  "How strongly any known clue points at a card."
  [clue-row k]
  (let [{:keys [table rows clue-start suggestable phrases associated spreads]} @model
        [mean deviation] (or (spreads k)
                             (-> (vectors/similarities table (rows k) clue-start suggestable)
                                 vectors/mean-and-deviation))
        similarity (vectors/similarity table clue-row (rows k))]
    (scoring/strength (/ (- similarity mean) deviation)
                      (contains? (phrases k) (- clue-row clue-start))
                      (contains? (associated k) (- clue-row clue-start)))))

(defn- playable
  "Splits the cards in play into those the model knows, as [index key], and the unknown words."
  [{:keys [cards] :as state}]
  (let [{:keys [rows]} @model
        keyed (mapv (fn [i] [i (words/word-key (get-in cards [i :word]))]) (board/in-play state))]
    {:known   (filterv (comp rows second) keyed)
     :unknown (into [] (comp (remove (comp rows second)) (map #(get-in cards [(first %) :word]))) keyed)
     :keys    (mapv second keyed)}))

(defn- trait-strength
  "How strongly a clue points at a card when it names a trait."
  [trait clue-row k]
  (scoring/trait-strength (traits/fit trait k) (if clue-row (strength clue-row k) 0.0)))

(defn- trait-clues
  "What the scorer needs to know about clues that name a trait."
  [traits known owners allowed?]
  (let [{:keys [clue-rows]} @model
        avoid (into [] (keep-indexed (fn [i owner] (when (= :assassin owner) (second (nth known i))))) owners)]
    {:count     (count traits)
     :strengths (mapv (fn [[_ k]]
                        (->> (mapv (fn [{:keys [clue] :as trait}] (trait-strength trait (clue-rows clue) k)) traits)
                             double-array))
                      known)
     :allowed?  (fn [i]
                  (let [trait (nth traits i)]
                    (and (allowed? (:clue trait))
                         (not-any? #(= :yes (traits/fit trait %)) avoid))))}))

(defn- suggest-clues [{:keys [cards mode] :as state} {:keys [boldness hidden]}]
  (let [{:keys [table clues clue-start suggestable names associated rhymes]} @model
        {:keys [known unknown] visible :keys} (playable state)
        blocking (words/blocking-parts visible)
        fitting  (into #{} (mapcat (comp associated second)) known)
        linked   (into #{}
                       (comp (filter #(= :mine (get-in cards [(first %) :owner])))
                             (mapcat (comp associated second)))
                       known)
        card     (comp first known)
        owners   (mapv #(get-in cards [(first %) :owner]) known)
        traits   (traits/on-board (:traits @model) rhymes (mapv second known))
        trait    (fn [i] (when (>= i suggestable) (nth traits (- i suggestable))))
        word     (fn [i] (or (:clue (trait i)) (aget clues i)))
        allowed? (fn [clue]
                   (and (not (contains? hidden clue))
                        (words/clue-allowed? blocking clue)))]
    {:unknown unknown
     :clues   (->> (scoring/rank-clues
                     {:strengths  (mapv (fn [[i k]]
                                          (if (= :mine (get-in cards [i :owner]))
                                            (own-strength-row! k)
                                            (strength-row! k)))
                                        known)
                      :owners     owners
                      :clue-count suggestable
                      :allowed?   (fn [i]
                                    (and (or (not (names i)) (fitting i))
                                         (allowed? (aget clues i))))
                      :linked?    linked
                      :variants?  #(words/variants? (word %1) (word %2))
                      :similarity (fn [a b]
                                     (let [trait-a (trait a)
                                           trait-b (trait b)]
                                       (cond
                                         (and trait-a trait-b) (traits/overlap (mapv second known) trait-a trait-b)
                                         (or trait-a trait-b)  0.0
                                         :else                 (vectors/similarity table (+ clue-start a) (+ clue-start b)))))
                      :traits     (trait-clues traits known owners allowed?)
                      :options    {:boldness  boldness
                                   :min-count (if (= :scenario mode) 2 1)}})
                   (mapv (fn [suggestion]
                           (-> (assoc suggestion :about (:about (trait (:clue suggestion))))
                               (update :clue word)
                               (update :intended (partial mapv card))
                               (update :risk #(some-> % (update :card card)))))))}))

(defn- suggest-guesses [{:keys [clue] :as state}]
  (let [{:keys [rows clue-rows rhymes]} @model
        {:keys [known unknown]} (playable state)
        clue-key (words/word-key (:word clue))
        clue-row (or (clue-rows clue-key) (rows clue-key))
        trait    (-> (traits/on-board (:traits @model) rhymes (mapv second known))
                     (traits/for-clue clue-key))]
    (cond
      (str/blank? clue-key) {:unknown unknown}
      (not (or trait clue-row)) {:unknown unknown :unknown-clue? true}
      :else                 {:unknown unknown
                             :about   (:about trait)
                             :guesses (-> (into {}
                                                (map (fn [[i k]]
                                                       [i (if trait
                                                            (trait-strength trait clue-row k)
                                                            (strength clue-row k))]))
                                                known)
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

(defn- receive! [^js event]
  (let [data (.-data event)]
    (if (string? data)
      (handle! (reader/read-string data))
      (read-screenshot! (.-id ^js data) (.-file ^js data)))))

(defn init []
  (.addEventListener js/self "message" receive!)
  (load!))
