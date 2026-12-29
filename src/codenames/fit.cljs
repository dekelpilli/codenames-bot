(ns codenames.fit
  "Sizes the words on the board to fit their cards.")

(def ^:private largest-pixels 25.6)
(def ^:private largest-share
  "The largest text, as a share of the width of the space for the word."
  0.21)
(def ^:private steps-per-pixel 4)

(defn- set-size! [^js element steps]
  (set! (.. element -style -fontSize) (str (/ steps steps-per-pixel) "px")))

(def ^:private usable-width
  "The share of the strip's width inside its padding."
  0.94)

(defn- fits? [^js element]
  (let [strip (.getBoundingClientRect element)
        text  (-> (doto (js/document.createRange)
                    (.selectNodeContents element))
                  .getBoundingClientRect)]
    (and (<= (.-width text) (+ 0.1 (* usable-width (.-width strip))))
         (or (zero? (.-height text))
             (<= (.-top strip) (.-top text) (.-bottom text) (.-bottom strip))))))

(defn- narrow
  "One step of a binary search for the largest size that fits. Writes every size before measuring
  any, so the page is laid out once per step."
  [searches]
  (let [halfway (mapv (fn [{:keys [low high] :as search}]
                        (assoc search :middle (quot (+ low high 1) 2)))
                      searches)]
    (run! #(set-size! (:element %) (:middle %)) halfway)
    (mapv (fn [{:keys [element middle] :as search}]
            (if (fits? element)
              (assoc search :low middle)
              (assoc search :high (dec middle))))
          halfway)))

(defn- measure [^js element]
  {:element element
   :width   (.-clientWidth element)
   :fitted  (str (.-clientWidth element) "x" (.-clientHeight element) " " (.-textContent element))})

(defn fit-words!
  "Gives each word the largest text that fits its card. Skips words already fitted, unless `again?`."
  [again?]
  (let [changed (into []
                      (comp (map measure)
                            (filter (fn [{:keys [element width fitted]}]
                                      (and (pos? width)
                                           (or again? (not= fitted (.-fitted ^js element)))))))
                      (array-seq (js/document.querySelectorAll ".card span")))]
    (loop [searches (mapv (fn [{:keys [width] :as word}]
                            (assoc word
                              :low 1
                              :high (-> (min largest-pixels (* largest-share width))
                                        (* steps-per-pixel)
                                        long
                                        (max 1))))
                          changed)]
      (if (some #(< (:low %) (:high %)) searches)
        (recur (narrow searches))
        (run! (fn [{:keys [element low fitted]}]
                (set-size! element low)
                (set! (.-fitted ^js element) fitted))
              searches)))))
