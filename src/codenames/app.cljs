(ns codenames.app
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [codenames.board :as board]
            [codenames.fit :as fit]
            [codenames.ui :as ui]
            [replicant.dom :as r]))

(def ^:private storage-key "codenames-helper")

(def ^:private initial
  {:board    (board/blank 25)
   :boldness 0.5
   :traits?  true
   :hidden   #{}
   :editing  :words
   :brush    :mine
   :status   :loading})

(defonce ^:private state (atom initial))
(defonce ^:private worker (atom nil))
(defonce ^:private request-id (atom 0))
(defonce ^:private pending (atom nil))
(defonce ^:private screenshot-id (atom 0))

(defn- save! [s]
  (->> (select-keys s [:board :boldness :traits? :hidden :editing :brush])
       pr-str
       (.setItem js/localStorage storage-key)))

(defn- restore []
  (try
    (some->> (.getItem js/localStorage storage-key)
             reader/read-string
             (merge initial))
    (catch :default _ nil)))

(defn- request! []
  (js/clearTimeout @pending)
  (reset! pending
          (js/setTimeout
            (fn []
              (let [{:keys [board boldness traits? hidden]} @state]
                (->> {:id      (swap! request-id inc)
                      :state   board
                      :options {:boldness boldness :traits? traits? :hidden hidden}}
                     pr-str
                     (.postMessage @worker))))
            80)))

(defn- use-screenshot! [{:keys [board unsure problems] :as message}]
  (swap! state
         (fn [s]
           (cond-> (assoc s :screenshot (-> (select-keys message [:error :rows :columns])
                                            (assoc :problems problems :unsure unsure)))
             board (assoc :board board
                          :selected nil
                          :result nil
                          :editing (if (seq unsure) :words :colours)))))
  (js/window.scrollTo 0 0)
  (when board
    (save! @state)
    (request!)))

(defn- read-screenshot! [file]
  (when (and file (= :ready (:status @state)))
    (swap! state assoc :screenshot {:reading? true})
    (.postMessage @worker #js {:id (swap! screenshot-id inc) :file file})))

(defn- picture
  "The first picture in a paste or drop."
  [^js transfer]
  (some->> (some-> transfer .-files array-seq)
           (some #(when (str/starts-with? (.-type ^js %) "image/") %))))

(defn- listen-for-pictures! []
  (doto js/document
    (.addEventListener "paste" (fn [^js event]
                                 (when-let [file (picture (.-clipboardData event))]
                                   (.preventDefault event)
                                   (read-screenshot! file))))
    (.addEventListener "dragover" (fn [^js event]
                                    (when (some #{"Files"} (.. event -dataTransfer -types))
                                      (.preventDefault event))))
    (.addEventListener "drop" (fn [^js event]
                                (when (some #{"Files"} (.. event -dataTransfer -types))
                                  (.preventDefault event)
                                  (read-screenshot! (picture (.-dataTransfer event))))))))

(defn- receive! [{:keys [type id] :as message}]
  (case type
    :ready       (do (swap! state assoc :status :ready :words (:words message))
                     (request!))
    :failed      (swap! state assoc :status :failed :reason (:reason message))
    :suggestions (when (= id @request-id)
                   (swap! state assoc :result message :selected nil))
    :screenshot  (when (= id @screenshot-id)
                   (use-screenshot! message))))

(defn- update-board [s f & args]
  (update s :board #(apply f % args)))

(defn- transition [s [action a b]]
  (case action
    :set-word    (-> (update-board s board/set-word a b)
                     (update-in [:screenshot :unsure] disj a))
    :tap-card    (update-board s board/paint a b)
    :set-mode    (cond-> (assoc-in s [:board :mode] a)
                   (= :scenario a) (assoc-in [:board :role] :spymaster)
                   (= :case a) (assoc-in [:board :role] :operative))
    :set-role    (assoc-in s [:board :role] a)
    :set-team    (update-board s board/set-team a)
    :set-size    (update-board s board/resize (parse-long a))
    :set-editing (assoc s :editing a)
    :toggle-settings (update s :settings-open? not)
    :set-brush   (assoc s :brush a)
    :set-clue    (assoc-in s [:board :clue :word] a)
    :set-count   (assoc-in s [:board :clue :count] (if (= "infinity" a) :infinity (parse-long a)))
    :set-bold    (assoc s :boldness (/ (parse-long a) 100))
    :toggle-traits (update s :traits? not)
    :hide-clue   (update s :hidden conj a)
    :unhide-all  (assoc s :hidden #{})
    :select      (assoc s :selected (when-not (= a (:selected s)) a))
    :set-paste   (assoc s :paste a)
    :use-paste   (-> (update-board s board/fill (board/parse-words (:paste s)))
                     (assoc :paste "" :editing :colours)
                     (update :pastes inc))
    :deal        (-> (update-board s board/deal (into [] (take 800) (:words s)))
                     (assoc :editing :colours))
    :clear       (update-board s #(board/fill % (repeat (count (:cards %)) "")))))

(def ^:private view-only #{:toggle-settings :set-editing :set-brush :select :set-paste})

(def ^:private new-board #{:use-paste :deal :clear :set-size})

(defn- change! [[action :as event]]
  (swap! state (fn [s]
                 (cond-> (transition s event)
                   (new-board action) (dissoc :screenshot))))
  (save! @state)
  (when-not (view-only action)
    (request!)))

(defn- dispatch! [{:replicant/keys [dom-event]} [action & args]]
  (let [target (some-> dom-event .-target)]
    (if (= :read-screenshot action)
      (do (read-screenshot! (aget (.-files target) 0))
          (set! (.-value target) ""))
      (let [caret (when (= :set-word action) (.-selectionStart target))]
        (->> (mapv #(if (= :event/value %) (.-value target) %) args)
             (into [action])
             change!)
        ;; Capitalising the word moves the caret to the end.
        (when caret
          (.setSelectionRange target caret caret))))))

(defn- render! [s]
  (r/render (js/document.getElementById "app") (ui/page s))
  (fit/fit-words! false))

(defn- keep-words-fitted! []
  (-> (js/ResizeObserver. #(fit/fit-words! false))
      (.observe (js/document.getElementById "app")))
  (.addEventListener js/document.fonts "loadingdone" #(fit/fit-words! true)))

(defn ^:dev/after-load refresh []
  (render! @state))

(defn init []
  (r/set-dispatch! dispatch!)
  (some->> (restore) (reset! state))
  (add-watch state ::render (fn [_ _ _ s] (render! s)))
  (render! @state)
  (keep-words-fitted!)
  (listen-for-pictures!)
  (reset! worker (doto (js/Worker. "/js/worker.js")
                   (.addEventListener "message" #(-> (.-data %) reader/read-string receive!)))))
