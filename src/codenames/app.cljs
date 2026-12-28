(ns codenames.app
  (:require [cljs.reader :as reader]
            [codenames.board :as board]
            [codenames.ui :as ui]
            [replicant.dom :as r]))

(def ^:private storage-key "codenames-helper")

(def ^:private initial
  {:board    (board/blank 25)
   :boldness 0.5
   :hidden   #{}
   :editing  :words
   :brush    :mine
   :status   :loading})

(defonce ^:private state (atom initial))
(defonce ^:private worker (atom nil))
(defonce ^:private request-id (atom 0))
(defonce ^:private pending (atom nil))

(defn- save! [s]
  (->> (select-keys s [:board :boldness :hidden :editing :brush])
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
              (let [{:keys [board boldness hidden]} @state]
                (->> {:id      (swap! request-id inc)
                      :state   board
                      :options {:boldness boldness :hidden hidden}}
                     pr-str
                     (.postMessage @worker))))
            80)))

(defn- receive! [{:keys [type id] :as message}]
  (case type
    :ready       (do (swap! state assoc :status :ready :words (:words message))
                     (request!))
    :failed      (swap! state assoc :status :failed :reason (:reason message))
    :suggestions (when (= id @request-id)
                   (swap! state assoc :result message :selected nil))))

(defn- update-board [s f & args]
  (update s :board #(apply f % args)))

(defn- transition [s [action a b]]
  (case action
    :set-word    (update-board s board/set-word a b)
    :tap-card    (update-board s board/paint a b)
    :set-mode    (cond-> (assoc-in s [:board :mode] a)
                   (= :scenario a) (assoc-in [:board :role] :spymaster)
                   (= :case a) (assoc-in [:board :role] :operative))
    :set-role    (assoc-in s [:board :role] a)
    :set-team    (update-board s board/set-team a)
    :set-size    (update-board s board/resize (parse-long a))
    :set-editing (assoc s :editing a)
    :set-brush   (assoc s :brush a)
    :set-clue    (assoc-in s [:board :clue :word] a)
    :set-count   (assoc-in s [:board :clue :count] (if (= "infinity" a) :infinity (parse-long a)))
    :set-bold    (assoc s :boldness (/ (parse-long a) 100))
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

(def ^:private view-only #{:set-editing :set-brush :select :set-paste})

(defn- dispatch! [{:replicant/keys [dom-event]} [action & args]]
  (let [value #(some-> dom-event .-target .-value)
        args  (mapv #(if (= :event/value %) (value) %) args)]
    (swap! state transition (into [action] args))
    (save! @state)
    (when-not (view-only action)
      (request!))))

(defn- render! [s]
  (r/render (js/document.getElementById "app") (ui/page s)))

(defn ^:dev/after-load refresh []
  (render! @state))

(defn init []
  (r/set-dispatch! dispatch!)
  (some->> (restore) (reset! state))
  (add-watch state ::render (fn [_ _ _ s] (render! s)))
  (render! @state)
  (reset! worker (doto (js/Worker. "/js/worker.js")
                   (.addEventListener "message" #(-> (.-data %) reader/read-string receive!)))))
