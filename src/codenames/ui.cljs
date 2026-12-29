(ns codenames.ui
  (:require [clojure.string :as str]
            [codenames.board :as board]))

(defn- team-colour
  "The colour class for a card, from its owner and the side being played."
  [{:keys [team mode]} owner]
  (case owner
    :mine     (if (#{:scenario :case} mode) "gold" (name team))
    :theirs   (if (= :red team) "blue" "red")
    (name owner)))

(defn- choice [label current action options]
  [:fieldset.choice
   [:legend label]
   [:div.options
    (for [[value text] options]
      [:button {:type         "button"
                :aria-pressed (str (= value current))
                :on           {:click [action value]}}
       text])]])

(defn- settings [{{:keys [mode role team cards] :as board} :board}]
  [:section#settings.settings {:aria-label "Game"}
   (choice "Game" mode :set-mode
           [[:team-v-team "Two teams"] [:team-v-assassin "Vs assassin"]
            [:scenario "Scenario"] [:case "Case"]])
   (when-not (#{:scenario :case} mode)
     (list
       (choice "You are" role :set-role [[:spymaster "Spymaster"] [:operative "Operative"]])
       (choice "Your team" team :set-team [[:red "Red"] [:blue "Blue"]])))
   [:label.size
    "Cards"
    [:select {:on {:change [:set-size :event/value]}}
     (for [size (keys board/layouts)]
       [:option {:value (str size) :selected (= size (count cards))} (str size)])]]])

(defn- game-summary [{:keys [mode team role]}]
  (case mode
    :scenario "Scenario"
    :case     "Case"
    (str (str/capitalize (name team)) " " (name role) (when (= :team-v-assassin mode) " vs assassin"))))

(defn- brushes [{:keys [mode team role] :as board}]
  (if (= :operative role)
    [[:revealed "Guessed"]]
    (into [[:mine (if (#{:scenario :case} mode) "Gold" (str/capitalize (name team)))]]
          (concat (when-not (#{:scenario :case} mode)
                    [[:theirs (str/capitalize (team-colour board :theirs))]])
                  [[:neutral "Bystander"] [:assassin "Assassin"] [:revealed "Guessed"]]))))

(defn- active-brush [{:keys [brush board]}]
  (or (some (fn [[value]] (when (= brush value) value)) (brushes board))
      (ffirst (brushes board))))

(defn- toolbar [{:keys [editing board] :as state}]
  [:div.toolbar
   [:div.options {:role "group" :aria-label "Edit"}
    (for [[value text] [[:words "Type words"]
                        [:colours (if (= :operative (:role board)) "Mark guessed" "Colour cards")]]]
      [:button {:type "button" :aria-pressed (str (= value editing)) :on {:click [:set-editing value]}} text])]
   (when (and (= :colours editing) (= :spymaster (:role board)))
     [:div.brushes {:role "group" :aria-label "Colour"}
      (for [[value text] (brushes board)]
        [:button {:type         "button"
                  :class        ["brush" (team-colour board value)]
                  :aria-pressed (str (= value (active-brush state)))
                  :on           {:click [:set-brush value]}}
         text])])])

(defn- intended [{:keys [selected result]}]
  (some #(when (= selected (:clue %)) (:intended %)) (:clues result)))

(defn- thread
  "The string joining the cards behind the selected clue, pinned near the top of each."
  [cards columns]
  (let [rows   (-> (count cards) (/ columns) Math/ceil)
        points (fn [indices]
                 (->> (mapv #(str (+ 0.5 (mod % columns)) "," (+ 0.12 (quot % columns))) indices)
                      (str/join " ")))]
    (fn [indices]
      [:svg.thread {:viewBox (str "0 0 " columns " " rows) :preserveAspectRatio "none" :aria-hidden "true"}
       [:polyline {:points (points (sort indices))}]])))

(defn- word-size
  "The largest text, as a percentage of the card's width, that keeps a word inside its card."
  [word one-line?]
  (let [letters (count word)
        longest (if one-line?
                  letters
                  (transduce (map count) max 1 (str/split word #"\s+")))]
    (min (cond
           one-line? 19
           (> letters 40) 9
           (> letters 28) 11
           (> letters 18) 12.5
           (> letters 13) 15
           (str/includes? word " ") 17
           :else 19)
         (/ 160 (max 1 longest)))))

(defn- card-view [{:keys [editing board screenshot] :as state} linked i {:keys [word owner revealed?]}]
  (let [brush (active-brush state)]
    [:div {:replicant/key i
           :style {:--size (str (word-size word (= :words editing)) "cqi")}
           :class ["card"
                   (team-colour board owner)
                   (when revealed? "revealed")
                   (when (contains? linked i) "linked")
                   (when (contains? (:unsure screenshot) i) "unsure")]}
     (if (= :words editing)
       [:input {:value        word
                :list         "known-words"
                :aria-label   (str "Card " (inc i))
                :autocomplete "off"
                :spellcheck   false
                :on           {:input [:set-word i :event/value]}}]
       [:button {:type       "button"
                 :aria-label (str (if (str/blank? word) (str "Card " (inc i)) word) ", "
                                  (team-colour board owner) (when revealed? ", guessed"))
                 :on         {:click [:tap-card i brush]}}
        [:span word]])]))

(defn- board-view [{:keys [board] :as state}]
  (let [cards   (:cards board)
        columns (board/layouts (count cards))
        linked  (intended state)]
    [:div {:class ["board" (str "columns-" columns) (when (> (count cards) 25) "large")]}
     (map-indexed (partial card-view state (set linked)) cards)
     (when (seq linked)
       ((thread cards columns) linked))]))

(def ^:private problem-text
  {:mode          "No opponent's score was visible, so this was read as a game against the assassin. Check the game type."
   :team          "Your team wasn't clear. Check it."
   :not-your-turn "It didn't look like your turn."
   :clue          "The clue wasn't found. Type it in."
   :clue-count    "The clue's number wasn't clear. Check it."})

(defn- screenshot-text [{:keys [error rows columns problems unsure]}]
  (case error
    nil            (->> (cond-> (into [] (keep problem-text) (sort problems))
                          (seq unsure) (conj (if (= 1 (count unsure))
                                               "Check the outlined word."
                                               "Check the outlined words.")))
                        (into ["Screenshot read."])
                        (str/join " "))
    :no-board      "No board was found in that picture. Use a full screenshot with all the cards showing."
    :odd-board     (str "Only part of a board was found (" columns " across, " rows
                        " down). Use a full screenshot with nothing covering the cards.")
    :not-a-picture "That file couldn't be opened as a picture. Use a PNG or JPEG."
    "The screenshot couldn't be read. Try again, or type the words in."))

(defn- screenshot-button [{:keys [status] {:keys [reading?]} :screenshot}]
  (let [waiting? (or reading? (not= :ready status))]
    [:label {:class ["read" (when waiting? "waiting")]}
     (if reading? "Reading…" "Read a screenshot")
     [:input {:type     "file"
              :accept   "image/*"
              :disabled waiting?
              :on       {:change [:read-screenshot]}}]]))

(defn- screenshot-status [{{:keys [reading? error problems] :as screenshot} :screenshot}]
  (if (and screenshot (not reading?) (or error problems))
    [:p.screenshot {:role "status"} (screenshot-text screenshot)]
    [:p.screenshot.tip {:role "status"} "You can also paste a picture or drop it on the page."]))

(defn- filling [{:keys [paste pastes status]}]
  [:div.filling
   [:details {:replicant/key [:paste pastes]}
    [:summary "Paste a list of words"]
    [:label {:for "paste"} "One word or phrase per line"]
    [:textarea#paste {:rows 5 :value (or paste "") :on {:input [:set-paste :event/value]}}]
    [:button {:type "button" :disabled (str/blank? paste) :on {:click [:use-paste]}} "Fill the board"]]
   [:button {:type "button" :disabled (not= :ready status) :on {:click [:deal]}} "Deal a practice board"]
   [:button {:type "button" :on {:click [:clear]}} "Clear the board"]])

(defn- word-at [board i]
  (get-in board [:cards i :word]))

(defn- clue-item [{:keys [board selected]} {:keys [clue about intended risk] n :count}]
  [:li {:replicant/key clue :class (when (= clue selected) "selected")}
   [:button.clue {:type "button" :aria-pressed (str (= clue selected)) :on {:click [:select clue]}}
    [:span.word clue] [:span.number n]
    (when about [:span.about about])
    [:span.links (str/join ", " (mapv (partial word-at board) intended))]
    (when risk
      [:span {:class ["risk" (team-colour board (get-in board [:cards (:card risk) :owner]))]}
       "Risk: " (word-at board (:card risk))])]
   [:button.hide {:type "button" :aria-label (str "Never suggest " clue) :on {:click [:hide-clue clue]}} "Hide"]])

(defn- missing-colours [{:keys [mode cards] :as board}]
  (let [owners (into #{} (map #(get-in cards [% :owner])) (board/in-play board))]
    (cond
      (empty? owners) "Type or paste the words on the board, then colour the cards."
      (not (owners :mine)) (str "Colour " (if (= :scenario mode) "the gold" "your team's") " cards to get clues."))))

(defn- clue-panel [{:keys [board boldness traits? hidden result] :as state}]
  [:section.answers
   [:h2 "Clues to give"]
   [:label.bold
    [:span "Cautious"]
    [:input {:type  "range" :min 0 :max 100 :value (Math/round (* 100 boldness)) :aria-label "How bold the clues should be"
             :on    {:input [:set-bold :event/value]}}]
    [:span "Bold"]]
   [:label.traits
    [:input {:type "checkbox" :checked (boolean traits?) :on {:change [:toggle-traits]}}]
    "Include clues like “places” or “plural”"]
   (if-let [hint (missing-colours board)]
     [:p.hint hint]
     (if (empty? (:clues result))
       (when result [:p.hint "Nothing is safe enough. Move the slider towards bold."])
       [:ol (map (partial clue-item state) (:clues result))]))
   (when (seq hidden)
     [:button {:type "button" :on {:click [:unhide-all]}}
      (str "Bring back " (count hidden) " hidden " (if (= 1 (count hidden)) "clue" "clues"))])])

(defn- guess-item [board {:keys [card share suggested?]}]
  [:li {:replicant/key card
        :class (when suggested? "suggested")
        :style {:--share (str (* 100 share) "%")}}
   [:span.word (word-at board card)]
   [:span.share (str (Math/round (* 100 share)) "%")]])

(defn- guess-panel [{:keys [board result]}]
  (let [{:keys [word] n :count} (:clue board)
        {:keys [guesses unknown-clue? about]} result]
    [:section.answers
     [:h2 "Words to guess"]
     [:div.given
      [:label "Clue" [:input {:value word :autocomplete "off" :spellcheck false :enterkeyhint "done" :on {:input [:set-clue :event/value]}}]]
      [:label "Number"
       [:select {:on {:change [:set-count :event/value]}}
        (for [option (conj (into [] (range 10)) :infinity)]
          [:option {:value (if (= :infinity option) "infinity" (str option)) :selected (= n option)}
           (if (= :infinity option) "Unlimited" (str option))])]]]
     (cond
       unknown-clue? [:p.hint "That clue isn't in the word list. Check the spelling, or try a similar word."]
       (seq guesses) (list
                       (when about
                         [:p.hint (str "Words that fit come first: " about ".")])
                       (when (= 0 n)
                         [:p.hint "Zero means none of your words fit, so these are ordered from least related."])
                       [:ol.guesses (map (partial guess-item board) guesses)])
       :else [:p.hint "Fill in the board, then type the clue you were given."])]))

(defn- status-line [{:keys [status reason result]}]
  (case status
    :loading [:p.status {:role "status"} "Loading the word data, about 11 MB the first time."]
    :failed  [:p.status {:role "alert"} (str "The word data didn't load (" reason "). Reload the page to try again.")]
    (when-let [unknown (seq (:unknown result))]
      [:p.status.ignored {:role "status"} (str "Not in the word list, so ignored: " (str/join ", " unknown) ".")])))

(defn page [{:keys [board words settings-open?] :as state}]
  [:main {:class (when settings-open? "settings-open")}
   [:header
    [:h1 "Codenames helper"]
    [:button {:type          "button"
              :class         ["game" (team-colour board :mine)]
              :aria-expanded (str (boolean settings-open?))
              :aria-controls "settings"
              :on            {:click [:toggle-settings]}}
     (game-summary board)]
    (screenshot-button state)]
   (settings state)
   [:div {:class ["table" (when (empty? (board/in-play board)) "empty")]}
    [:section.play {:aria-label "Board"}
     (screenshot-status state)
     (toolbar state)
     (board-view state)
     (filling state)]
    [:div.side
     (status-line state)
     (if (= :spymaster (:role board))
       (clue-panel state)
       (guess-panel state))]]
   [:datalist#known-words
    (for [word words] [:option {:value word}])]])
