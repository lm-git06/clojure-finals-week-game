(ns adventure.core
  (:require [clojure.string :as str]
            [clojure.core.match :refer [match]]))

;; # Adventure
;;
;; A starting point for the adventure project.  This runs as-is: you can walk
;; between the two rooms and quit.  Everything else is up to you.
;; See adventure.md for the requirements.
;; Finals Week Adventure
;; Pass every final in room ECE 1002 to win. Fail three classes or fail the 2.25 rule and you lose. 

;; # The world

(def init-rooms
  {:apartment {:desc "Your roommate is on the couch. He has been playing GTA VI for the past 48 hours."
           :title "in the apartment"
           :dir {:south :385-lab}
           :contents #{}
               :assignment "gen ed essay due at midnight... you can write it yourself or let Claude take the wheel"}
   :385-lab {:desc "The faint glow of countless monitors stings your eyes"
             :title "in the lab"
             :dir {:north :apartment :east :ECE-1002 :south :grainger}
             :contents #{}
             :assignment "final 385 demo"}
  :ECE-1002 {:desc "Put your notes away... It's time to take a final! Choose: 210, 225, 285, 310, 374, 408... Type \"take final 225\" to choose one"
             :title "in room 1002"
             :dir {:west :385-lab :east :ECE-1015}
             :contents #{}}
  :ECE-1015 {:desc "A review session has been going for the past 3 hours. You understand none of it..."
             :title "in ECE 1015"
             :dir {:west :ECE-1002 :south :ECE-1013}
             :contents #{}
             :assignment "Surprise! pop quiz"}
  :ECE-1013 {:desc "A small classroom, an unfinished proof to the Riemann Hypothesis is left on a chalkboard"
             :title "in ECE 1013"
             :dir {:north :ECE-1015}
             :contents #{}
             :assignment "a problem set is due at 11:59"}
  :grainger {:desc "Every seat in Grainger Library is packed. There is a vending machine full of energy drinks by the stairs (you can buy them with 'buy energy drink')."
             :title "in Grainger"
             :dir {:north :385-lab :east :siebel :south :chem-annex}
             :contents #{}
             :assignment "Your 385 lab report is due tonight, you haven't started"}
  :siebel {:desc "After braving the horrors of ECEB Siebel is full of sunshine and rainbows. A cheat sheet sits on a table (take it with 'take cheat sheet')."
           :title "in Siebel"
           :dir {:west :grainger}
           :contents #{:cheat-sheet}
           :assignment "Forget the autograder, your MP doesn't even compile"}
  :chem-annex {:desc "The windows in the Chem Annex give the perfect lighting to watch your exam scores drop"
               :title "in the Chem Annex"
               :dir {:north :grainger :east :DCL-CBTF}
               :contents #{}
               :assignment "programming quiz"}
  :DCL-CBTF {:desc "The CBTF in DCL. Every time you touch the keyboard it sticks to your hand"
              :title "in the DCL CBTF"
              :dir {:west :chem-annex}
              :contents #{}
              :assignment "You should have saved your CBTF quiz drop..."}})


(def init-items
  {:ta {:desc "Watch out for your TA. If he catches you cheating you'll get FAIRed!"
             :name "PY, your 385 TA"}
   :energy-drink {:desc "An ice cold Monster solves every problem - Worth 1 to 3 hours of sleep" 
                  :name "an energy drink"} 
   :cheat-sheet {:desc "You are allowed 1 sheet (two-sided) of handwritten notes (no printed notes) on 8.5x11 paper. No calculator allowed." 
                 :name "a cheat sheet"} 
   :used-cheat-sheet {:desc "Your cheat sheet, covered in coffee stains and tears. It has already done its job" 
                      :name "a used cheat sheet"}})

(def init-adventurer
  {:location :apartment
   :inventory #{}
   :tick 0
   :seen #{}
   :gpa 4.0
   :sleep 5;hours of sleep
   :fails 0;classes failed
   :passed #{}
   :assignments-done #{}
   })

(def init-state
  {:rooms init-rooms
   :items init-items
   :adventurer init-adventurer})
(def finals #{:210 :225 :285 :310 :374 :408})

(defn reason-for-lose
  "Return why the player has lost or nil if they are still playing"
  [{:keys [adventurer]}]
  (cond
    (>= (:fails adventurer) 3) "You failed three courses"
    (< (:gpa adventurer) 2.25) "You failed the 2.25 eligibility rule"))
(defn won?
  "True once every final has been passed"
  [state]
  (= finals (get-in state [:adventurer :passed])))
;; # Parsing

(defn canonicalize
  "Turn an input line into a vector of keywords.
  \"Go North!\" => [:go :north]"
  [input]
  (->> (str/split (str/lower-case input) #"[^a-z0-9]+")
       (remove str/blank?)
       (mapv keyword)))
(defn words->item
  "turn the words of an item name into its key :cheat :sheet -> cheat sheet"
  [words]
  (keyword (str/join "-" (map name words))))

;; helper functions
(defn has?
  "true if the player is carrying item"
  [state item]
  (contains? (get-in state [:adventurer :inventory]) item))

(defn here
  "room the player is in"
  [state]
  (get-in state [:rooms (get-in state [:adventurer :location])]))

(defn assignment-due?
  "true if current room has an assignment the player hasn't finished"
  [state]
  (let [location (get-in state [:adventurer :location])]
    (and (:assignment (here state))
         (not (contains? (get-in state [:adventurer :assignments-done]) location)))))

(defn item-names
  "list of the items in a set"
  [state items]
  (str/join ", " (map #(get-in state [:items % :name]) items)))

;; # Actions
;;
;; Unlike the interaction MP, these actions print their output directly and
;; return only the new state.

(defn status
  "Say where the adventurer is.  Give the long description on the first visit."
  [state]
  (let [location (get-in state [:adventurer :location])
        room (here state)]
    (print (str "You are " (:title room) ""))
    (when-not (contains? (get-in state [:adventurer :seen]) location)
      (print (str " " (:desc room))))
    (println)
    (when (assignment-due? state)
      (println (str "" (:assignment room) " (\"do assignment\" or \"cheat\")")))
    (update-in state [:adventurer :seen] conj location)))

(defn go
  "Move in direction dir, if there is an exit that way and no assignment is due."
  [state dir]
  (let [location (get-in state [:adventurer :location])
        dest (get-in state [:rooms location :dir dir])]
    (cond
      (nil? dest)
      (do (println "You can't go that way.") state)

      (assignment-due? state)
      (do (println "You can't leave until you finish the assignment here.") state)

      :else
      (assoc-in state [:adventurer :location] dest))))

(defn look
  "print the description of the room and its contents"
  [state]
  (let [room (here state)]
    (println (:desc room))
    (when (seq (:contents room))
      (println (str "ou see " (item-names state (:contents room)) "")))
    state))

(defn meet-ta
  "place the TA in the inventory the first time the player enters 385 lab"
  [state]
  (if (and (= :385-lab (get-in state [:adventurer :location]))
           (not (get-in state [:adventurer :met-ta])))
    (do (println "PY, your 385 TA, starts following you.")
        (-> state
            (assoc-in [:adventurer :met-ta] true)
            (update-in [:adventurer :inventory] conj :ta)))
    state))

(defn inventory
  "list what the player is carrying"
  [state]
  (let [inv (get-in state [:adventurer :inventory])]
    (if (empty? inv)
      (println "Empty backpack")
      (println (str "you are carrying: " (item-names state inv) ""))))
  state)

(defn stats
  "print GPA, sleep, fails and finals passed"
  [state]
  (let [{:keys [gpa sleep fails passed]} (:adventurer state)]
    (println (format "GPA: %.1f   Sleep: %d hours   Fails: %d   Finals passed: %d of %d"
                     gpa sleep fails (count passed) (count finals))))
  state)

(defn examine
  "describe an item the player is carrying or can see"
  [state item]
  (let [location (get-in state [:adventurer :location])]
    (if (or (has? state item)
            (contains? (get-in state [:rooms location :contents]) item))
      (println (get-in state [:items item :desc]))
      (println "You don't see that here")))
  state)

(defn take-item
  "pick up an item"
  [state item]
  (let [location (get-in state [:adventurer :location])]
    (if (contains? (get-in state [:rooms location :contents]) item)
      (do (println (str "you take " (get-in state [:items item :name]) ""))
          (-> state
              (update-in [:rooms location :contents] disj item)
              (update-in [:adventurer :inventory] conj item)))
      (do (println "that item isn't here") state))))

(defn drop-item
  "leave an item in the room, dropping the TA is how you lose them"
  [state item]
  (let [location (get-in state [:adventurer :location])]
    (if (has? state item)
      (do (println (str "you leave " (get-in state [:items item :name]) " behind"))
          (-> state
              (update-in [:adventurer :inventory] disj item)
              (update-in [:rooms location :contents] conj item)))
      (do (println "you don't have that item") state))))

(defn buy-drink
  "spend 0.1 GPA to put an energy drink in the inventory... only at Grainger basement"
  [state]
  (cond
    (not= :grainger (get-in state [:adventurer :location]))
    (do (println "you can only buy energy drinks at Grainger basement") state)

    (has? state :energy-drink)
    (do (println "you already have an energy drink") state)

    :else
    (do (println "you trade 0.1 GPA for an energy drink, enjoy")
        (-> state
            (update-in [:adventurer :gpa] - 0.1)
            (update-in [:adventurer :inventory] conj :energy-drink)))))

(defn energy-drink
  "use an energy drink for 1 to 3 hours of sleep"
  [state]
  (if (has? state :energy-drink)
    (let [hours (inc (rand-int 3))
          state (-> state
                    (update-in [:adventurer :sleep] + hours)
                    (update-in [:adventurer :inventory] disj :energy-drink))
          {:keys [gpa sleep]} (:adventurer state)]
      (println (format "You down a monster -> +%d sleep. You now have %d hours of sleep and a %.1f GPA"
                       hours sleep gpa))
      state)
    (do (println "You don't have an energy drink") state)))

(defn quit [state]
  (println "Goodbye!")
  (assoc state :done true))

(defn raise-gpa
  "add 0.1 to the GPA capped at 4.0"
  [state]
  (update-in state [:adventurer :gpa] #(min 4.0 (+ % 0.1))))

(defn finish-assignment
  "mark current room's assignment as complete"
  [state]
  (update-in state [:adventurer :assignments-done] conj (get-in state [:adventurer :location])))

(defn do-assignment
  "Do the assignment yourself: costs 1 hour of sleep, 50% chance of -0.1 GPA otherwise +0.1 GPA"
  [state]
  (if-not (assignment-due? state)
    (do (println "There's no assignment due here.") state)
    (let [state (-> state
                    finish-assignment
                    (update-in [:adventurer :sleep] #(max 0 (dec %))))]
      (if (< (rand) 0.5)
        (do (println "You finish it, but it didn't go great. -1 hour of sleep, -0.1 GPA.")
            (update-in state [:adventurer :gpa] - 0.1))
        (do (println "You finish it. -1 hour of sleep, +0.1 GPA.") 
            (raise-gpa state))))))

(defn cheat
  "Cheat on the assignment: +0.1 GPA, unless the TA catches you (50% chance of a fail)"
  [state]
  (cond
    (not (assignment-due? state))
    (do (println "There's no assignment due here.") state)

    (and (has? state :ta) (< (rand) 0.5))
    (do (println "PY catches you. You got FAIRed! +1 fail.")
        (-> state
            finish-assignment
            (update-in [:adventurer :fails] inc)))

    :else 
    (do (println "You copy your friends answers. Nobody noticed. +0.1 GPA.") 
        (-> state 
            finish-assignment 
            raise-gpa))))


(defn use-cheat-sheet
  "After an exam, the cheat sheet turns into a used cheat sheet"
  [state]
  (if (has? state :cheat-sheet)
    (do (println "Your cheat sheet is used up.")
        (update-in state [:adventurer :inventory] #(-> % (disj :cheat-sheet) (conj :used-cheat-sheet))))
    state))


(defn chance-you-pass
  "Chance (0.05 to 0.95) of passing a final, given the course, hours of sleep,
  and whether you have an unused cheat sheet (+0.2)"
  [course sleep cheat-sheet?]
  (let [level (Character/digit (first (name course)) 10)]
    (-> (+ 0.5 (* 0.07 sleep) (* -0.15 (- level 2)) (if cheat-sheet? 0.2 0))
        (max 0.05)
        (min 0.95))))

(defn take-final
  "Take the final for course if the player is in 1002 and hasn't passed it already.
  A failed final can be retaken, but each fail counts to your GPA"
  [state course]
  (let [{:keys [location sleep passed]} (:adventurer state)]
    (cond
      (not= location :ECE-1002)
      (do (println "there are no finals here") state)
      (not (contains? finals course))
      (do (println "Pick one of 210, 225, 285, 310, 374, or 408") state)
      (contains? passed course)
      (do (println "You already passed that final") state)
            (and (= course :408) (not (has? state :cheat-sheet)))
      (do (println "You open the 408 final and realize it's over for you. You need a cheat sheet for this one (it's in Siebel).") state)
      :else
      (let [pass? (< (rand) (chance-you-pass course sleep (has? state :cheat-sheet)))
            state (use-cheat-sheet state)]
        (if pass?
          (do (println (str "You passed " (name course) "!"))
              (update-in state [:adventurer :passed] conj course))
          (do (println (str "You failed " (name course) " :( -0.5 GPA, +1 fail"))
              (-> state
                  (update-in [:adventurer :fails] inc)
                  (update-in [:adventurer :gpa] - 0.5))))))))
;; # Dispatch

(defn respond
  "Given a state and a canonicalized command, carry it out and return the new state."
  [state command]
  (match command
    [:n]       (go state :north)
    [:north]    (go state :north)
    [:go :north] (go state :north)
    [:s]        (go state :south)
    [:south]    (go state :south)
    [:go :south] (go state :south)
    [:e] (go state :east)
    [:east] (go state :east)
    [:go :east] (go state :east)
    [:w] (go state :west)
    [:west] (go state :west)
    [:go :west] (go state :west)
    [:look] (look state)
    [:i] (inventory state)
    [:inventory] (inventory state)
    [:stats] (stats state)
    [:examine & words] (examine state (words->item words))
    [:look :at & words] (examine state (words->item words))
    [:take :final course] (take-final state course)
    [:take & words] (take-item state (words->item words))
    [:drop & words] (drop-item state (words->item words))
    [:buy :energy :drink] (buy-drink state)
    [:drink] (energy-drink state)
    [:drink :energy :drink] (energy-drink state)
    [:do :assignment] (do-assignment state)
    [:cheat] (cheat state)
    [:quit]        (quit state)
    :else          (do (println "I don't understand.") state)))


;; # Main loop

(defn -main
  "Initialize the adventure.  Run with `clojure -M:run`."
  [& args]
  (loop [state init-state]
    (let [state (status state)
          _ (println "What do you want to do?")
          _ (print "> ")
          _ (flush)
          line (read-line)]
      (if (nil? line)                   ; end of input (Ctrl+D)
        (quit state)
        (let [new-state (meet-ta (respond state (canonicalize line)))]
          (cond
            (reason-for-lose new-state)
            (println (str (reason-for-lose new-state) ". Game Over."))
            (won? new-state)
            (println "You passed all your finals! Enjoy winter break, until next time...")
            (not (:done new-state))
            (recur (update-in new-state [:adventurer :tick] inc))))))))
          
