(use 'clojure.repl)
(use 'clojure.walk)

; Aufgabe 4.1 ist eine Theorieaufgabe, die schriftlich bearbeitet wurde...

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 4.2")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(def identity-matrix [[1 0 0] [0 1 0] [0 0 1]])
(def matrix2 [[1 0 0 1] [0 1 0 1] [0 0 1 1]])

; a)

(defn p! [matrix]
  (doseq [zeile matrix]
    (println (apply str zeile))))
    
(p! identity-matrix)

; b)

(defn trans [matrix]
  (apply map vector matrix))

(p! (trans matrix2))
(println (= matrix2 (trans matrix2)))
(println (= matrix2 (trans (trans matrix2))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 4.3")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)

; b)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 4.4")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)

(defn data-type [collection]
  (if (and (not (nil? collection)) (get (conj collection [:is-map 1]) :is-map))
    :map
    (if (= (count (conj collection :is-set)) 
           (count (conj (conj collection :is-set) :is-set)))
      :set
      (let [collectione (conj collection :neu)]
        (if (= (first collectione) :neu)
          :list
          :vector)))))

(println (data-type (list 9)))
(println (data-type '[9]))
(println (data-type (set #{9})))
(println (data-type {:a 9, :b 11}))

; b)

(defn merge-maps [maps]
  (apply conj maps))

; Braucht man das? -> Nein?
(defn merge-maps-komplex [maps]
(reduce (fn [alte-map neue-map] (reduce conj alte-map neue-map)) maps))

(println (merge-maps []))
(println (merge-maps [{} {}]))
(println (merge-maps [{:a :b} {:c :d}]))
(println (merge-maps [{:a :b} {:a :d}]))
(println (merge-maps [{:a :b} {:a :d} {:d :e}]))

; c)

(defn deep-conj [m1 m2]
  (if (and (map? m1) (map? m2))
    (reduce (fn [acc [k v2]]
        (let [v1 (get acc k)]
            (if (and (map? v1) (map? v2))
                (assoc acc k (deep-conj v1 v2))
                (assoc acc k v2))))
      m1
      m2)
    (conj m1 m2)))

(defn deep-merge [m1]
  (if (nil? m1)
    nil
    (apply deep-conj m1)))
    
(println (deep-merge [{:a {:b :c}} {:a {:e :f}}]))
(println (deep-merge [{:a {:b :c} :b :c} {:a 3}]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 4.5")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(def person-map
  {:id 1
   :name {:first "FirstName" :last "LastName"}
   :age 25
   :contacts {:email "email@example.com" :phone "+4912345678901"}
   :address {:street "Universitaetsstr. 1" :city "Duesseldorf" :state "NRW"}
   :friends #{2 3 4}})
   
(def person-map-other
  {:id 2
   :name {:first "FirstName" :last "LastName"}
   :age 23
   :contacts {:email "email@example.com" :phone "+4912345678991"}
   :address {:street "Universitaetsstr. 1" :city "Duesseldorf" :state "SBU"}
   :friends #{3 4}})
   
; a)

(defn full-name [person]
  (let [name (:name person)]
    (format "\"%s, %s\"" (:last name) (:first name))))

(println (full-name person-map))

; b)

(defn update-age [person years]
  (if (nil? years)
    person
    (if (<= (+ (:age person) years) 0)
      person
      (update person :age + years))))
  
(println (update-age person-map 3))
(println (update-age person-map -3))
(println (update-age person-map -33))
(println (update-age person-map nil))

; c)

(defn contact-info [person]
  (let [con-pers (:contacts person), firla-nam (:name person)]
    {
      :email (:email con-pers)
      :first (:first firla-nam)
      :last (:last firla-nam)
      :phone (:phone con-pers)
    }))
   
(println (contact-info person-map))

; d)

(defn filter-by-state [people state]
  (map full-name (filter #(=(str (:state (:address %1))) state) people)))

(println (filter-by-state (list person-map person-map-other) nil))
(println (filter-by-state (list person-map person-map-other) "NRW"))
(println (filter-by-state (list person-map person-map-other) "SBU"))
(println (filter-by-state (list person-map person-map-other) "DDD"))

; e)

(defn friends-of [people pid]
  (filter #(contains? (:friends %1) pid) people))

(println (friends-of (list person-map person-map-other) 2))
(println (friends-of (list person-map person-map-other) nil))
(println (friends-of (list person-map person-map-other) 3))

; f)

(defn state-map-adder
  "Speichert die Person in einem State ab oder legt einen Neuen an"
  [map-actual person]
  (let [state-candidate (:state (:address person))]
    (if (contains? map-actual state-candidate)
      (assoc map-actual state-candidate (conj (get map-actual state-candidate) person))
      (assoc map-actual state-candidate (vector person)))))
      
(defn group-by-state
  "Erstellt eine map, mit states, die Personen sind Vectoren"
  [people]
  (reduce state-map-adder {} people))
  
(println (group-by-state (list person-map person-map-other)))

; g)

(defn id-unique? [people]
  (let [ids (map :id people)]
    (= (count ids) (count (set ids)))))

(defn full-name-unique? [people]
  (let [names (map #(vector (:first-name %) (:last-name %)) people)]
    (= (count names) (count (set names)))))

(defn at-least-one-friend? [people]
  (some #(seq (:friends %)) people))
  
(defn all-friends-valid? [people]
  (let [alle-existierenden-ids (set (map :id people))
        alle-eingetragenen-freunde (flatten (map :friends people))]
    (every? #(contains? alle-existierenden-ids %) alle-eingetragenen-freunde)))

(defn valid? [people]
  (and (id-unique? people) (full-name-unique? people)
    (all-friends-valid? people) (at-least-one-friend? people)))

(defn valid-print-out [people]
  (let [conds {"id-unique?" (id-unique? people)
               "full-name-unique" (full-name-unique? people)
               "all-friends-valid?" (all-friends-valid? people)
               "at-least-one-friend?" (at-least-one-friend? people)}
        failed-conds (filter #(if (peek %1) false true) conds)
        failed-conds-amount (count failed-conds)]
    (if (zero? failed-conds-amount)
      (.println System/out "Diese Liste ist valide!")
      (.println System/out
                (str "Die Bedingungen: "
                     (let [format-str (apply str (take failed-conds-amount
                                      (cycle ["%s ,"])))]
                       (apply format format-str (map key failed-conds)))
                     "wurden verletzt.")))))


(println (valid? (list person-map person-map-other)))
(valid-print-out (list person-map person-map-other))
