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
    (conj m1 m2)
  )
)

(defn deep-merge [m1]
  (if (nil? m1)
    nil
    (apply deep-conj m1)))
    
(println (deep-merge [{:a {:b :c}} {:a {:e :f}}]))
(println (deep-merge [{:a {:b :c} :b :c} {:a 3}]))
