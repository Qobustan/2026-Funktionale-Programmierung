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

; c)
