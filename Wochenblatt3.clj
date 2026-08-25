(use 'clojure.repl)
(use 'clojure.walk)

; Aufgabe 3.1 befindet sich auf der 4clojure-Seite...

(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 3.2")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(defn max-value
 ([] nil)
 ([& n]
  (apply max n)))
  
(println (max-value 3 42 1336 12.5))

; b)
(defn longest
  ([] nil)
  ([& n]
    (reduce
      (fn [act-max new-max]
        (if (< (count act-max) (count new-max))
          new-max
          act-max))
    n)))
    
(println (longest [] [:a :b 12] [[1 2 3 4 5 6]]))

; c)
(defn max-length
  ([] nil)
  ([& n]
    (apply max (map count n))))

(println (max-length [] [:a :b 12] [[1 2 3 4 5 6]]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 3.3")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(defn remove-duplicates [v]
  (reduce (fn [acc x]
            (if (some (fn [y] (= x y)) acc)
              acc
              (conj acc x)))
          []
          v))

; Fehlerhaft, muss ich noch überarbeiten....
(comment (defn remove-duplicates [n]
  (if (not= (count n) 0)
    (reduce
      (fn [x n]
        (if (contains? n x)
          n
          (conj n x)))
    n)
    (list)))
    
(println (remove-duplicates []))
(println (remove-duplicates nil))
(println (remove-duplicates [1 2 1]))
(println (remove-duplicates [1 2 3 "dd" 2 :a 3])))

;;;;;;;;;;;;
; Version für beliebig viele Vektoren mit distinct
(comment
(defn remove-duplicates-distinct [& n]
  (apply distinct n))

(println (remove-duplicates-distinct []))
(println (remove-duplicates-distinct nil))
(println (remove-duplicates-distinct [1 2 1]))
(println (remove-duplicates-distinct [1 2 3 "dd" 2 :a 3])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.4")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(defn map-every-second
  [f a]
  (if (or (nil? a) (= (count a) 0))
    (list)
    (let [apply-commander (take (count a) (cycle '(true false)))]
      (map-indexed
        (fn [idx val]
          (if (nth apply-commander idx)
            val
            (f val)))
      a))))

(println (map-every-second identity []))
(println (map-every-second identity nil))
(println (map-every-second inc [1 2 3 4 5 6 7]))
(println (map-every-second (fn [x] (* x x)) [1 4 9 16 25]))
