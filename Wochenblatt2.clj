(use 'clojure.repl)
(use 'clojure.walk)

; Aufgabe 2.1 befindet sich auf der 4clojure-Seite...

(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.2")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(def tf-define {:truthy true :falsey false})

(defn truthy-oder-falsey?
  "Bestimmt ob der Wert :truthy oder :falsey ist"
  [val]
  (if (or (nil? val) (false? val))
  :falsey
  :truthy))

(doc truthy-oder-falsey?)
(println (str "a)" (truthy-oder-falsey? 0)))
(println (str "b)" (truthy-oder-falsey? false)))
(println (str "c)" (truthy-oder-falsey? :false)))
(println (str "d)" (truthy-oder-falsey? nil)))
(println (str "e)" (truthy-oder-falsey? [])))
(println (str "f)" (truthy-oder-falsey? (list))))
(println (str "g)" (truthy-oder-falsey? {})))
(println (str "h)" (truthy-oder-falsey? #{})))
(println (str "i)" (truthy-oder-falsey? "")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.3")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(def seq-a (sort >= (range -100 100)))

(defn square? 
  "Bestimmt ob die Zahl eine Quadratzahl ist"
  [n]
  (if (or (= n 0) (pos? n))
    (= (* (int (Math/floor (Math/sqrt n))) (int (Math/floor(Math/sqrt n)))) n)
    false))

(def seq-b
  (for [x (range 0 1000)
       :when (square? x)]
    x))

(def seq-c 
  (for [x (range 0 1000)
       :when (not= (mod x 3) 0)]
       x))

(def seq-d
  (for [n (range 1 1000)
        :let [m (+ (* n n) 1)]]
    [n m]))

(def seq-e
  (for [d1 (range 0 10)
        d2 (range 0 10)
        d3 (range 0 10)
        :when (< d1 d2 d3)]
    [d1 d2 d3 d2 d1]))

(println seq-a)
(println seq-b)
(println seq-c)
(println seq-d)
(println seq-e)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.4")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(defn fibonacci
  "Berechnet die n-te Fibonacci - Zahl"
  [n]
  (if (< n 2)
    n
    (loop [a 0, b 1, increment 1]
    (if (= increment n)
      b
      (recur b (+' a b) (inc increment))))))

(println (fibonacci 0))
(println (fibonacci 1))

; b)
(println (fibonacci 100))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.5")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(defn to-bits
  "Wandelt die Eingabe in Basis 2 um"
  [n]
  (if (not= n 0)
  (loop [m n
         result '()]
    (if (= m 0)
      result
      (recur (quot m 2) (conj result (mod m 2)))))
    0))

(println "a)")
(doc to-bits)
(println (to-bits 0))
(println (to-bits 13))
(print \newline)

; b)
(defn squares
  "Berechnet das Quadrat"
  [b e]
  (loop [elem b
         result (list b)
         increment 2]
  (if (< increment e)
    (recur (*' elem elem) (conj result (*' elem elem)) (* increment 2))
    (reverse result))))

(println "b)")
(doc squares)
(println (squares 3 9))
(print \newline)

; c)
(defn square-and-multiply
  "Wendet Square-and-Multiply an"
  [b e]
  (loop [result b, expo (drop 1 (reverse (to-bits e))), sq-pred (drop 1 (squares b e))]
    (if (empty? expo)
      result
      (if (= (first expo) 1)
        (recur (* result (first sq-pred)) (drop 1 expo) (drop 1 sq-pred))
        (recur result (drop 1 expo) (drop 1 sq-pred))))))


(println "c)")
(doc square-and-multiply)
(println (square-and-multiply 3 9))
