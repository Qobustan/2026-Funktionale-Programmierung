(use 'clojure.repl)
(use 'clojure.walk)

(import java.lang.Math)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 6.1")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

(defn f-func [x] (* x x))
(defn f-derivate [x] (* 2 x))

(def x-val-small 0.9)
(def x-val-big 20)

(def eps-val (Math/pow 10 -5))
(defn eps? [x y]
  (<= (Math/abs (- x y)) eps-val))

(declare newton-alt newton)

(defn fixedpoint [F guess eps?]
  (loop [x-old guess, x-new (F guess)]
    (if (eps? x-old x-new)
      x-new
      (recur x-new (F x-new)))))

(println (fixedpoint f-func x-val-small eps?))

(defn newton-neu [f f']
  (fn [x eps]
    (fixedpoint #(- % (/ (f %) (f' %))) (double x) eps?)))
      
(println ((newton-neu f-func f-derivate) x-val-big eps-val))

(defn newton-alt [f f']
  (fn [x eps]
    (loop [x-alt (double x)
           x-neu (double (- x (/ (f x) (f' x))))
           eps eps]
      (if (< (Math/abs (- x-neu x-alt)) eps)
        x-neu
        (recur x-neu (- x-neu (/ (f x-neu) (f' x-neu))) eps)))))
        
(println ((newton-alt f-func f-derivate) x-val-big eps-val))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 6.2")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(def g {:nodes #{:a :c :b :d :e},
        :edges #{[:b :c] [:e :e]
                 [:c :e] [:a :d]
                 [:a :e] [:d :b]
                 [:b :a]}})

; a)
(println "a)")

(defn dom
  "Bestimmt alle Knoten, die mindestens eine ausgehende Kante haben"
  [g]
  (set (map first (:edges g))))

(println (dom g))

; b)
(println "b)")

(defn ran
  "Bestimmt alle Knoten, die mindestens eine eingehende Kante haben"
  [g]
  (set (map peek (:edges g)))
)

(println (ran g))

; c)
(println "c)")

; c)
(println "d)")

(defn trc
  "Bestimmt die transitive, reflexive Closure des Graphen"
  [g]
  (let [reflexive (set (filter #(= (:%1 %1)) (:edges g)))]
    (if (zero? (count reflexive))
      reflexive
      
    )
  )
)

(println (trc g))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 6.3")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

; b)
(println "b)")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 6.4")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

; b)
(println "b)")

; c)
(println "c)")
