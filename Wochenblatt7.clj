(use 'clojure.repl)
(use 'clojure.walk)

; Aufgabe 2.1 befindet sich auf der 4clojure-Seite...

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 7.1")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

(defmacro do-twice [& body]
  (cons 'do (concat body body)))

(println (do-twice (println "Hello") (println "World")))

; b)
(print \newline)
(println "b)")

(defmacro unless [condition & body]
  (if condition
    nil
    (cons 'do body)))

(println (unless false (println "Hello") (println "World")))
(println "-------")
(println (unless true (println "Hello") (println "World")))

; c)
(print \newline)
(println "c)")

(defmacro my-or
  ([] nil)
  ([x] x)
  ([x & args]
    (let [x-pure (gensym "x")]
      (list 'let [x-pure x]
      (list 'if (list 'nil? x-pure)
        (cons 'my-or args)
        x-pure)))))

(println (my-or (println "Hello") (println "World") nil))
(println (my-or (println "Hello") 1 (println "World")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.3")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.4")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

; b)
(println "b)")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 2.5")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

; b)
(println "b)")

; c)
(println "c)")
