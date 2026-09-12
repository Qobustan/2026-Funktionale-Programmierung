(use 'clojure.repl)
(use 'clojure.walk)

(import java.lang.System)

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
(println "Aufgabe 7.2")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

(defmacro time-it [& body]
  (let
    [
     startt          '[start-time (System/currentTimeMillis)]
     finisht         '[finish-time (System/currentTimeMillis)]
     time-computator (list '- 'finish-time 'start-time)
     print-time      (list 'println (list 'format "Elapsed time: %s" time-computator))
     inner-let       (list 'let finisht print-time)
     full-body       (concat body (list inner-let))]
    
    (list 'let startt 
          (cons 'do full-body))))

(time-it (Thread/sleep 1000) (println "Done sleeping"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 7.3")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 7.4")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

; b)
(println "b)")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 7.5")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

; b)
(println "b)")

; c)
(println "c)")
