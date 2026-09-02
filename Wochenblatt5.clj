(use 'clojure.repl)
(use 'clojure.walk)

(import java.lang.Math)

; Aufgabe 5.1 befindet sich auf der 4clojure-Seite...

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(print \newline)
(println ";;;;;;;;;;;;;;;;;;;;;")
(println "Aufgabe 5.2")
(println ";;;;;;;;;;;;;;;;;;;;;")
(print \newline)

; a)
(println "a)")

(def x-val 20)
(def eps-val 0.5)

(defn f-function [x] (* x x))
(defn f-derivate [x] (* 2 x))

(defn newton [f f']
  (fn [x eps]
    (loop [x-alt (double x)
           x-neu (double (- x (/ (f x) (f' x))))
           eps eps]
      (if (< (Math/abs (- x-neu x-alt)) eps)
        x-neu
        (recur x-neu (- x-neu (/ (f x-neu) (f' x-neu))) eps)))))

(println ((newton f-function f-derivate) x-val eps-val))

; b)
(print \newline)
(println "b)")

(defn sqrt [n]
  (if (neg? n)
    (throw (IllegalArgumentException. "Negative Zahlen nicht erlaubt..."))
    (let [
        f (fn [x] (- (* x x) n))
        f' (fn [x] (* 2 x))
        val (Math/pow 10 -5)]
      ((newton f f') val val))))
  
; Muss nicht zwingend x-val sein...
(println (sqrt x-val))
(try
  (println (sqrt -1))
  (catch IllegalArgumentException e
    (println (.getMessage e))))
