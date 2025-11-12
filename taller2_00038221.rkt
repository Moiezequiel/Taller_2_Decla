#lang racket

;;00038221-Moisés Ezequiel Juárez Mejía
;; Taller 2 – Programación Declarativa


;; Ejercicio 1 – Contar elementos positivos
(define (contar-positivos lst)
  (length (filter (lambda (x) (> x 0)) lst)))



;; Ejercicio 2 – Generar lista de cuadrados pares
(define (cuadrados-pares lst)
  (map (lambda (x) (* x x))
       (filter (lambda (x) (even? x)) lst)))



;; Ejercicio 3 – Calcular factorial
(define (factorial n)
  (if (= n 0)
      1
      (* n (factorial (- n 1)))))



;; Ejercicio 4 – Elevar cada número al cubo
(define (cubos lst)
  (map (lambda (x) (* x x x)) lst))



;; Ejercicio 5 – Sumar todos los elementos impares
(define (sumar-impares lst)
  (foldl + 0 (filter odd? lst)))



;; Ejercicio 6 – Determinar si una lista contiene números negativos
(define (contiene-negativo? lst)
  (ormap (lambda (x) (< x 0)) lst))



;; Ejercicio 7 – Suma acumulada
(define (suma-acumulada lst)
  (reverse
   (foldl (lambda (x acc)
            (cons (+ x (if (null? acc) 0 (car acc))) acc))
          '()
          lst)))



;; Ejercicio 8 – Concatenar cadenas de texto
(define (concatenar-cadenas lst)
  (foldl string-append "" lst))



;; Ejercicio 9 – Doble de los números mayores que 5
(define (doble-mayores-5 lst)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lst)))



;; Ejercicio 10 – Invertir lista
(define (invertir lst)
  (foldl (lambda (x acc) (cons x acc)) '() lst))



;; Ejercicio 11 – Función como parámetro
(define (aplicar-func f lst)
  (map f lst))



;; Ejercicio 12 – Reto integrador: promedio de mayores a 5
(define (promedio-mayores-5 lst)
  (let* ((mayores (filter (lambda (x) (> x 5)) lst))
         (suma (foldl + 0 mayores))
         (cantidad (length mayores)))
    (if (= cantidad 0)
        0
        (/ suma cantidad))))



;; ===  ===
(display "Ejercicio 1: ")
(display (contar-positivos '(3 -2 7 0 -5 9)))
(displayln " elementos positivos")

(displayln "Ejercicio 2:")
(displayln (cuadrados-pares '(1 2 3 4 5 6 7 8)))

(displayln "Ejercicio 3:")
(displayln (factorial 5))

(displayln "Ejercicio 4:")
(displayln (cubos '(2 3 4)))

(displayln "Ejercicio 5:")
(displayln (sumar-impares '(1 2 3 4 5 6 7)))

(displayln "Ejercicio 6:")
(displayln (contiene-negativo? '(5 9 -3 2)))

(displayln "Ejercicio 7:")
(displayln (suma-acumulada '(1 2 3 4)))

(displayln "Ejercicio 8:")
(displayln (concatenar-cadenas '("Hola" " " "Mundo")))

(displayln "Ejercicio 9:")
(displayln (doble-mayores-5 '(3 6 8 2 10)))

(displayln "Ejercicio 10:")
(displayln (invertir '(1 2 3 4)))

(displayln "Ejercicio 11:")
(displayln (aplicar-func (lambda (x) (* x x)) '(1 2 3 4)))

(displayln "Ejercicio 12:")
(displayln (promedio-mayores-5 '(3 8 10 4 9 2 7)))
