#lang racket
;; Taller 2 – Programación Declarativa

;; JOSE GILBERTO RENDEROS BERNABE, 00038121 :D

;; EJERCICIO 1 – Contar positivos
;; Objetivo: Usar filter y length para contar positivos.

(define (contar-positivos lst)
  (length (filter (lambda (x) (> x 0)) lst)))

(displayln "Ejercicio 1 – Ingrese una lista de números (ej: (3 -2 7 0 -5 9)):")
(define e1 (read))
(displayln (string-append
            "Resultado Ejercicio 1: "
            (number->string (contar-positivos e1))))




;; EJERCICIO 2 – Cuadrados de pares
;; Objetivo: Practicar map y filter aplicados secuencialmente.

(define (cuadrados-pares lst)
  (map (lambda (x) (* x x))
       (filter even? lst)))

(displayln "\nEjercicio 2 – Ingrese una lista de números (ej: (1 2 3 4 5 6 7 8)):")
(define e2 (read))
(displayln (string-append
            "Resultado Ejercicio 2: "
            (format "~a" (cuadrados-pares e2))))



;; EJERCICIO 3 – Factorial de un número
;; Objetivo: Implementar recursión simple.

(define (factorial n)
  (if (= n 0)
      1
      (* n (factorial (sub1 n)))))

(displayln "\nEjercicio 3 – Ingrese un número entero (ej: 5):")
(define e3 (read))
(displayln (string-append
            "Resultado Ejercicio 3: "
            (number->string (factorial e3))))



;; EJERCICIO 4 – Cubo de cada número
;; Objetivo: Aplicar lambda dentro de map.

(define (cubos lst)
  (map (lambda (x) (* x x x)) lst))

(displayln "\nEjercicio 4 – Ingrese una lista de números (ej: (2 3 4)):")
(define e4 (read))
(displayln (string-append
            "Resultado Ejercicio 4: "
            (format "~a" (cubos e4))))



;; EJERCICIO 5 – Suma de impares
;; Objetivo: Usar filter + foldl para suma condicional.

(define (sumar-impares lst)
  (foldl + 0 (filter odd? lst)))

(displayln "\nEjercicio 5 – Ingrese una lista de números (ej: (1 2 3 4 5 6 7)):")
(define e5 (read))
(displayln (string-append
            "Resultado Ejercicio 5: "
            (number->string (sumar-impares e5))))



;; EJERCICIO 6 – ¿Contiene negativos?
;; Objetivo: Usar oormap con lambda.

(define (contiene-negativos? lst)
  (ormap (lambda (x) (< x 0)) lst))

(displayln "\nEjercicio 6 – Ingrese una lista de números (ej: (5 9 -3 2)):")
(define e6 (read))
(displayln (string-append
            "Resultado Ejercicio 6: "
            (format "~a" (contiene-negativos? e6))))




;; EJERCICIO 7 – Suma acumulada
;; Objetivo: Usar foldl para acumuladores personalizados.

(define (suma-acumulada lst)
  (reverse
   (foldl (lambda (x acc)
            (let ([nuevo (+ x (if (null? acc) 0 (car acc)))])
              (cons nuevo acc)))
          '()
          lst)))

(displayln "\nEjercicio 7 – Ingrese una lista de números (ej: (1 2 3 4)):")
(define e7 (read))
(displayln (string-append
            "Resultado Ejercicio 7: "
            (format "~a" (suma-acumulada e7))))



;; EJERCICIO 8 – Concatenar cadenas
;; Objetivo: Usar foldl con strings.

(define (concatenar-cadenas lst)
  (foldl string-append "" lst))

(displayln "\nEjercicio 8 – Ingrese una lista de cadenas (ej: (\"Hola\" \" \" \"Mundo\")):")
(define e8 (read))
(displayln (string-append
            "Resultado Ejercicio 8: "
            (concatenar-cadenas e8)))



;; EJERCICIO 9 – Doble de > 5
;; Objetivo: Combinar map y filter con condicional.

(define (doble-mayores-que5 lst)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lst)))

(displayln "\nEjercicio 9 – Ingrese una lista de números (ej: (3 6 8 2 10)):")
(define e9 (read))
(displayln (string-append
            "Resultado Ejercicio 9: "
            (format "~a" (doble-mayores-que5 e9))))


;; EJERCICIO 10 – Invertir lista
;; Objetivo: Usar foldl para invertir el orden.

(define (invertir-lista lst)
  (foldl (lambda (x acc) (cons x acc))
         '()
         lst))

(displayln "\nEjercicio 10 – Ingrese una lista de números (ej: (1 2 3 4)):")
(define e10 (read))
(displayln (string-append
            "Resultado Ejercicio 10: "
            (format "~a" (invertir-lista e10))))



;; EJERCICIO 11 – Función como parámetro
;; Objetivo: Funciones de orden superior.

(define (cuadrado x)
  (* x x))

(define (aplicar-funcion-a-lista f lst)
  (map f lst))

(displayln "\nEjercicio 11 – Ingrese una lista de números (ej: (1 2 3 4)):")
(define e11 (read))
(displayln (string-append
            "Resultado Ejercicio 11: "
            (format "~a" (aplicar-funcion-a-lista cuadrado e11))))



;; EJERCICIO 12 – Promedio de > 5
;; Objetivo: map + filter + foldl para promedio.

(define (promedio-mayores-a5 lst)
  (let* ([mayores  (filter (lambda (x) (> x 5)) lst)]
         [suma     (foldl + 0 mayores)]
         [cantidad (length mayores)])
    (if (= cantidad 0)
        (error "No hay elementos mayores a 5")
        (exact->inexact (/ suma cantidad)))))

(displayln "\nEjercicio 12 – Ingrese una lista de números (ej: (3 8 10 4 9 2 7)):")
(define e12 (read))
(displayln (string-append
            "Resultado Ejercicio 12: "
            (number->string (promedio-mayores-a5 e12))))
