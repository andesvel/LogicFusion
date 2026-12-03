
#lang racket/base

;; --------------------------------------------------
;; Andrés Ramírez: Pruebas de SAT y solve
;; --------------------------------------------------

(require rackunit racket/runtime-path)

(define-runtime-path interpretador "../interpretador.rkt")

(define scan&parse
  (dynamic-require interpretador 'scan&parse))

(define evaluar-programa
  (dynamic-require interpretador 'evaluar-programa))

(define valor->salida
  (dynamic-require interpretador 'valor->salida))

;; Ejecuta un programa de LogicFusion
(define (correr globales cuerpo)
  (valor->salida
   (evaluar-programa
    (scan&parse
     (string-append
      "GLOBALS { " globales
      " } PROGRAM { proc main() { "
      cuerpo " } }")))))

;; Instancia satisfactible
(test-case "SAT satisfactible"
  (check-equal?
   (correr
    "sat x = FNC 2 ((1 or 2) and (-1));"
    "solve(x);")
   '(satisfactible (False True))))

;; Instancia insatisfactible del profesor
(test-case "SAT insatisfactible"
  (check-equal?
   (correr
    "sat x = FNC 2 ((1 or 2) and (-1) and (-2));"
    "solve(x);")
   '(insatisfactible ())))

;; FNC como argumento directo
(test-case "FNC como argumento"
  (check-equal?
   (correr "" "solve(FNC 1 ((1)));")
   '(satisfactible (True))))

;; Variables repetidas con signos diferentes
(test-case "Literales positivos y negativos"
  (check-equal?
   (correr "" "solve(FNC 1 ((1 or -1)));")
   '(satisfactible (False))))

;; Validacion de cantidad de variables
(test-case "Cantidad de variables invalida"
  (check-exn exn:fail?
    (lambda ()
      (correr "" "solve(FNC 0 ((1)));"))))

;; Validacion de literales fuera de rango
(test-case "Literal fuera de rango"
  (check-exn exn:fail?
    (lambda ()
      (correr "" "solve(FNC 2 ((1 or 3)));"))))

;; Validacion del literal cero
(test-case "Literal cero"
  (check-exn exn:fail?
    (lambda ()
      (correr "" "solve(FNC 2 ((0)));"))))

;; solve debe recibir una instancia SAT
(test-case "Argumento incorrecto para solve"
  (check-exn exn:fail?
    (lambda ()
      (correr "" "solve(5);"))))

;; Andrés Ramírez: Prueba de la gramatica FNC
(test-case "scan&parse reconoce FNC y tipo sat"
  (check-not-exn
    (lambda ()
      (scan&parse
        "GLOBALS {
           sat x = FNC 2 (
             (1 or -2) and
             (2)
           );
         }
         PROGRAM {
           proc main() {
             x;
           }
         }"))))
