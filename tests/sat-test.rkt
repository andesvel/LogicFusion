
#lang racket/base

;; --------------------------------------------------
;; Persona 4: Pruebas de SAT y solve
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

;; Persona 4: Prueba de la gramatica FNC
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

;; Persona 4: Prueba de impresion de instancias SAT
(test-case "Impresion de instancia SAT"
  (check-equal?
    (correr
      "sat x = FNC 2 ((1 or 2) and (-1));"
      "x;")
    "<sat 2>"))

;; Persona 4: Integracion SAT - Ejemplo 1 del enunciado
(test-case "SAT: ejemplo satisfactible del enunciado"
  (define resultado
    (correr
      "sat x = FNC 4 (
        (1 or -2 or 3 or 4) and
        (-2 or 3) and
        (-1 or -2 or -3) and
        (3 or 4) and
        (2)
      );"
      "return solve(x);"))

  ;; Debe encontrar una solucion
  (check-equal? (car resultado) 'satisfactible)

  ;; La solucion debe contener cuatro valores
  (define asignacion (cadr resultado))
  (check-equal? (length asignacion) 4)

  ;; Verificar que cada literal se evalua correctamente
  (define (literal-cumple? literal)
    (define valor
      (list-ref asignacion (- (abs literal) 1)))
    (if (> literal 0)
        (eq? valor 'True)
        (eq? valor 'False)))

  ;; Todas las clausulas deben cumplirse
  (check-true
    (andmap
      (lambda (clausula)
        (ormap literal-cumple? clausula))
      '((1 -2 3 4)
        (-2 3)
        (-1 -2 -3)
        (3 4)
        (2)))))