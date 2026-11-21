#lang racket/base
;; Pruebas de la fase 0 y de lo ya implementado de la Persona 1:
;; aritmética, relacionales, ambiente, asignación, const, LOCALS y cadenas.

(require rackunit racket/runtime-path)

(define-runtime-path interpretador "../interpretador.rkt")

(define scan&parse (dynamic-require interpretador 'scan&parse))
(define evaluar-programa (dynamic-require interpretador 'evaluar-programa))
(define valor->salida (dynamic-require interpretador 'valor->salida))

;; Envuelve las expresiones en un programa con GLOBALS y main, y lo evalúa.
(define (correr globales cuerpo)
  (valor->salida
   (evaluar-programa
    (scan&parse
     (string-append "GLOBALS { " globales " } PROGRAM { proc main() { " cuerpo " } }")))))

(test-case "aritmética"
  (check-equal? (correr "" "(1 + 2);") 3)
  (check-equal? (correr "" "((2 * 3) - 10);") -4)
  (check-equal? (correr "" "(7 / 2);") 3)
  (check-equal? (correr "" "(7.0 / 2);") 3.5)
  (check-exn exn:fail? (lambda () (correr "" "(1 / 0);"))))

(test-case "relacionales"
  (check-equal? (correr "" "(1 == 1.0);") 'True)
  (check-equal? (correr "" "(1 != 1.0);") 'False)
  (check-equal? (correr "" "(2 > 1);") 'True)
  (check-equal? (correr "" "(\"a\" == \"a\");") 'True))

(test-case "literales y secuencia"
  (check-equal? (correr "" "") 'void)
  (check-equal? (correr "" "1; 2; 3;") 3)
  (check-equal? (correr "" "\"hola\";") "hola")
  (check-equal? (correr "" "(1, True, \"x\");") '(1 True "x")))

(test-case "ambiente"
  (check-equal? (correr "int a = 1; int b = (a + 1);" "(a + b);") 3)
  (check-exn exn:fail? (lambda () (correr "" "x;")))
  (check-exn exn:fail? (lambda () (correr "int a = 1; int a = 2;" "a;"))))

(test-case "asignación con ->"
  (check-equal? (correr "int x = 1;" "x -> 9; x;") 9)
  (check-equal? (correr "int x = 1;" "x -> 9;") 'void)
  (check-exn exn:fail? (lambda () (correr "" "y -> 1;")))
  (check-exn exn:fail? (lambda () (correr "const int MAX = 10;" "MAX -> 20;"))))

(test-case "LOCALS"
  (check-equal? (correr "" "LOCALS { int a = 1; int b = (a + 1); } { (a + b); };") 3)
  (check-equal? (correr "int x = 1;" "LOCALS { int x = 5; } { x; };") 5)
  (check-equal? (correr "int x = 1;" "LOCALS { int x = 5; } { x; }; x;") 1)
  (check-exn exn:fail? (lambda () (correr "" "LOCALS { int a = 1; int a = 2; } { a; };"))))

(test-case "cadenas"
  (check-equal? (correr "" "longitud(\"hola\");") 4)
  (check-equal? (correr "" "concatenar(\"a\", \"b\", \"c\");") "abc")
  (check-exn exn:fail? (lambda () (correr "" "longitud(5);")))
  (check-exn exn:fail? (lambda () (correr "" "concatenar(\"a\", 1);"))))
