#lang racket/base
;; Pruebas de la fase 0 y de lo ya implementado de Andrés Estrada:
;; aritmética, relacionales, ambiente, asignación, const, LOCALS y cadenas.

(require rackunit racket/runtime-path racket/port)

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

(test-case "mod, <>, and, or, not y print"
  (check-equal? (correr "" "(17 mod 5);") 2)
  (check-equal? (correr "" "(7.5 mod 2.0);") 1.5)
  (check-exn exn:fail? (lambda () (correr "" "(5 mod 0);")))
  (check-equal? (correr "" "(1 <> 2);") 'True)
  (check-equal? (correr "" "((True and False), (True or False), not(False));") '(False True True))
  (check-exn exn:fail? (lambda () (correr "" "(1 and True);")))
  (check-exn exn:fail? (lambda () (correr "" "not(1);")))
  (check-equal? (with-output-to-string (lambda () (correr "" "print(\"x: \", 1);"))) "x: 1\n")
  (check-equal? (correr "" "(False and longitud(5));") 'False)
  (check-equal? (correr "" "(True or longitud(5));") 'True)
  (check-exn exn:fail? (lambda () (correr "" "(\"a\" mod 2);"))))

(test-case "instancias SAT como texto"
  (check-equal? (correr "sat f = FNC 2 ((1 or 2) and (-1 or -2));" "f;")
                "FNC 2 ((1 or 2) and (-1 or -2))")
  (check-equal? (with-output-to-string
                  (lambda () (correr "sat f = FNC 1 ((1));" "print(f, \" \", solve(f));")))
                "FNC 1 ((1)) (satisfactible, (True))\n"))

(test-case "mensajes de error con valores y tipos de LogicFusion"
  (check-exn #rx"booleanos: 1 y True" (lambda () (correr "" "(1 and True);")))
  (check-exn #rx"booleano: \"a\"" (lambda () (correr "" "not(\"a\");")))
  (check-exn #rx"números: \"a\" y 2" (lambda () (correr "" "(\"a\" mod 2);")))
  (check-exn #rx"El valor void no es de tipo int"
             (lambda () (with-output-to-string
                          (lambda () (correr "proc f = lambda (int n) { return n; };" "f(print(\"\"));")))))
  (check-exn #rx"El valor \\[1, 2, 3\\] no es de tipo list<int>"
             (lambda () (correr "list<int> l = [1, 2, 3];" "l;"))))

(test-case "validación de tipos al declarar y al asignar"
  (check-exn #rx"El valor \"10\" no es de tipo int" (lambda () (correr "int a = \"10\";" "a;")))
  (check-exn #rx"El valor True no es de tipo int" (lambda () (correr "int a = 1;" "a -> True;")))
  (check-exn #rx"El valor 2.5 no es de tipo int" (lambda () (correr "int x = 2.5;" "x;")))
  (check-exn #rx"El valor 5 no es de tipo sat" (lambda () (correr "sat s = 5;" "s;")))
  (check-exn #rx"no es de tipo int" (lambda () (correr "" "LOCALS { int x = \"a\"; } { x; };")))
  (check-exn #rx"no es de tipo int"
             (lambda () (correr "proc f = lambda () { return \"hola\"; }; int r = f();" "r;")))
  (check-equal? (correr "const float valor2 = 20;" "valor2;") 20.0)
  (check-equal? (correr "float f = 1.5;" "f -> 3; f;") 3.0)
  (check-equal? (correr "void v = 1;" "v -> \"a\"; v -> True; v;") 'True))

(test-case "BLOCK"
  (check-equal? (correr "" "BLOCK { 1; 2; 3; };") 3)
  (check-equal? (correr "int a = 1;" "BLOCK { a -> 5; (a + 1); };") 6)
  (check-equal? (with-output-to-string
                  (lambda () (correr "proc sq = lambda (int x) { return BLOCK { print(\"sq\"); (x * x); }; };"
                                     "return BLOCK { print(\"hola\"); sq(3); };")))
                "hola\nsq\n")
  (check-exn #rx"no es de tipo int" (lambda () (correr "int a = 1;" "BLOCK { a -> \"x\"; };"))))

(test-case "relacionales de orden solo con números"
  (check-equal? (correr "" "((2 > 1.5), (1 <= 1.0));") '(True True))
  (check-exn #rx"Se esperaban dos números: True y False" (lambda () (correr "" "(True > False);")))
  (check-exn #rx"Se esperaban dos números: \"a\" y 1" (lambda () (correr "" "(\"a\" <= 1);")))
  (check-equal? (correr "" "((True == True), (True != False));") '(True True)))
