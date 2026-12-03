#lang racket/base
;; Pruebas de Martín Álvarez: listas, vectores y diccionarios (adendos 5, 6 y 7).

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

;; ---------------------------------------------------------------------------
;; Listas
;; ---------------------------------------------------------------------------

(test-case "declaración de listas"
  (check-equal? (correr "list<int> nums = (1, 2, 3);" "nums;") '(1 2 3))
  (check-equal? (correr "list<int> nums = empty;" "nums;") '())
  (check-equal? (correr "list<float> nums = (1, 2.5);" "nums;") '(1.0 2.5))
  (check-equal? (correr "list<void> xs = (1, \"a\", True);" "xs;") '(1 "a" True))
  (check-exn exn:fail? (lambda () (correr "list<int> nums = (1, 2.5);" "nums;")))
  (check-exn exn:fail? (lambda () (correr "list<int> nums = 5;" "nums;"))))

(test-case "empty? y list?"
  (check-equal? (correr "" "empty?(empty);") 'True)
  (check-equal? (correr "" "empty?((1, 2, 3));") 'False)
  (check-equal? (correr "" "empty?([1, 2, 3]);") 'False)
  (check-equal? (correr "" "list?(empty);") 'True)
  (check-equal? (correr "" "list?(42);") 'False)
  (check-exn exn:fail? (lambda () (correr "" "empty?(1, 2);"))))

(test-case "make-list"
  (check-equal? (correr "" "make-list(1, empty);") '(1))
  (check-equal? (correr "list<int> nums = make-list(1, empty);"
                        "nums -> make-list(2, nums); nums;") '(2 1))
  (check-exn exn:fail? (lambda () (correr "" "make-list(\"a\", (1, 2));")))
  (check-exn exn:fail? (lambda () (correr "" "make-list(1, 2);"))))

(test-case "head, tail y ref-list"
  (check-equal? (correr "list<int> nums = (10, 20, 30);" "head(nums);") 10)
  (check-equal? (correr "list<int> nums = (10, 20, 30);" "tail(nums);") '(20 30))
  (check-equal? (correr "list<int> nums = (10, 20, 30);" "ref-list(nums, 1);") 20)
  (check-exn exn:fail? (lambda () (correr "" "head(empty);")))
  (check-exn exn:fail? (lambda () (correr "" "tail(empty);")))
  (check-exn exn:fail? (lambda () (correr "list<int> nums = (10, 20);" "ref-list(nums, 2);"))))

(test-case "append y length"
  (check-equal? (correr "list<int> a = (1, 2); list<int> b = (3, 4);" "append(a, b);") '(1 2 3 4))
  (check-equal? (correr "list<int> nums = (10, 20, 30);" "length(nums);") 3)
  (check-equal? (correr "" "length(empty);") 0)
  (check-exn exn:fail? (lambda () (correr "" "append((1, 2), (\"a\", \"b\"));")))
  (check-exn exn:fail? (lambda () (correr "" "length(5);"))))

(test-case "las listas no se modifican"
  (check-equal? (correr "list<int> a = (1, 2);" "tail(a); append(a, a); make-list(0, a); a;") '(1 2)))

;; ---------------------------------------------------------------------------
;; Vectores
;; ---------------------------------------------------------------------------

(test-case "declaración de vectores"
  (check-equal? (correr "vector<int> v = [1, 2, 3];" "v;") "[1, 2, 3]")
  (check-equal? (correr "vector<float> v = [1, 2.5];" "v;") "[1.0, 2.5]")
  (check-equal? (correr "vector<int> v = [];" "v;") "[]")
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [1, \"a\"];" "v;")))
  (check-exn exn:fail? (lambda () (correr "vector<int> v = (1, 2);" "v;"))))

(test-case "vector? y make-vector"
  (check-equal? (correr "vector<int> v = [10, 20, 30];" "vector?(v);") 'True)
  (check-equal? (correr "" "vector?(42);") 'False)
  (check-equal? (correr "vector<int> v = make-vector(3);" "v;") "[0, 0, 0]")
  (check-equal? (correr "vector<string> v = make-vector(2);" "ref-vector(v, 0);") "")
  (check-exn exn:fail? (lambda () (correr "" "make-vector(-1);"))))

(test-case "ref-vector y set-vector"
  (check-equal? (correr "vector<int> v = [10, 20, 30];" "ref-vector(v, 1);") 20)
  (check-equal? (correr "vector<int> v = [10, 20, 30];" "set-vector(v, 1, 50); ref-vector(v, 1);") 50)
  (check-equal? (correr "vector<int> v = [10, 20, 30];" "set-vector(v, 1, 50);") 'void)
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [10, 20];" "ref-vector(v, 2);")))
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [10, 20];" "set-vector(v, 0, \"x\");"))))

(test-case "append-vector"
  (check-equal? (correr "vector<int> v = [10, 20, 30];" "append-vector(v, 40); v;") "[10, 20, 30, 40]")
  (check-equal? (correr "vector<float> v = [];" "append-vector(v, 1); v;") "[1.0]")
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [10];" "append-vector(v, True);"))))

(test-case "delete-val-vector"
  (check-equal? (correr "vector<int> v = [10, 20, 30, 40];" "delete-val-vector(v, 1); v;") "[10, 30, 40]")
  (check-equal? (correr "vector<int> v = [10, 20, 30, 40];" "delete-val-vector[v, 0]; v;") "[20, 30, 40]")
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [10];" "delete-val-vector(v, 1);")))
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [10];" "delete-val-vector(v);"))))

(test-case "insert-val-vector"
  (check-equal? (correr "vector<int> v = [10, 20, 30, 40];" "insert-val-vector(v, 1, -5); v;") "[10, -5, 20, 30, 40]")
  (check-equal? (correr "vector<int> v = [10, 20];" "insert-val-vector[v, 2, 30]; v;") "[10, 20, 30]")
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [10];" "insert-val-vector(v, 5, 1);")))
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [10];" "insert-val-vector(v, 0, 1.5);"))))

(test-case "los vectores se comparten"
  (check-equal? (correr "vector<int> v = [1, 2]; vector<int> w = v;" "append-vector(w, 3); v;") "[1, 2, 3]")
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [1]; vector<float> w = v;" "w;")))
  (check-exn exn:fail? (lambda () (correr "vector<int> v = [1];" "v -> [\"a\"];"))))

(test-case "make-vector con tipos sin valor inicial"
  (check-exn #rx"no tiene valor inicial"
             (lambda () (correr "vector<sat> v = make-vector(2);" "v;")))
  (check-exn #rx"no tiene valor inicial"
             (lambda () (correr "vector<proc> v = make-vector(1);" "v;")))
  (check-equal? (correr "vector<sat> v = make-vector(0);" "length(empty);") 0)
  (check-equal? (correr "vector<sat> v = [FNC 1 ((1))];" "append-vector(v, FNC 2 ((1 or -2))); vector?(v);") 'True))

  
;; ---------------------------------------------------------------------------
;; Diccionarios
;; ---------------------------------------------------------------------------

(test-case "declaración de diccionarios"
  (check-equal? (correr "dict<string, int> d = {\"Juan\": 25, \"Ana\": 30};" "d;") "{Juan: 25, Ana: 30}")
  (check-equal? (correr "dict<string, void> d = {\"Nombre\": \"Juan\", \"Edad\": 40};" "d;") "{Nombre: Juan, Edad: 40}")
  (check-equal? (correr "dict<string, int> d = create-dict();" "d;") "{}")
  (check-exn exn:fail? (lambda () (correr "dict<string, int> d = {\"a\": \"x\"};" "d;")))
  (check-exn exn:fail? (lambda () (correr "dict<string, int> d = {\"a\": 1, \"a\": 2};" "d;"))))

(test-case "dict?, create-dict y make-dict"
  (check-equal? (correr "dict<string, int> d = create-dict();" "dict?(d);") 'True)
  (check-equal? (correr "dict<string, int> d = make-dict();" "dict?(d);") 'True)
  (check-equal? (correr "" "dict?(42);") 'False)
  (check-exn exn:fail? (lambda () (correr "" "create-dict(1);"))))

(test-case "set-dict y ref-dict"
  (check-equal? (correr "dict<string, int> d = create-dict();" "set-dict(d, \"edad\", 34); ref-dict(d, \"edad\");") 34)
  (check-equal? (correr "dict<string, int> d = create-dict();"
                        "set-dict(d, \"edad\", 34); set-dict(d, \"edad\", 35); ref-dict(d, \"edad\");") 35)
  (check-equal? (correr "dict<string, int> d = create-dict();" "append-dict(d, \"a\", 1); d;") "{a: 1}")
  (check-exn exn:fail? (lambda () (correr "dict<string, int> d = create-dict();" "ref-dict(d, \"x\");")))
  (check-exn exn:fail? (lambda () (correr "dict<string, int> d = create-dict();" "set-dict(d, \"a\", True);")))
  (check-exn exn:fail? (lambda () (correr "dict<string, int> d = create-dict();" "set-dict(d, 1, 1);"))))

(test-case "keys y values"
  (check-equal? (correr "dict<string, int> d = {\"Juan\": 25, \"Ana\": 30};" "keys(d);") '("Juan" "Ana"))
  (check-equal? (correr "dict<string, int> d = {\"Juan\": 25, \"Ana\": 30};" "values(d);") '(25 30))
  (check-equal? (correr "dict<string, int> d = {\"Juan\": 25};" "keys-dict(d);") '("Juan"))
  (check-equal? (correr "dict<string, int> d = {\"Juan\": 25};" "values-dict(d);") '(25))
  (check-exn exn:fail? (lambda () (correr "" "keys(5);"))))

(test-case "tipos anidados"
  (check-equal? (correr "dict<string, list<int>> d = {\"a\": (1, 2), \"b\": empty};" "ref-dict(d, \"a\");") '(1 2))
  (check-equal? (correr "list<list<int>> m = ((1, 2), (3, 4));" "head(tail(m));") '(3 4))
  (check-exn exn:fail? (lambda () (correr "list<list<int>> m = ((1, 2), 3);" "m;"))))
