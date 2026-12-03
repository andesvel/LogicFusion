#lang racket/base
;; Pruebas de Andrés Narváez: procedimientos, clausuras,
;; paso por valor, recursion y estructuras de control.

(require rackunit racket/runtime-path)

(define-runtime-path interpretador "../interpretador.rkt")

(define scan&parse (dynamic-require interpretador 'scan&parse))
(define evaluar-programa (dynamic-require interpretador 'evaluar-programa))
(define valor->salida (dynamic-require interpretador 'valor->salida))

;; Envuelve las expresiones en un programa con GLOBALS y main, y lo evalua.
(define (correr globales cuerpo)
  (valor->salida
   (evaluar-programa
    (scan&parse
     (string-append "GLOBALS { " globales " } PROGRAM { proc main() { " cuerpo " } }")))))

;; ---------------------------------------------------------------------------
;; Procedimientos
;; ---------------------------------------------------------------------------

(test-case "declaracion e invocacion de procedimientos"
  (check-equal?
   (correr "proc f = lambda() { return 10; };"
           "f();") 10)
  (check-equal?
   (correr "proc cuadrado = lambda(int x) { return (x * x); };"
           "cuadrado(5);") 25)
  (check-equal?
   (correr "proc suma = lambda(int a, int b) { return (a + b); };"
           "suma(10, 20);") 30)
  (check-exn exn:fail?
             (lambda ()
               (correr "int x = 10;" "x();")))
  (check-exn exn:fail?
             (lambda ()
               (correr "proc f = 10;" "f;"))))

(test-case "validacion de parametros"
  (check-equal?
   (correr "proc f = lambda(int x) { return x; };"
           "f(5);") 5)
  (check-equal?
   (correr "proc f = lambda(float x) { return x; };"
           "f(5);") 5.0)
  (check-equal?
   (correr "proc f = lambda(void x) { return x; };"
           "f(\"hola\");") "hola")
  (check-exn exn:fail?
             (lambda ()
               (correr "proc f = lambda(int x) { return x; };"
                       "f(True);")))
  (check-exn exn:fail?
             (lambda ()
               (correr "proc f = lambda(int x) { return x; };"
                       "f();")))
  (check-exn exn:fail?
             (lambda ()
               (correr "proc f = lambda(int x) { return x; };"
                       "f(1, 2);"))))

(test-case "paso por valor"
  (check-equal?
   (correr "int a = 10;
            proc modificar = lambda(int x) {
              x -> 99;
              return x;
            };"
           "(modificar(a), a);") '(99 10))
  (check-equal?
   (correr "int a = 5;
            proc incrementar = lambda(int x) {
              x -> (x + 1);
              return x;
            };"
           "(incrementar(a), incrementar(a), a);") '(6 6 5)))

(test-case "clausuras y alcance lexico"
  (check-equal?
   (correr "int x = 10;
            proc obtener = lambda() {
              return x;
            };"
           "LOCALS { int x = 50; } { obtener(); };") 10)
  (check-equal?
   (correr "int x = 10;
            proc obtener = lambda() {
              return x;
            };"
           "x -> 20; obtener();") 20)
  (check-equal?
   (correr "proc f = lambda(int x) { return x; };"
           "f;") "<proc>"))

(test-case "procedimientos como valores"
  (check-equal?
   (correr "proc cuadrado = lambda(int x) {
              return (x * x);
            };
            proc aplicar = lambda(proc f, int n) {
              return f(n);
            };"
           "aplicar(cuadrado, 4);") 16)
  (check-equal?
   (correr "proc crear = lambda(int x) {
              return lambda(int y) {
                return (x + y);
              };
            };
            proc sumar = crear(10);"
           "sumar(5);") 15))

(test-case "return"
  (check-equal?
   (correr "" "return 10;") 10)
  (check-equal?
   (correr "proc f = lambda() { 1; 2; 3; };"
           "f();") 3)
  (check-equal?
   (correr "proc f = lambda() { 1; return 5; };"
           "f();") 5)
  (check-equal?
   (correr "proc f = lambda() {};"
           "f();") 'void)
  (check-exn exn:fail?
             (lambda ()
               (correr "" "return 1; 2;"))))

;; ---------------------------------------------------------------------------
;; Recursion
;; ---------------------------------------------------------------------------

(test-case "recursion"
  (define factorial
    "proc factorial = lambda(int n) {
       if (n <= 1) {
         return 1;
       } else {
         return (n * factorial((n - 1)));
       };
     };")
  (check-equal? (correr factorial "factorial(0);") 1)
  (check-equal? (correr factorial "factorial(1);") 1)
  (check-equal? (correr factorial "factorial(5);") 120))

(test-case "recursion mutua"
  (define procedimientos
    "proc par = lambda(int n) {
       if (n == 0) {
         return True;
       } else {
         return impar((n - 1));
       };
     };
     proc impar = lambda(int n) {
       if (n == 0) {
         return False;
       } else {
         return par((n - 1));
       };
     };")
  (check-equal? (correr procedimientos "par(6);") 'True)
  (check-equal? (correr procedimientos "impar(6);") 'False)
  (check-equal? (correr procedimientos "impar(5);") 'True))

(test-case "recursion local"
  (check-equal?
   (correr ""
           "LOCALS {
              proc factorial = lambda(int n) {
                if (n <= 1) {
                  return 1;
                } else {
                  return (n * factorial((n - 1)));
                };
              };
            } {
              factorial(5);
            };") 120))

(test-case "inicializacion de ambientes"
  (check-equal?
   (correr "int a = 10; int b = (a + 5);"
           "b;") 15)
  (check-exn exn:fail?
             (lambda ()
               (correr "int a = b; int b = 10;" "a;")))
  (check-exn exn:fail?
             (lambda ()
               (correr "int a = a;" "a;"))))

;; ---------------------------------------------------------------------------
;; Estructuras de control
;; ---------------------------------------------------------------------------

(test-case "if y else"
  (check-equal?
   (correr "" "if True { 10; } else { 20; };") 10)
  (check-equal?
   (correr "" "if False { 10; } else { 20; };") 20)
  (check-equal?
   (correr "" "if (5 > 2) { 10; } else { 20; };") 10)
  (check-equal?
   (correr "" "if 0 { 10; } else { 20; };") 20)
  (check-equal?
   (correr "" "if -5 { 10; } else { 20; };") 10)
  (check-equal?
   (correr "" "if True { 10; } else { (1 / 0); };") 10)
  (check-exn exn:fail?
             (lambda ()
               (correr "" "if \"hola\" { 1; } else { 2; };"))))

(test-case "switch"
  (check-equal?
   (correr ""
           "switch 2 {
              case 1: { 10; }
              case 2: { 20; }
              default: { 30; }
            };") 20)
  (check-equal?
   (correr ""
           "switch 5 {
              case 1: { 10; }
              default: { 30; }
            };") 30)
  (check-equal?
   (correr ""
           "switch \"verde\" {
              case \"rojo\": { 1; }
              case \"verde\": { 2; }
              default: { 3; }
            };") 2)
  (check-equal?
   (correr ""
           "switch True {
              case False: { 0; }
              case True: { 1; }
              default: { 2; }
            };") 1)
  (check-exn exn:fail?
             (lambda ()
               (correr ""
                       "switch True {
                          case 1: { 10; }
                          default: { 20; }
                        };"))))

(test-case "while"
  (check-equal?
   (correr "int i = 0;"
           "while (i < 5) {
              i -> (i + 1);
            };
            i;") 5)
  (check-equal?
   (correr "int i = 0;"
           "while False {
              i -> 10;
            };
            i;") 0)
  (check-equal?
   (correr "" "while False { 1; };") 'void)
  (check-exn exn:fail?
             (lambda ()
               (correr "" "while \"hola\" { 1; };"))))

(test-case "for"
  (check-equal?
   (correr "int i = 0; int suma = 0;"
           "for (i -> 1; (i <= 5); i -> (i + 1)) {
              suma -> (suma + i);
            };
            suma;") 15)
  (check-equal?
   (correr "int i = 0; int resultado = 1;"
           "for (i -> 1; (i <= 5); i -> (i + 1)) {
              resultado -> (resultado * i);
            };
            resultado;") 120)
  (check-equal?
   (correr "int i = 0;"
           "for (i -> 1; False; i -> (i + 1)) {
              i -> 10;
            };
            i;") 1)
  (check-equal?
   (correr "int i = 0;"
           "for (i -> 0; False; i -> (i + 1)) {
              i;
            };") 'void)
  (check-exn exn:fail?
             (lambda ()
               (correr "int i = 0;"
                       "for (i -> 0; \"hola\"; i -> (i + 1)) {
                          i;
                        };"))))

;; ---------------------------------------------------------------------------
;; Integracion con estructuras de datos y SAT
;; ---------------------------------------------------------------------------

(test-case "procedimientos con estructuras de datos"
  (check-equal?
   (correr "list<int> nums = (10, 20, 30);
            proc primero = lambda(list<int> xs) {
              return head(xs);
            };"
           "primero(nums);") 10)
  (check-equal?
   (correr "vector<int> nums = [10, 20, 30];
            proc modificar = lambda(vector<int> v) {
              set-vector(v, 0, 99);
              return v;
            };"
           "modificar(nums); nums;") "[99, 20, 30]")
  (check-equal?
   (correr "dict<string, int> d = {\"edad\": 20};
            proc modificar = lambda(dict<string, int> datos) {
              set-dict(datos, \"edad\", 25);
              return datos;
            };"
           "modificar(d); ref-dict(d, \"edad\");") 25))

(test-case "procedimientos con SAT"
  (check-equal?
   (correr "sat problema = FNC 2 ((1 or 2) and (-1));
            proc resolver = lambda(sat x) {
              return solve(x);
            };"
           "resolver(problema);")
   '(satisfactible (False True))))