#lang racket/base
;; Pruebas de integración: los programas de ejemplo del enunciado, escritos con
;; la sintaxis de LogicFusion (operaciones entre paréntesis y ; obligatorio).
;; Los ejemplos de SAT y de los adendos 5, 6 y 7 están en sat-test.rkt y
;; estructuras-test.rkt.

(require rackunit racket/runtime-path racket/port)

(define-runtime-path interpretador "../interpretador.rkt")

(define scan&parse (dynamic-require interpretador 'scan&parse))
(define evaluar-programa (dynamic-require interpretador 'evaluar-programa))
(define valor->salida (dynamic-require interpretador 'valor->salida))

;; Evalúa un programa completo y devuelve (resultado texto-impreso).
(define (ejecutar programa)
  (let* ((resultado #f)
         (impreso (with-output-to-string
                    (lambda ()
                      (set! resultado
                            (valor->salida (evaluar-programa (scan&parse programa))))))))
    (list resultado impreso)))

;; Solo el resultado, sin lo impreso.
(define (resultado programa)
  (car (ejecutar programa)))

;; Envuelve declaraciones y cuerpo en GLOBALS y main.
(define (programa globales cuerpo)
  (string-append "GLOBALS { " globales " } PROGRAM { proc main() { " cuerpo " } }"))

;; Sección 2.2.1, Definiciones: un GLOBALS con cada tipo de dato.
(define (ejemplo-definiciones cuerpo-main)
  (string-append
   "GLOBALS {
      int a = 10;
      float pi = 3.1415;
      string nombre = \"Robinson\";
      bool docente? = True;
      void sinTipo = 5;
      list<int> nums1 = (1, 2, 3);
      list<float> nums2 = (1.5, 2.3, 3.8);
      vector<int> nums3 = [1, 2, 3];
      vector<float> nums4 = [1.5, 2.3, 3.8];
      const int valor = 10;
      const float valor2 = 20;
      dict<string, int> edades = {\"Juan\": 25, \"Ana\": 30};
      dict<string, void> datos = {\"Nombre\": \"Juan\", \"Edad\": 40, \"Casado\": True};
      proc square = lambda (int x) {
        return (x * x);
      };
    } % End of Globals
    PROGRAM {
      proc main() { " cuerpo-main " }
    }"))

(test-case "definiciones: GLOBALS con todos los tipos"
  (check-equal? (resultado (ejemplo-definiciones "return square(a);")) 100)
  ;; const float valor2 = 20 se guarda como float
  (check-equal? (resultado (ejemplo-definiciones "(valor2, docente?, sinTipo);"))
                '(20.0 True 5)))

(test-case "BLOCK: ejemplo de square"
  (check-equal?
   (ejecutar
    "GLOBALS {
       int a = 10;
       proc square = lambda (int x) {
         return BLOCK {
           print(\"Funcion square\");
           (x * x);
         };
       };
     } % End of Globals
     PROGRAM {
       proc main() {
         return BLOCK {
           print(\"Bienvenidos a LogicFusion\");
           square(a);
         };
       }
     }")
   (list 100 "Bienvenidos a LogicFusion\nFuncion square\n")))

(test-case "LOCALS: ejemplo de triangle"
  (check-equal?
   (ejecutar
    "GLOBALS {
       float base = 10.5;
       proc triangle = lambda (float base, float height) {
         return LOCALS {
           float area = 0;
           float b = base;
           float h = height;
         } {
           print(\"Esta es la primera instruccion del cuerpo\");
           print(\"Esta es la segunda instruccion y la siguiente es la tercera\");
           area -> ((base * height) / 2);
           area;
         }; % end of locals returns the area
       }; % end of triangle
     } % End of Globals
     PROGRAM {
       proc main() {
         return triangle(base, 6.4);
       }
     }")
   (list 33.6 (string-append "Esta es la primera instruccion del cuerpo\n"
                             "Esta es la segunda instruccion y la siguiente es la tercera\n"))))

(test-case "LOCALS, for y while: ejemplo del factorial"
  (check-equal?
   (ejecutar
    "GLOBALS {
       int max_num = 5;
       proc factorial = lambda (int num) {
         return LOCALS {
           int result = 1;
           int i = 1;
         } {
           for (i -> 1; (i <= num); i -> (i + 1)) {
             result -> (result * i);
           };
           result; % Retorna el factorial
         }; % End of locals
       }; % End factorial
     } % End globals
     PROGRAM {
       proc main() {
         return LOCALS {
           int count = 1;
           int fact = 0;
         } {
           while (count <= max_num) {
             print(\"Cuenta: \", count);
             count -> (count + 1);
           };
           fact -> factorial(5);
           print(\"El factorial de 5 es: \", fact);
         }; % End of locals
       } % end of main
     } % end of Program")
   (list 'void (string-append "Cuenta: 1\nCuenta: 2\nCuenta: 3\nCuenta: 4\nCuenta: 5\n"
                              "El factorial de 5 es: 120\n"))))

(test-case "variables mutables e inmutables"
  (check-equal? (resultado (programa "int a = 5; bool b = False;" "a -> 9; b -> True; (a, b);"))
                '(9 True))
  (check-exn #rx"El valor True no es de tipo int"
             (lambda () (resultado (programa "int a = 5;" "a -> True;"))))
  (check-exn #rx"constante"
             (lambda () (resultado (programa "const float pi = 3.1415;" "pi -> 3.0;")))))

(test-case "if ... else (adendo 8.0.1)"
  (check-equal?
   (resultado (programa "int edad = 20;"
                        "if (edad >= 18) { \"Mayor de edad\"; } else { \"Menor de edad\"; };"))
   "Mayor de edad")
  (check-equal?
   (resultado (programa "int edad = 15;"
                        "if (edad < 13) {
                           \"Nino\";
                         } else {
                           if (edad < 18) { \"Adolescente\"; } else { \"Adulto\"; };
                         };"))
   "Adolescente"))

(test-case "switch (adendo 8.0.2)"
  (define (semaforo color)
    (programa (string-append "string color = \"" color "\";")
              "switch color {
                 case \"rojo\": { \"Detente\"; }
                 case \"amarillo\": { \"Precaucion\"; }
                 case \"verde\": { \"Sigue\"; }
                 default: { \"Color desconocido\"; }
               };"))
  (check-equal? (resultado (semaforo "rojo")) "Detente")
  (check-equal? (resultado (semaforo "verde")) "Sigue")
  (check-equal? (resultado (semaforo "azul")) "Color desconocido"))

(test-case "while (adendo 8.0.3)"
  (check-equal?
   (ejecutar (programa "int contador = 0;"
                       "while (contador < 5) {
                          print(\"Iteracion: \", contador);
                          contador -> (contador + 1);
                        };"))
   (list 'void "Iteracion: 0\nIteracion: 1\nIteracion: 2\nIteracion: 3\nIteracion: 4\n")))

(test-case "for (adendo 8.0.4)"
  (check-equal?
   (resultado (programa ""
                        "LOCALS {
                           int resultado = 1;
                           int i = 1;
                         } {
                           for (i -> 1; (i <= 5); i -> (i + 1)) {
                             resultado -> (resultado * i);
                           };
                           resultado;
                         };"))
   120))

(test-case "procedimientos y recursión (adendo 8.0.5 y 8.0.6)"
  (check-equal?
   (resultado (programa "proc cuadrado = lambda (int x) { return (x * x); };
                         int resultado = cuadrado(4);"
                        "resultado;"))
   16)
  (check-equal?
   (resultado (programa "proc factorial = lambda (int n) {
                           if (n <= 1) {
                             return 1;
                           } else {
                             return (n * factorial((n - 1)));
                           };
                         };
                         int resultado = factorial(5);"
                        "resultado;"))
   120))
