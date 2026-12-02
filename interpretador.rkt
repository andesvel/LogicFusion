#lang eopl

;; =============================================================================
;; LogicFusion - Proyecto final de Fundamentos de Lenguajes de Programación
;; Integrantes
;;   Hugart Andres Estrada Velasco      - 2610126
;;   Andrés Felipe Narváez Bolaños      - 2227685
;;   Martín Stivensson Álvarez Quintero - 2372233
;;   Andrés Mauricio Ramírez Rengifo    - (código por completar)
;; Repositorio: https://github.com/andesvel/LogicFusion
;;
;; =============================================================================

;; =============================================================================
;; Declaración de uso con IA
#|
- Propuesta de convenciones del lenguaje y del repositorio (README), cierre
  de ambigüedades del enunciado y configuración de GitHub (ramas, CI).
- Revisión del avance por secciones: señalamiento de errores puntuales
  (paréntesis, número de campos en cases, variantes inexistentes, orden de
  listas en el ambiente), sin entregar la corrección escrita.
- Reubicación de bloques de código ya escritos en su sección, sin cambiarlos.
- Ejemplos scan&parse de cada producción y pruebas automáticas en tests/
  (rackunit), escritos a partir de la gramática y la semántica definidas por
  el equipo.
- Pruebas de humo: ejecución del código ya escrito para verificar la carga
  del archivo y el resultado de programas cortos.
- Ninguna parte de la lógica del intérprete fue escrita por la IA: léxico,
  gramática, ambientes, evaluación y primitivas son autoría de los
  integrantes.
(por completar con el uso de cada integrante antes de la entrega)
|#
;; =============================================================================


;; -----------------------------------------------------------------------------
;; Auxiliares
;; -----------------------------------------------------------------------------

;; Acepta cualquier valor de Racket: el ambiente guarda números,
;; textos y cerraduras indistintamente
(define scheme-value? (lambda (v) #t))

;; Posición (desde 0) del primer elemento que cumple el predicado; #f si ninguno
(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls) #f)
      ((pred (car ls)) 0)
      (else (let ((list-index-r (list-index pred (cdr ls))))
              (if (number? list-index-r)
                (+ list-index-r 1)
                #f))))))

;; Devuelve la posición de un símbolo en una lista de símbolos, o #f si no está.
(define list-find-position
  (lambda (sym los)
    (list-index (lambda (sym1) (eqv? sym1 sym)) los)))

;; -----------------------------------------------------------------------------
;; Especificación léxica (fase 0)
;; -----------------------------------------------------------------------------

(define especificacion-lexica '(

    (espacio (whitespace) skip)
    (identificador (letter (arbno (or letter digit "_" "?"))) symbol)
    (texto ("\"" (arbno (not #\")) "\"") string)
    (entero (digit (arbno digit)) number)
    (entero ("-" digit (arbno digit)) number)
    (flotante (digit (arbno digit) "." digit (arbno digit)) number)
    (flotante ("-" digit (arbno digit) "." digit (arbno digit)) number)
    (comentario ("%" (arbno ( not #\newline ))) skip)
    (comentario ("#" (arbno ( not #\newline ))) skip)
    )
  )

;; -----------------------------------------------------------------------------
;; Especificación gramatical
;; Cada frente agrega sus producciones en su bloque comentado.
;; -----------------------------------------------------------------------------

;; Especificación gramatical
(define especificacion-gramatical '(

    ;; ---- Fase 0: estructura del programa ----
    ;;   GLOBALS { declaraciones } PROGRAM { proc main() { expresiones } }
    (programa ("GLOBALS" "{" (arbno declaracion ";") "}" "PROGRAM" "{" "proc" "main" "(" ")" "{" (arbno expresion ";") "}" "}") un-programa)

    ;; ---- Fase 0: expresiones básicas ----
    ;; Literales
    (expresion (entero) numero-lit) ;; expresion ::= entero
    (expresion (flotante) numero-lit) ;; expresion ::= flotante
    (expresion (texto) texto-lit) ;; expresion ::= texto
    ;; true y false
    (expresion ("True") true-lit)
    (expresion ("False") false-lit)

    ;; Identificador
    (expresion (identificador resto-identificador) var-exp) ;; expresion ::= identificador resto-identificador
    
    ;; Asignación con identificador
    (resto-identificador () sola-id) ;; resto-identificador ::= ε

    ;; Asignacion con expr -> expr
    (resto-identificador ("->" expresion) asignacion-id) ;; resto-identificador ::= -> expresion

    (expresion ("(" expresion resto-expresion ")") agrupacion-exp) ;; expresion ::= (expresion)
    (resto-expresion (primitiva-binaria expresion) primapp-bin-exp) ;; resto-expresion ::= expresion primitiva-binaria expresion
    (resto-expresion () sola-exp) ;; resto-expresion ::= expresion
    (resto-expresion ("," expresion (arbno "," expresion)) lista-exp) ;; resto-expresion ::= expresion, expresion, ...

    ;; Primitivas binarias
    (primitiva-binaria ("+") primitiva-sum)
    (primitiva-binaria ("-") primitiva-resta)
    (primitiva-binaria ("/") primitiva-div)
    (primitiva-binaria ("*") primitiva-multi)
    (primitiva-binaria (">") primitiva-mayor)
    (primitiva-binaria ("<") primitiva-menor)
    (primitiva-binaria (">=") primitiva-mayor-igual)
    (primitiva-binaria ("<=") primitiva-menor-igual)
    (primitiva-binaria ("!=") primitiva-diferente)
    (primitiva-binaria ("==") primitiva-comparador-igual)

    ;; ---- Persona 1: declaraciones y tipos ----
    ;; Declaración de la constante
    (declaracion
      ("const" tipo identificador "=" expresion) declaracion-const)

    ;; Declaraciones y tipos
    (declaracion
      (tipo identificador "=" expresion) declaracion-typed)
    (tipo ("int") tipo-int)
    (tipo ("float") tipo-float)
    (tipo ("string") tipo-string)
    (tipo ("bool") tipo-bool)
    (tipo ("void") tipo-void)

    ;; ---- Persona 1: LOCALS, BLOCK y print ----
    ;; Expresión LOCALS { declaraciones } { expresiones }
    (expresion
      ("LOCALS" "{" declaracion ";" (arbno declaracion ";") "}" "{" (arbno expresion ";") "}") locals-exp)

    ;; ---- Persona 1: primitivas de cadenas (longitud, concatenar) ----
    ;;(expresion (primitiva-unaria "("expresion")") primapp-un-exp) ;; expresion ::= primitiva-unaria (expresion)
    (expresion (primitiva-funcion "(" (separated-list expresion ",") ")") primapp-func-exp) ;; expresion ::= primitiva-funcion (expresion, ...)
    ;; Primitivas de función
    (primitiva-funcion ("concatenar") primitiva-concat)
    (primitiva-funcion ("longitud") primitiva-longitud)
    ;; Persona 4: Primitiva solve para SAT
    (primitiva-funcion ("solve") primitiva-solve)

    ;; --------------------------------------------------
    ;; Persona 4: SAT - Forma Normal Conjuntiva (FNC)
    ;; --------------------------------------------------
    ;; Tipo de dato SAT
    (tipo ("sat") tipo-sat)

    ;; Instancia SAT
    (expresion
      ("FNC" entero "(" clausula-sat
      (arbno "and" clausula-sat) ")")
      instancia-sat-exp)

    ;; Clausulas SAT
    (clausula-sat
      ("(" literal-sat (arbno "or" literal-sat) ")")
      clausula-sat-exp)

    ;; Literales positivos y negativos
    (literal-sat (entero) literal-sat-num)
    )
  )
;; -----------------------------------------------------------------------------
;; Parser e interfaz (fase 0)
;;   sllgen:make-define-datatypes, scan&parse, just-scan e interpretador
;;   No llamar a (interpretador) al cargar el archivo: las pruebas lo requieren.
;; -----------------------------------------------------------------------------


;; Genera los tipos de datos y predicados para el AST del lenguaje.
(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)

;; Lo que usan las pruebas de tests/.
(provide scan&parse just-scan evaluar-programa valor->salida)

;; scan&parse: <string> -> <programa>
(define scan&parse (sllgen:make-string-parser especificacion-lexica especificacion-gramatical))

;; just-scan: <string> -> <list<token>>
(define just-scan (sllgen:make-string-scanner especificacion-lexica especificacion-gramatical))

;; Interpretador: bucle de lectura-evaluación-impresión.
(define interpretador
  (sllgen:make-rep-loop "--> "
    (lambda (programa) (valor->salida (evaluar-programa programa)))
    (sllgen:make-stream-parser 
      especificacion-lexica especificacion-gramatical
    )
  )
)

;; valor->salida: <scheme-value> -> <number|string|boolean|list|void>
(define valor->salida
  (lambda (val)
    (cond ((eq? val sin-valor) 'void)
          ((number? val) val)
          ((string? val) val)
          ((boolean? val) (if val 'True 'False))
          ((list? val) (map valor->salida val))
          (else val))
  )
)

;; -----------------------------------------------------------------------------
;; Evaluación
;;   programa: carga GLOBALS, ejecuta main y retorna su resultado
;;   expresiones básicas, operaciones binarias y valor de verdad (0 es falso)
;;
;; Persona 1: declaraciones, asignación con ->, LOCALS, BLOCK y print
;; -----------------------------------------------------------------------------

;; Recibe un programa y devuelve el valor de su expresión.
;; evaluar-programa: <programa> -> <scheme-value>
(define evaluar-programa
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls body)
        (let ((env-con-globales (cargar-globales decls (extender-ambiente (ambiente-inicial)))))
          ;; si body es una lista de expresiones, se usa un loop para evaluarlas secuencialmente
          (if (null? body)
              sin-valor
              (let loop ((acc (evaluar-expresion (car body) env-con-globales))
                         (exps (cdr body)))
                (if (null? exps)
                    acc
                    (loop (evaluar-expresion (car exps) env-con-globales)
                          (cdr exps)
                    )
                )
              )
          )
        )
      )
    )
  )
)

;; cargar-globales: <declaraciones> <ambiente> -> <ambiente>
(define cargar-globales
  (lambda (decls env)
    (if (null? decls)
        env
        (let ((decl (car decls)))
          (cases declaracion decl
            (declaracion-const (tipo id exp)
              (let ((val (evaluar-expresion exp env)))
                (cargar-globales (cdr decls) (agregar-constante id tipo val env))
              )
            )
            (declaracion-typed (tipo id exp)
              (let ((val (evaluar-expresion exp env)))
                (cargar-globales (cdr decls) (agregar-variable id tipo val env))
              )
            )
          )
        )
    )
  )
)

;; --------------------------------------------------
;; Persona 4: Conversion de clausulas y literales SAT
;; --------------------------------------------------

;; Convierte un literal del AST a un numero entero
(define convertir-literal-sat
  (lambda (lit)
    (cases literal-sat lit
      (literal-sat-num (n) n))))

;; Convierte una clausula del AST a una lista de numeros
(define convertir-clausula-sat
  (lambda (clausula)
    (cases clausula-sat clausula
      (clausula-sat-exp (primer-literal otros-literales)
        (map convertir-literal-sat
             (cons primer-literal otros-literales))))))


;; --------------------------------------------------
;; Persona 4: Validaciones de instancias SAT
;; --------------------------------------------------

(define validar-instancia-sat
  (lambda (num-vars clausulas)

    ;; La cantidad de variables debe ser positiva
    (if (and (integer? num-vars) (> num-vars 0))
        #t
        (eopl:error 'validar-instancia-sat
                    "El numero de variables debe ser un entero positivo"))

    ;; Debe existir al menos una clausula
    (if (null? clausulas)
        (eopl:error 'validar-instancia-sat
                    "La instancia debe contener clausulas")
        #t)

    ;; Revisar todas las clausulas
    (for-each
      (lambda (clausula)

        (if (null? clausula)
            (eopl:error 'validar-instancia-sat
                        "Una clausula no puede estar vacia")
            #t)

        ;; Revisar los literales de cada clausula
        (for-each
          (lambda (literal)
            (if (and (integer? literal)
                     (not (= literal 0))
                     (<= (abs literal) num-vars))
                #t
                (eopl:error 'validar-instancia-sat
                            "Literal fuera de rango: ~s"
                            literal)))
          clausula))
      clausulas)

    #t))

;; --------------------------------------------------
;; Persona 4: Evaluacion de literales SAT
;; --------------------------------------------------

;; Evalua un literal segun los valores booleanos
;; asignados a las variables.

(define evaluar-literal-sat
  (lambda (literal asignacion)
    (let ((valor (list-ref asignacion
                           (- (abs literal) 1))))
      (if (> literal 0)
          valor
          (not valor)))))

;; --------------------------------------------------
;; Persona 4: Evaluacion de clausulas SAT
;; --------------------------------------------------

;; Una clausula es verdadera si al menos uno
;; de sus literales es verdadero.

(define evaluar-clausula-sat
  (lambda (clausula asignacion)
    (if (null? clausula)
        #f
        (if (evaluar-literal-sat (car clausula) asignacion)
            #t
            (evaluar-clausula-sat (cdr clausula) asignacion)))))

;; --------------------------------------------------
;; Persona 4: Evaluacion de formulas FNC
;; --------------------------------------------------

;; Una formula FNC es verdadera si todas
;; sus clausulas son verdaderas.

(define evaluar-formula-sat
  (lambda (clausulas asignacion)
    (if (null? clausulas)
        #t
        (if (evaluar-clausula-sat (car clausulas) asignacion)
            (evaluar-formula-sat (cdr clausulas) asignacion)
            #f))))

;; --------------------------------------------------
;; Persona 4: Generacion de asignaciones SAT
;; --------------------------------------------------

;; Genera todas las combinaciones de valores
;; booleanos para una cantidad de variables.

(define generar-asignaciones-sat
  (lambda (n)
    (if (= n 0)
        (list '())
        (let ((restantes (generar-asignaciones-sat (- n 1))))
          (append
            (map (lambda (asignacion)
                   (cons #f asignacion))
                 restantes)
            (map (lambda (asignacion)
                   (cons #t asignacion))
                 restantes))))))

;; --------------------------------------------------
;; Persona 4: Busqueda de solucion SAT
;; --------------------------------------------------

;; Busca una asignacion que satisfaga todas
;; las clausulas de una formula FNC.

(define buscar-solucion-sat
  (lambda (clausulas asignaciones)
    (if (null? asignaciones)
        #f
        (if (evaluar-formula-sat clausulas
                                (car asignaciones))
            (car asignaciones)
            (buscar-solucion-sat clausulas
                                 (cdr asignaciones))))))

;; --------------------------------------------------
;; Persona 4: Resolucion de instancias SAT
;; --------------------------------------------------

;; Recibe un valor SAT y busca una asignacion
;; que satisfaga todas sus clausulas.

(define resolver-instancia-sat
  (lambda (instancia)
    (if (valor-sat? instancia)
        (cases valor-sat instancia
          (instancia-sat-valor (num-vars clausulas)
            (let ((solucion
                   (buscar-solucion-sat
                     clausulas
                     (generar-asignaciones-sat num-vars))))
              (if solucion
                  (list 'satisfactible solucion)
                  (list 'insatisfactible '())))))
        (eopl:error 'solve
                    "El argumento debe ser una instancia SAT"))))


;; evaluar-expresion: <expresion> <ambiente> -> <scheme-value>
(define evaluar-expresion
  (lambda (exp env)
    (cases expresion exp
      (numero-lit (n) n)
      (texto-lit (t) (substring t 1 (- (string-length t) 1)))
      (true-lit () #t)
      (false-lit () #f)
      (var-exp (id resto)
          (cases resto-identificador resto
            (sola-id () (buscar-variable id env))
            (asignacion-id (exp-rhs)
              (let ((val2 (evaluar-expresion exp-rhs env)))
                (asignar-variable id val2 env)))))
                
      (agrupacion-exp (exp resto)
        (let ((val1 (evaluar-expresion exp env)))
          (cases resto-expresion resto
            (sola-exp () val1)
            (primapp-bin-exp (prim exp2)
              (let ((val2 (evaluar-expresion exp2 env)))
                (apply-primitiva-binaria val1 prim val2)))
            (lista-exp (exp2 exps)
              (cons val1 (cons (evaluar-expresion exp2 env) (map (lambda (e) (evaluar-expresion e env)) exps)))))))
              
      (primapp-func-exp (prim exps)
        (let ((vals (map (lambda (x) (evaluar-expresion x env)) exps)))
          (apply-primitiva-funcion prim vals)))
      (locals-exp (decl-first decls-rest exps)
        (let* ((all-decls (cons decl-first decls-rest))
               (env-local (cargar-globales all-decls
                                         (extender-ambiente env))))
          (let loop ((acc sin-valor)
                     (lst exps))
            (if (null? lst)
                acc
                (loop (evaluar-expresion (car lst) env-local)
                      (cdr lst))))))

      ;; ----------------------------------------------
      ;; Persona 4: Evaluacion de instancias SAT
      ;; ----------------------------------------------

      (instancia-sat-exp (num-vars primera-clausula otras-clausulas)
        (let ((clausulas
               (map convertir-clausula-sat
                    (cons primera-clausula otras-clausulas))))

          (validar-instancia-sat num-vars clausulas)

          (instancia-sat-valor num-vars clausulas))))))


;; -----------------------------------------------------------------------------
;; Ambientes y referencias (fase 0)
;;   cada binding guarda nombre, tipo, const? y referencia
;;   errores: variable inexistente, sin inicializar o repetida en el mismo ambiente
;; -----------------------------------------------------------------------------


(define-datatype reference reference?
  (a-ref (position integer?)
         (vec vector?)))

(define-datatype environment environment?
  (empty-env-record)
  (extended-env-record (syms list?)
                     (tipos list?)
                     (consts list?)
                     (vals vector?)
                     (env environment?)))

;; binding: <tipo> <constante?> <referencia> -> <binding>
(define-datatype binding binding?
  (un-binding (tipo tipo?)
           (const? boolean?)
            (ref reference?)))

;; binding-ref: <binding> -> <referencia>
(define binding-ref
  (lambda (b)
    (cases binding b
      (un-binding (tipo const? ref) ref)
    )
  )
)

;; binding-const?: <binding> -> <boolean>
(define binding-const?
  (lambda (b)
    (cases binding b
      (un-binding (tipo const? ref) const?)
    )
  )
)

;; binding-tipo: <binding> -> <tipo>
(define binding-tipo
  (lambda (b)
    (cases binding b
      (un-binding (tipo const? ref) tipo)
    )
  )
)

;; crear-ambiente: -> <ambiente>
(define crear-ambiente
  (lambda ()
    (empty-env-record)
  )
)

;; ambiente-inicial: -> <ambiente>
(define ambiente-inicial
  (lambda ()
    (crear-ambiente)
  )
)

;; Extiende env con un ambiente vacío, al que se agregan las declaraciones
(define extender-ambiente
  (lambda (env)
    (extended-env-record '() '() '() (vector) env)
  )
)

;; agregar-variable: <identificador> <tipo> <valor> <ambiente> -> <ambiente>
(define agregar-variable
  (lambda (id tipo val env)
    (agregar-binding id tipo #f val env)
  )
)

;; agregar-constante: <identificador> <tipo> <valor> <ambiente> -> <ambiente>
(define agregar-constante
  (lambda (id tipo val env)
    (agregar-binding id tipo #t val env)
  )
)

;; agregar-binding: <identificador> <tipo> <constante?> <valor> <ambiente> -> <ambiente>
(define agregar-binding
  (lambda (id tipo const? val env)
    (cases environment env
      (extended-env-record (syms tipos consts vals env-rest)
        (if (list-find-position id syms)
            (eopl:error "Variable ya declarada: " id)
            (extended-env-record (append syms (list id)) (append tipos (list tipo)) (append consts (list const?)) (list->vector (append (vector->list vals) (list val))) env-rest)
        )
      )
      (empty-env-record ()
        (eopl:error 'agregar-binding "No hay ambiente extendido para declarar ~s" id)
      )
    )
  )
)

;; apply-env-binding: <ambiente> <identificador> -> <binding>
(define apply-env-binding
  (lambda (env id)
    (cases environment env
      (empty-env-record ()
        #f)
      (extended-env-record (syms tipos consts vals env-rest)
        (let ((pos (list-find-position id syms)))
          (if pos
              (let ((tipo (list-ref tipos pos))
                    (const? (list-ref consts pos))
                    (ref (a-ref pos vals)))
                (un-binding tipo const? ref))
              (apply-env-binding env-rest id)))))))

;; buscar-variable: <identificador> <ambiente> -> <valor>
(define buscar-variable
  (lambda (id env)
    (let ((b (apply-env-binding env id)))
      (if b
          (primitive-deref (binding-ref b))
          (eopl:error "Variable no declarada: " id)
      )
    )
  )
)

;; asignar-variable: <identificador> <valor> <ambiente> -> <ambiente>
(define asignar-variable
  (lambda (id val env)
    (let ((binding (apply-env-binding env id)))
      (if binding
          (let ((ref (binding-ref binding))
                (is-const? (binding-const? binding))
                (tipo (binding-tipo binding)))
            (if is-const?
                (eopl:error "No se puede asignar a una constante: " id)
                (begin (primitive-setref! ref val) sin-valor)))
          (eopl:error "Variable no declarada: " id)
      )
    )
  )
)

;; primitive-deref: <reference> -> <scheme-value>
(define primitive-deref
  (lambda (ref)
    (cases reference ref
      (a-ref (pos vec)
             (vector-ref vec pos)))))

;; primitive-setref!: <reference> <scheme-value> -> void
(define primitive-setref!
  (lambda (ref val)
    (cases reference ref
      (a-ref (pos vec)
        (vector-set! vec pos val)))))

;; -----------------------------------------------------------------------------
;; Valores
;;   escalares, el valor interno "sin valor" y la impresión de valores
;; -----------------------------------------------------------------------------

;; --------------------------------------------------
;; Persona 4: Representacion interna de SAT
;; --------------------------------------------------

;; Una instancia SAT contiene la cantidad de variables
;; y una lista de clausulas.

(define-datatype valor-sat valor-sat?
  (instancia-sat-valor
    (num-vars integer?)
    (clausulas list?)))

;; un valor "sin valor"
(define sin-valor 'void)

;; valor->texto: <scheme-value> -> <string>
(define valor->texto
  (lambda (val)
    (cond
      ((number? val) (number->string val))
      ((string? val) val)
      ((list? val) (string-append "(" (string-join (map valor->texto val) ", ") ")"))
      ((boolean? val) (if val "True" "False"))
      ((eq? val sin-valor) "")
      (else (eopl:error "valor->texto: valor no soportado: " val))
    )
  )
)

;; auxiliar para unir una lista de cadenas con un separador
(define string-join
  (lambda (lst sep)
    (if (null? lst)
        ""
        (let loop ((acc (valor->texto (car lst)))
                   (rest (cdr lst)))
          (if (null? rest)
              acc
              (loop (string-append acc sep (car rest))
                    (cdr rest)))))))

;; -----------------------------------------------------------------------------
;; Tipos (Persona 1)
;;   validación al declarar, al asignar y al recibir parámetros
;;   la compatibilidad de tipos la usan también las Personas 2 y 3
;; -----------------------------------------------------------------------------


;; -----------------------------------------------------------------------------
;; Primitivas
;;   Fase 0: aritméticas y relacionales
;;   Persona 1: cadenas
;; -----------------------------------------------------------------------------

;; Recibe los dos valores ya evaluados y la primitiva; devuelve el resultado.
(define apply-primitiva-binaria
  (lambda (val1 prim val2)
    (cases primitiva-binaria prim
      (primitiva-sum () (+ val1 val2))
      (primitiva-resta () (- val1 val2))
      (primitiva-multi () (* val1 val2))
      (primitiva-div ()
        (if (zero? val2)
        (eopl:error 'division "No se puede dividir por cero")
        (if (and (integer? val1) (exact? val1) (integer? val2) (exact? val2))
          (quotient val1 val2)
          (/ val1 val2))))
      (primitiva-mayor () (> val1 val2))
      (primitiva-menor () (< val1 val2))
      (primitiva-mayor-igual () (>= val1 val2))
      (primitiva-menor-igual () (<= val1 val2))
      (primitiva-diferente ()
        (not (if (and (number? val1) (number? val2))
                 (= val1 val2)
                 (equal? val1 val2))))
      (primitiva-comparador-igual ()
        (if (and (number? val1) (number? val2))
            (= val1 val2)
            (equal? val1 val2)))
    )
  )
)


;; apply-primitiva-funcion: <primitiva-funcion> <list<scheme-value>> -> <scheme-value>
(define apply-primitiva-funcion
  (lambda (prim vals)
    (cases primitiva-funcion prim
      (primitiva-longitud ()
        (if (= (length vals) 1)
            (let ((arg (car vals)))
              (if (string? arg)
                  (string-length arg)
                  (eopl:error "longitud: argumento no es cadena: " arg)
              )
            )
            (eopl:error "longitud: número incorrecto de argumentos: " (length vals))
        )
      )
      (primitiva-concat ()
        (if (>= (length vals) 1)
            (let ((args (map (lambda (arg)
                               (if (string? arg)
                                   arg
                                   (eopl:error "concatenar: argumento no es cadena: " arg)
                               )
                             ) vals)))
              (apply string-append args)
            )
            (eopl:error "concatenar: número incorrecto de argumentos: " (length vals))
        )
      )
      ;; Persona 4: Primitiva solve
      (primitiva-solve ()
        (if (= (length vals) 1)
            (resolver-instancia-sat (car vals))
            (eopl:error 'solve
                        "solve debe recibir un argumento")))
    )
  )
)


;; -----------------------------------------------------------------------------
;; Ejemplos scan&parse de cada producción (requisito del enunciado)
;; -----------------------------------------------------------------------------

;; Escáner
(just-scan "x n_1 docente? i->1 % comentario")
(just-scan "10 -5 3.14 -0.5 \"hola mundo\" # otro comentario")

;; Programa
(scan&parse "GLOBALS { } PROGRAM { proc main() { } }")
(scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { x; } }")

;; Literales
(scan&parse "GLOBALS { } PROGRAM { proc main() { 10; -5; 3.14; -0.5; } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { \"hola\"; True; False; } }")

;; Identificador y asignación
(scan&parse "GLOBALS { int x = 1; } PROGRAM { proc main() { x; x -> 2; } }")

;; Agrupación, operaciones binarias y listas
(scan&parse "GLOBALS { } PROGRAM { proc main() { (5); ((1 + 2) * 3); } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { (1 - 2); (7 / 2); } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { (1 > 2); (1 < 2); (1 >= 2); (1 <= 2); } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { (1 == 1.0); (1 != 2); } }")
(scan&parse "GLOBALS { } PROGRAM { proc main() { (1, 2, 3); } }")

;; Declaraciones y tipos
(scan&parse "GLOBALS { int a = 1; float b = 2.5; string c = \"x\"; bool d = True; } PROGRAM { proc main() { a; } }")
(scan&parse "GLOBALS { const int MAX = 10; void v = 0; } PROGRAM { proc main() { MAX; } }")

;; LOCALS
(scan&parse "GLOBALS { } PROGRAM { proc main() { LOCALS { int a = 1; int b = (a + 1); } { (a + b); }; } }")

;; Funciones de cadenas
(scan&parse "GLOBALS { } PROGRAM { proc main() { longitud(\"hola\"); concatenar(\"a\", \"b\", \"c\"); } }")

;; --------------------------------------------------
;; Persona 4: Ejemplos scan&parse de SAT
;; --------------------------------------------------

;; Declaracion de tipo sat, FNC, clausulas y literales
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
  }")

;; Primitiva solve e instancia FNC como argumento
(scan&parse
 "GLOBALS { }
  PROGRAM {
    proc main() {
      solve(FNC 1 ((1)));
    }
  }")
