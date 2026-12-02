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

    
    ;; ---- Persona 3: estructuras de datos ----
    ;; Tipos compuestos. Adentro va tipo otra vez, así que se pueden anidar:
    ;; dict<string, list<int>>
    (tipo ("list" "<" tipo ">") tipo-list)
    (tipo ("vector" "<" tipo ">") tipo-vector)
    (tipo ("dict" "<" tipo "," tipo ">") tipo-dict)

    ;; Literales. La lista (e1, e2, ...) ya la da lista-exp de la fase 0.
    (expresion ("empty") empty-lit)                                              ;; lista vacía
    (expresion ("[" (separated-list expresion ",") "]") vector-lit)              ;; [e1, e2, ...]
    (expresion ("{" (separated-list expresion ":" expresion ",") "}") dict-lit)  ;; {k1: v1, k2: v2, ...}

    ;; Primitivas de listas (adendo 5)
    (primitiva-funcion ("empty?") primitiva-empty?)
    (primitiva-funcion ("make-list") primitiva-make-list)
    (primitiva-funcion ("list?") primitiva-list?)
    (primitiva-funcion ("head") primitiva-head)
    (primitiva-funcion ("tail") primitiva-tail)
    (primitiva-funcion ("append") primitiva-append)
    (primitiva-funcion ("ref-list") primitiva-ref-list)
    (primitiva-funcion ("length") primitiva-length)

    ;; Primitivas de vectores (adendo 7)
    (primitiva-funcion ("vector?") primitiva-vector?)
    (primitiva-funcion ("make-vector") primitiva-make-vector)
    (primitiva-funcion ("ref-vector") primitiva-ref-vector)
    (primitiva-funcion ("set-vector") primitiva-set-vector)
    (primitiva-funcion ("append-vector") primitiva-append-vector)

    ;; delete-val-vector e insert-val-vector aceptan (...) y [...].
    ;; No pueden ser primitiva-funcion: SLLGEN es LL(1) y no admite dos
    ;; producciones que empiecen igual. Por eso tienen su propio no terminal.
    (expresion ("delete-val-vector" argumentos-vector) delete-val-vector-exp)
    (expresion ("insert-val-vector" argumentos-vector) insert-val-vector-exp)
    (argumentos-vector ("(" (separated-list expresion ",") ")") argumentos-parentesis)
    (argumentos-vector ("[" (separated-list expresion ",") "]") argumentos-corchetes)

    ;; Primitivas de diccionarios (adendo 6). Se aceptan los dos nombres
    ;; del enunciado (ver README).
    (primitiva-funcion ("dict?") primitiva-dict?)
    (primitiva-funcion ("create-dict") primitiva-create-dict)
    (primitiva-funcion ("make-dict") primitiva-create-dict)
    (primitiva-funcion ("ref-dict") primitiva-ref-dict)
    (primitiva-funcion ("set-dict") primitiva-set-dict)
    (primitiva-funcion ("append-dict") primitiva-set-dict)
    (primitiva-funcion ("keys") primitiva-keys)
    (primitiva-funcion ("keys-dict") primitiva-keys)
    (primitiva-funcion ("values") primitiva-values)
    (primitiva-funcion ("values-dict") primitiva-values)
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

          ;; Persona 3: vectores y diccionarios se muestran como texto: [1, 2] y {a: 1}
          ((vector-lf? val) (valor->texto val))
          ((dict-lf? val) (valor->texto val))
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
               (cargar-globales (cdr decls) (agregar-constante id tipo (ajustar-estructura tipo val) env))
              )
            )
            (declaracion-typed (tipo id exp)
              (let ((val (evaluar-expresion exp env)))
                (cargar-globales (cdr decls) (agregar-variable id tipo (ajustar-estructura tipo val) env))
              )
            )
          )
        )
    )
  )
)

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

      ;; Persona 3: literales de estructuras. Nacen sin tipo y lo reciben
      ;; al declararse (ver ajustar-valor-a-tipo).
      (empty-lit () '())
      (vector-lit (exps)
        (crear-vector (map (lambda (e) (evaluar-expresion e env)) exps)))
      (dict-lit (claves-exps valores-exps)
        (crear-dict (map (lambda (e) (evaluar-expresion e env)) claves-exps)
                    (map (lambda (e) (evaluar-expresion e env)) valores-exps)))
      (delete-val-vector-exp (args)
        (let ((vals (evaluar-argumentos-vector args env)))
          (if (= (length vals) 2)
              (vector-eliminar! (car vals) (cadr vals))
              (eopl:error 'delete-val-vector "Se esperaban 2 argumentos (v, pos), llegaron ~s" (length vals)))))
      (insert-val-vector-exp (args)
        (let ((vals (evaluar-argumentos-vector args env)))
          (if (= (length vals) 3)
              (vector-insertar! (car vals) (cadr vals) (caddr vals))
              (eopl:error 'insert-val-vector "Se esperaban 3 argumentos (v, pos, val), llegaron ~s" (length vals)))))    
      (locals-exp (decl-first decls-rest exps)
        (let* ((all-decls (cons decl-first decls-rest))
               (env-local (cargar-globales all-decls (extender-ambiente env))))
          (let loop ((acc sin-valor)
                     (lst exps))
            (if (null? lst)
                acc
                (loop (evaluar-expresion (car lst) env-local)
                      (cdr lst)))))))))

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
                (begin (primitive-setref! ref (ajustar-estructura tipo val)) sin-valor)))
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

;; un valor "sin valor"
(define sin-valor 'void)

;; valor->texto: <scheme-value> -> <string>
(define valor->texto
  (lambda (val)
    (cond
      ((number? val) (number->string val))
      ((string? val) val)
      ((list? val) (string-append "(" (string-join (map valor->texto val) ", ") ")"))

      ;; Persona 3
      ((vector-lf? val) (string-append "[" (string-join (map valor->texto (vector-elementos val)) ", ") "]"))
      ((dict-lf? val)
        (string-append "{"
                       (string-join (map (lambda (par)
                                           (string-append (valor->texto (car par)) ": " (valor->texto (cdr par))))
                                         (dict-pares val))
                                    ", ")
                       "}"))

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

      ;; Persona 3: listas
      (primitiva-empty? () (lista-vacia? (car (argumentos 'empty? 1 vals))))
      (primitiva-make-list () (apply lista-agregar (argumentos 'make-list 2 vals)))
      (primitiva-list? () (list? (car (argumentos 'list? 1 vals))))
      (primitiva-head () (lista-head (car (argumentos 'head 1 vals))))
      (primitiva-tail () (lista-tail (car (argumentos 'tail 1 vals))))
      (primitiva-append () (apply lista-append (argumentos 'append 2 vals)))
      (primitiva-ref-list () (apply lista-ref (argumentos 'ref-list 2 vals)))
      (primitiva-length () (lista-length (car (argumentos 'length 1 vals))))
      ;; Persona 3: vectores
      (primitiva-vector? () (vector-lf? (car (argumentos 'vector? 1 vals))))
      (primitiva-make-vector () (vector-crear-tamano (car (argumentos 'make-vector 1 vals))))
      (primitiva-ref-vector () (apply vector-ref-lf (argumentos 'ref-vector 2 vals)))
      (primitiva-set-vector () (apply vector-set-lf! (argumentos 'set-vector 3 vals)))
      (primitiva-append-vector () (apply vector-agregar! (argumentos 'append-vector 2 vals)))
      ;; Persona 3: diccionarios
      (primitiva-dict? () (dict-lf? (car (argumentos 'dict? 1 vals))))
      (primitiva-create-dict () (begin (argumentos 'create-dict 0 vals) (crear-dict '() '())))
      (primitiva-ref-dict () (apply dict-ref (argumentos 'ref-dict 2 vals)))
      (primitiva-set-dict () (apply dict-set! (argumentos 'set-dict 3 vals)))
      (primitiva-keys () (dict-claves (car (argumentos 'keys 1 vals))))
      (primitiva-values () (dict-valores (car (argumentos 'values 1 vals))))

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
