#lang eopl

;; =============================================================================
;; LogicFusion - Proyecto final de Fundamentos de Lenguajes de Programación
;; Integrantes
;;   Hugart Andres Estrada Velasco      - 2610126
;;   Andrés Felipe Narváez Bolaños      - 2227685
;;   Martín Stivensson Álvarez Quintero - 2372233
;;   Andrés Mauricio Ramírez Rengifo    - 1926987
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
- Ejemplos scan&parse y pruebas automáticas con rackunit (usadas durante el
  desarrollo) de la base común y del frente de variables y tipos, escritos
  a partir de la gramática y la semántica definidas por el equipo.
- Pruebas de humo: ejecución del código ya escrito para verificar la carga
  del archivo y el resultado de programas cortos.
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
;; Especificación léxica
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

(define especificacion-gramatical '(

    ;; ---- Fase 0: estructura del programa ----
    ;;   GLOBALS { declaraciones } PROGRAM { proc main() { expresiones } }
    (programa ("GLOBALS" "{" (arbno declaracion ";") "}" "PROGRAM" "{" "proc" "main" "(" ")" "{" cuerpo "}" "}")un-programa)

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
    
    ;; Solo el identificador: valor de la variable
    (resto-identificador () sola-id) ;; resto-identificador ::= ε

    ;; Asignación: identificador -> expresion
    (resto-identificador ("->" expresion) asignacion-id) ;; resto-identificador ::= -> expresion

    ;; Paréntesis: agrupación (e), operación (e1 op e2) o lista (e1, e2, ...)
    (expresion ("(" expresion resto-expresion ")") agrupacion-exp) ;; expresion ::= ( expresion resto-expresion )
    (resto-expresion (primitiva-binaria expresion) primapp-bin-exp) ;; resto-expresion ::= primitiva-binaria expresion
    (resto-expresion () sola-exp) ;; resto-expresion ::= ε
    (resto-expresion ("," expresion (arbno "," expresion)) lista-exp) ;; resto-expresion ::= , expresion {, expresion}*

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
    ;; Agregadas para la sustentación: módulo, <> (alias de !=) y lógicas.
    ;; El módulo es "mod" porque % ya marca comentarios en el léxico.
    (primitiva-binaria ("mod") primitiva-mod)
    (primitiva-binaria ("<>") primitiva-diferente)
    (primitiva-binaria ("and") primitiva-and)
    (primitiva-binaria ("or") primitiva-or)

    ;; ---- Andrés Estrada: declaraciones y tipos ----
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

    ;; ---- Andrés Estrada: LOCALS, BLOCK y print ----
    ;; Expresión LOCALS { declaraciones } { expresiones }
    (expresion
      ("LOCALS" "{" declaracion ";" (arbno declaracion ";") "}" "{" (arbno expresion ";") "}") locals-exp)

    ;; Expresión BLOCK { expresiones }: al menos una expresión, retorna la última
    (expresion
      ("BLOCK" "{" expresion ";" (arbno expresion ";") "}") block-exp)

    ;; ---- Andrés Estrada: primitivas de cadenas (longitud, concatenar) ----
    (expresion (primitiva-funcion "(" (separated-list expresion ",") ")") primapp-func-exp) ;; expresion ::= primitiva-funcion (expresion, ...)
    ;; Primitivas de función
    (primitiva-funcion ("concatenar") primitiva-concat)
    (primitiva-funcion ("longitud") primitiva-longitud)
    ;; print(e1, e2, ...) y not(e)
    (primitiva-funcion ("print") primitiva-print)
    (primitiva-funcion ("not") primitiva-not)
    
    ;; ---- Andrés Narváez: procedimientos y control ----

    (tipo ("proc") tipo-proc)
    
    (parametro (tipo identificador) parametro-tipado)

    (expresion
      ("lambda" "(" (separated-list parametro ",") ")"
               "{" cuerpo "}")
      lambda-exp)

    (resto-identificador
      ("(" (separated-list expresion ",") ")")
      llamada-id)

    (cuerpo
      ((arbno expresion ";") retorno)
      cuerpo-exp)

    (retorno () sin-retorno)

    (retorno ("return" expresion ";") con-retorno)

    (expresion
      ("if" expresion "{" cuerpo "}"
       "else" "{" cuerpo "}")
      if-exp)

    (expresion
      ("switch" expresion "{"
        (arbno caso-switch)
        "default" ":" "{" cuerpo "}" "}")
      switch-exp)

    (caso-switch
      ("case" expresion ":" "{" cuerpo "}")
      un-caso)

    (expresion
     ("while" expresion "{"
       (arbno expresion ";") "}")
     while-exp)

    (expresion
      ("for" "(" expresion ";" expresion ";" expresion ")"
       "{" (arbno expresion ";") "}")
      for-exp)

    
    ;; ---- Martín Álvarez: estructuras de datos ----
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
    ;; del enunciado (ver README). make-dict además recibe pares clave, valor.
    (primitiva-funcion ("dict?") primitiva-dict?)
    (primitiva-funcion ("create-dict") primitiva-create-dict)
    (primitiva-funcion ("make-dict") primitiva-make-dict)
    (primitiva-funcion ("ref-dict") primitiva-ref-dict)
    (primitiva-funcion ("set-dict") primitiva-set-dict)
    (primitiva-funcion ("append-dict") primitiva-set-dict)
    (primitiva-funcion ("keys") primitiva-keys)
    (primitiva-funcion ("keys-dict") primitiva-keys)
    (primitiva-funcion ("values") primitiva-values)
    (primitiva-funcion ("values-dict") primitiva-values)

    ;; --------------------------------------------------
    ;; Andrés Ramírez: SAT - Forma Normal Conjuntiva (FNC)
    ;; --------------------------------------------------
    ;; Tipo de dato SAT
    (tipo ("sat") tipo-sat)

    ;; Andrés Ramírez: Primitiva solve para SAT
    (primitiva-funcion ("solve") primitiva-solve)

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
;; -----------------------------------------------------------------------------


;; Genera los tipos de datos y predicados para el AST del lenguaje.
(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)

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

;; -----------------------------------------------------------------------------
;; Evaluación
;;   programa: carga GLOBALS, ejecuta main y retorna su resultado
;;   expresiones básicas, operaciones binarias y valor de verdad (0 es falso)
;;
;; Andrés Estrada: declaraciones, asignación con ->, LOCALS y BLOCK
;; -----------------------------------------------------------------------------

;; Recibe un programa y devuelve el valor de su expresión.
;; evaluar-programa: <programa> -> <scheme-value>
(define evaluar-programa
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls body)
        (let ((env-con-globales
                (cargar-globales
                  decls
                  (extender-ambiente
                    (ambiente-inicial)
                    )
                  )
                )
              )
          (evaluar-cuerpo body env-con-globales)
          )
        )
      )
    )
  )

;; cargar-globales: <declaraciones> <ambiente> -> <ambiente>
(define cargar-globales
  (lambda (decls env)
    (let ((env-completo
           (let reservar ((resto decls) (amb env))
             (if (null? resto)
                 amb
                 (cases declaracion (car resto)
                   (declaracion-const (tipo id exp)
                     (reservar
                       (cdr resto)
                       (agregar-constante
                         id tipo sin-inicializar amb)))
                   (declaracion-typed (tipo id exp)
                     (reservar
                       (cdr resto)
                       (agregar-variable
                         id tipo sin-inicializar amb))))))))

      (let inicializar ((resto decls))
        (if (null? resto)
            env-completo
            (begin
              (cases declaracion (car resto)
                (declaracion-const (tipo id exp)
                  (let ((val
                         (evaluar-expresion exp env-completo)))
                    (primitive-setref!
                      (binding-ref
                        (apply-env-binding env-completo id))
                      (ajustar-a-tipo-declarado tipo val))))

                (declaracion-typed (tipo id exp)
                  (let ((val
                         (evaluar-expresion exp env-completo)))
                    (primitive-setref!
                      (binding-ref
                        (apply-env-binding env-completo id))
                      (ajustar-a-tipo-declarado tipo val)))))
              (inicializar (cdr resto))))))))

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
          (sola-id ()
            (buscar-variable id env))

          (asignacion-id (exp-rhs)
            (let ((val2 (evaluar-expresion exp-rhs env)))
              (asignar-variable id val2 env)))

          (llamada-id (args)
            (let* ((proc (buscar-variable id env))
                   (vals
                     (map
                       (lambda (e)
                         (evaluar-expresion e env))
                       args)))
              (aplicar-procedimiento proc vals)))))

      (agrupacion-exp (exp resto)
        (let ((val1 (evaluar-expresion exp env)))
          (cases resto-expresion resto
            (sola-exp () val1)
            (primapp-bin-exp (prim exp2)
              (evaluar-binaria val1 prim exp2 env))
            (lista-exp (exp2 exps)
              (cons val1 (cons (evaluar-expresion exp2 env) (map (lambda (e) (evaluar-expresion e env)) exps)))))))
              
      (primapp-func-exp (prim exps)
        (let ((vals (map (lambda (x) (evaluar-expresion x env)) exps)))
          (apply-primitiva-funcion prim vals)))

      ;; BLOCK usa el mismo ambiente: no crea variables
      (block-exp (exp-first exps-rest)
        (evaluar-secuencia (cons exp-first exps-rest) env))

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

      ;; Andrés Narváez: Procedimientos y control

      (lambda-exp (params body)
        (clausura params body env))

      (if-exp (condicion entonces si-no)
        (if (valor-verdad?
              (evaluar-expresion condicion env))
            (evaluar-cuerpo entonces env)
            (evaluar-cuerpo si-no env)))

      (switch-exp (exp casos defecto)
        (evaluar-switch
          (evaluar-expresion exp env)
          casos
          defecto
          env))

      (while-exp (condicion exps)
        (evaluar-while condicion exps env))

      (for-exp (inicio condicion actualizacion exps)
        (evaluar-for
          inicio
          condicion
          actualizacion
          exps
          env))

      ;; Martín Álvarez: literales de estructuras. Nacen sin tipo y lo reciben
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

      ;; ----------------------------------------------
      ;; Andrés Ramírez: Evaluacion de instancias SAT
      ;; ----------------------------------------------

      (instancia-sat-exp (num-vars primera-clausula otras-clausulas)
        (let ((clausulas
               (map convertir-clausula-sat
                    (cons primera-clausula otras-clausulas))))

          (validar-instancia-sat num-vars clausulas)

          (instancia-sat-valor num-vars clausulas))))))


;; -----------------------------------------------------------------------------
;; Ambientes y referencias
;;   cada binding guarda nombre, tipo, const? y referencia
;;   errores: variable inexistente, sin inicializar o repetida en el mismo ambiente
;; -----------------------------------------------------------------------------

(define sin-inicializar 'sin-inicializar)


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
          (let ((val
                  (primitive-deref
                    (binding-ref b))))
            (if (eq? val sin-inicializar)
                (eopl:error 'buscar-variable
                  "Variable sin inicializar: ~s" id)
                val))
          (eopl:error 'buscar-variable
            "Variable no declarada: ~s" id)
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

            (cond
              (is-const?
                (eopl:error 'asignar-variable
                  "No se puede asignar a una constante: ~s"
                  id))

              ((eq? (primitive-deref ref) sin-inicializar)
                (eopl:error 'asignar-variable
                  "Variable sin inicializar: ~s" id))

              (else
                (begin
                  (primitive-setref!
                    ref
                    (ajustar-a-tipo-declarado tipo val))
                  sin-valor))))

          (eopl:error 'asignar-variable
            "Variable no declarada: ~s" id)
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

;; valor->salida: <scheme-value> -> <number|string|boolean|list|void>
(define valor->salida
  (lambda (val)
    (cond ((eq? val sin-valor) 'void)
          ((number? val) val)
          ((string? val) val)
          ((boolean? val) (if val 'True 'False))
          ((list? val) (map valor->salida val))
          ((procedimiento-lf? val) "<proc>")

          ;; Martín Álvarez: vectores y diccionarios se muestran como texto: [1, 2] y {a: 1}
          ((vector-lf? val) (valor->texto val))
          ((dict-lf? val) (valor->texto val))
          ;; Instancias SAT: FNC 2 ((1 or 2) and (-1 or -2))
          ((valor-sat? val) (valor->texto val))
          (else val))
  )
)

;; valor->texto: <scheme-value> -> <string>
(define valor->texto
  (lambda (val)
    (cond
      ((number? val) (number->string val))
      ((string? val) val)
      ((list? val) (string-append "(" (string-join (map valor->texto val) ", ") ")"))

      ;; Martín Álvarez
      ((vector-lf? val) (string-append "[" (string-join (map valor->texto (vector-elementos val)) ", ") "]"))
      ((dict-lf? val)
        (string-append "{"
                       (string-join (map (lambda (par)
                                           (string-append (valor->texto (car par)) ": " (valor->texto (cdr par))))
                                         (dict-pares val))
                                    ", ")
                       "}"))

      ((boolean? val) (if val "True" "False"))
      ((procedimiento-lf? val) "<proc>")
      ((eq? val sin-valor) "")
      ;; Resultado de solve: satisfactible / insatisfactible
      ((symbol? val) (symbol->string val))
      ;; Instancias SAT: FNC 2 ((1 or 2) and (-1 or -2))
      ((valor-sat? val)
        (cases valor-sat val
          (instancia-sat-valor (n clausulas)
            (string-append
              "FNC " (number->string n) " ("
              (string-join
                (map (lambda (c)
                       (string-append "(" (string-join (map number->string c) " or ") ")"))
                     clausulas)
                " and ")
              ")"))))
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

;; valor->mensaje: <scheme-value> -> <string>
;; Como valor->texto, pero para mensajes de error: los textos van entre
;; comillas ("hola" frente a hola) y la ausencia de valor se ve como void.
(define valor->mensaje
  (lambda (val)
    (cond
      ((string? val) (string-append "\"" val "\""))
      ((eq? val sin-valor) "void")
      (else (valor->texto val)))))

;; -----------------------------------------------------------------------------
;; Tipos (Andrés Estrada)
;;   validación al declarar, al asignar y al recibir parámetros
;;   la compatibilidad de tipos la usan también Andrés Narváez y Martín Álvarez
;; -----------------------------------------------------------------------------

;; ajustar-a-tipo-declarado: <tipo> <scheme-value> -> <scheme-value>
;; Se llama al declarar y al asignar. Valida val con el tipo declarado, sea
;; simple o compuesto, y devuelve el valor que se guarda (int -> float).
(define ajustar-a-tipo-declarado
  (lambda (t val)
    (ajustar-valor-a-tipo (tipo->sexp t) val)))

;; -----------------------------------------------------------------------------
;; Primitivas
;;   Fase 0: aritméticas y relacionales
;;   Sustentación: mod, <>, and, or (con cortocircuito), not y print
;;   Andrés Estrada: cadenas
;;   Martín Álvarez: listas, vectores y diccionarios (sus auxiliares están en
;;   la sección de estructuras de datos)
;;   Andrés Ramírez: solve
;; -----------------------------------------------------------------------------

;; evaluar-binaria: <scheme-value> <primitiva-binaria> <expresion> <ambiente> -> <scheme-value>
;; and y or cortocircuitan: el segundo operando solo se evalúa si hace falta.
(define evaluar-binaria
  (lambda (val1 prim exp2 env)
    (cases primitiva-binaria prim
      (primitiva-and ()
        (if (eq? val1 #f)
            #f
            (apply-primitiva-binaria val1 prim (evaluar-expresion exp2 env))))
      (primitiva-or ()
        (if (eq? val1 #t)
            #t
            (apply-primitiva-binaria val1 prim (evaluar-expresion exp2 env))))
      (else
        (apply-primitiva-binaria val1 prim (evaluar-expresion exp2 env))))))

;; verificar-numeros: <symbol> <scheme-value> <scheme-value> -> <boolean>
;; mod solo opera números (int o float).
(define verificar-numeros
  (lambda (nombre val1 val2)
    (if (and (number? val1) (number? val2))
        #t
        (eopl:error nombre "Se esperaban dos números: ~a y ~a"
                    (valor->mensaje val1) (valor->mensaje val2)))))

;; comparar: <symbol> <procedure> <scheme-value> <scheme-value> -> <boolean>
;; >, <, >=, <= comparan dos números (int o float) o dos bool, con False < True.
;; Mezclar bool con número da error, porque son tipos distintos.
(define comparar
  (lambda (nombre op val1 val2)
    (cond
      ((and (number? val1) (number? val2)) (op val1 val2))
      ((and (boolean? val1) (boolean? val2)) (op (if val1 1 0) (if val2 1 0)))
      (else (eopl:error nombre "Se esperaban dos números o dos booleanos: ~a y ~a"
                        (valor->mensaje val1) (valor->mensaje val2))))))

;; apply-primitiva-binaria: <scheme-value> <primitiva-binaria> <scheme-value> -> <scheme-value>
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
      ;; a mod b = a - b * piso(a / b); sirve para int y para float
      (primitiva-mod ()
        (begin
          (verificar-numeros 'mod val1 val2)
          (if (zero? val2)
              (eopl:error 'mod "No se puede calcular el módulo con cero")
              (- val1 (* val2 (floor (/ val1 val2)))))))
      (primitiva-and ()
        (if (and (boolean? val1) (boolean? val2))
            (and val1 val2)
            (eopl:error 'and "Se esperaban dos booleanos: ~a y ~a" (valor->mensaje val1) (valor->mensaje val2))))
      (primitiva-or ()
        (if (and (boolean? val1) (boolean? val2))
            (or val1 val2)
            (eopl:error 'or "Se esperaban dos booleanos: ~a y ~a" (valor->mensaje val1) (valor->mensaje val2))))
      (primitiva-mayor () (comparar '> > val1 val2))
      (primitiva-menor () (comparar '< < val1 val2))
      (primitiva-mayor-igual () (comparar '>= >= val1 val2))
      (primitiva-menor-igual () (comparar '<= <= val1 val2))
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
      ;; Andrés Estrada: cadenas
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
      ;; print: muestra los argumentos en una línea y no retorna valor
      (primitiva-print ()
        (begin
          (for-each (lambda (v) (display (valor->texto v))) vals)
          (newline)
          sin-valor))
      (primitiva-not ()
        (let ((v (car (argumentos 'not 1 vals))))
          (if (boolean? v)
              (not v)
              (eopl:error 'not "Se esperaba un booleano: ~a" (valor->mensaje v)))))

      ;; Martín Álvarez: listas
      (primitiva-empty? () (lista-vacia? (car (argumentos 'empty? 1 vals))))
      (primitiva-make-list () (apply lista-agregar (argumentos 'make-list 2 vals)))
      (primitiva-list? () (list? (car (argumentos 'list? 1 vals))))
      (primitiva-head () (lista-head (car (argumentos 'head 1 vals))))
      (primitiva-tail () (lista-tail (car (argumentos 'tail 1 vals))))
      (primitiva-append () (apply lista-append (argumentos 'append 2 vals)))
      (primitiva-ref-list () (apply lista-ref (argumentos 'ref-list 2 vals)))
      (primitiva-length () (lista-length (car (argumentos 'length 1 vals))))
      ;; Martín Álvarez: vectores
      (primitiva-vector? () (vector-lf? (car (argumentos 'vector? 1 vals))))
      (primitiva-make-vector () (vector-crear-tamano (car (argumentos 'make-vector 1 vals))))
      (primitiva-ref-vector () (apply vector-ref-lf (argumentos 'ref-vector 2 vals)))
      (primitiva-set-vector () (apply vector-set-lf! (argumentos 'set-vector 3 vals)))
      (primitiva-append-vector () (apply vector-agregar! (argumentos 'append-vector 2 vals)))
      ;; Martín Álvarez: diccionarios
      (primitiva-dict? () (dict-lf? (car (argumentos 'dict? 1 vals))))
      (primitiva-create-dict () (begin (argumentos 'create-dict 0 vals) (crear-dict '() '())))
      (primitiva-make-dict () (crear-dict-pares vals))
      (primitiva-ref-dict () (apply dict-ref (argumentos 'ref-dict 2 vals)))
      (primitiva-set-dict () (apply dict-set! (argumentos 'set-dict 3 vals)))
      (primitiva-keys () (dict-claves (car (argumentos 'keys 1 vals))))
      (primitiva-values () (dict-valores (car (argumentos 'values 1 vals))))

      ;; Andrés Ramírez: Primitiva solve
      (primitiva-solve ()
        (if (= (length vals) 1)
            (resolver-instancia-sat (car vals))
            (eopl:error 'solve
                        "solve debe recibir un argumento")))
    )
  )
)

;; -----------------------------------------------------------------------------
;; Procedimientos y control (Andrés Narváez)
;;   clausuras, paso de parámetros, recursión, if, switch, while y for
;; -----------------------------------------------------------------------------

;; Andrés Narváez: Representacion de procedimientos

(define-datatype procedimiento-lf procedimiento-lf?
  (clausura
    (parametros list?)
    (body cuerpo?)
    (env environment?)))

(define evaluar-secuencia
  (lambda (exps env)
    (let loop ((resto exps)
               (ultimo sin-valor))
      (if (null? resto)
          ultimo
          (loop
            (cdr resto)
            (evaluar-expresion (car resto) env))))))

(define evaluar-cuerpo
  (lambda (body env)
    (cases cuerpo body
      (cuerpo-exp (exps ret)
        (let ((ultimo (evaluar-secuencia exps env)))
          (cases retorno ret
            (sin-retorno () ultimo)
            (con-retorno (exp)
              (evaluar-expresion exp env))))))))

(define ligar-parametros
  (lambda (params vals env)
    (if (null? params)
        env
        (cases parametro (car params)
          (parametro-tipado (tipo id)
            (let ((val
                    (ajustar-valor-a-tipo
                      (tipo->sexp tipo)
                      (car vals))))
              (ligar-parametros
                (cdr params)
                (cdr vals)
                (agregar-variable id tipo val env))))))))

(define aplicar-procedimiento
  (lambda (proc vals)
    (if (not (procedimiento-lf? proc))
        (eopl:error 'llamada
          "El valor no es un procedimiento")
        (cases procedimiento-lf proc
          (clausura (params body env-declaracion)
            (if (= (length params) (length vals))
                (evaluar-cuerpo
                  body
                  (ligar-parametros
                    params
                    vals
                    (extender-ambiente env-declaracion)))
                (eopl:error 'llamada
                  "Se esperaban ~s argumentos y llegaron ~s"
                  (length params)
                  (length vals))))))))
(define valor-verdad?
  (lambda (val)
    (cond
      ((boolean? val) val)
      ((number? val) (not (zero? val)))
      (else
        (eopl:error 'condicion
          "Se esperaba un numero o booleano, llego ~s"
          val)))))

(define coinciden-switch?
  (lambda (a b)
    (cond
      ((and (number? a) (number? b))
       (= a b))

      ((and (boolean? a) (boolean? b))
       (eqv? a b))

      ((and (string? a) (string? b))
       (string=? a b))

      ((or (and (boolean? a) (number? b))
           (and (number? a) (boolean? b)))
       (eopl:error 'switch
         "No se puede comparar un booleano con un numero"))

      ((and (or (number? a) (boolean? a) (string? a))
            (or (number? b) (boolean? b) (string? b)))
       #f)

      (else
        (eopl:error 'switch
          "Solo se comparan numeros, booleanos y cadenas")))))

(define evaluar-switch
  (lambda (val casos defecto env)
    (if (null? casos)
        (evaluar-cuerpo defecto env)
        (cases caso-switch (car casos)
          (un-caso (exp body)
            (if (coinciden-switch?
                  val
                  (evaluar-expresion exp env))
                (evaluar-cuerpo body env)
                (evaluar-switch
                  val
                  (cdr casos)
                  defecto
                  env)))))))

(define evaluar-while
  (lambda (condicion exps env)
    (if (valor-verdad?
          (evaluar-expresion condicion env))
        (begin
          (evaluar-secuencia exps env)
          (evaluar-while condicion exps env))
        sin-valor)))

(define evaluar-for
  (lambda (inicio condicion actualizacion exps env)
    (evaluar-expresion inicio env)
    (let loop ()
      (if (valor-verdad?
            (evaluar-expresion condicion env))
          (begin
            (evaluar-secuencia exps env)
            (evaluar-expresion actualizacion env)
            (loop))
          sin-valor))))

;; -----------------------------------------------------------------------------
;; Estructuras de datos (Martín Álvarez)
;;   listas: listas de Racket, inmutables (adendo 5)
;;   vectores y diccionarios: datos propios con su tipo y contenido mutable
;;   (adendos 6 y 7)
;; -----------------------------------------------------------------------------

;; Celda: vector de Racket de una posición. Los campos de define-datatype no
;; se pueden modificar, así que lo que cambia (el tipo, que se recibe al
;; declarar, y el contenido) se guarda en una celda, como las referencias.
(define nueva-celda (lambda (v) (vector v)))
(define celda-valor (lambda (c) (vector-ref c 0)))
(define celda-cambiar! (lambda (c v) (vector-set! c 0 v)))

;; vector-lf: tipo de los elementos (#f mientras no lo tenga) y lista de elementos
;; dict-lf: (tipo-clave . tipo-valor) (#f mientras no lo tenga) y lista de pares
;;          (clave . valor) en orden de inserción
(define-datatype estructura estructura?
  (un-vector (tipo vector?)
             (elementos vector?))
  (un-dict (tipos vector?)
           (pares vector?)))

;; vector-lf?: <scheme-value> -> <boolean>
(define vector-lf?
  (lambda (v)
    (and (estructura? v)
         (cases estructura v
           (un-vector (tipo elementos) #t)
           (un-dict (tipos pares) #f)))))

;; dict-lf?: <scheme-value> -> <boolean>
(define dict-lf?
  (lambda (v)
    (and (estructura? v)
         (cases estructura v
           (un-vector (tipo elementos) #f)
           (un-dict (tipos pares) #t)))))

;; crear-vector: <list<scheme-value>> -> <vector-lf>
(define crear-vector
  (lambda (elems)
    (un-vector (nueva-celda #f) (nueva-celda elems))))

;; crear-dict: <list<clave>> <list<valor>> -> <dict-lf>
;; Las claves deben ser únicas.
(define crear-dict
  (lambda (claves valores)
    (let loop ((ks claves) (vs valores) (pares '()))
      (cond
        ((null? ks) (un-dict (nueva-celda #f) (nueva-celda (reverse pares))))
        ((assoc (car ks) pares) (eopl:error 'dict "Clave repetida: ~s" (car ks)))
        (else (loop (cdr ks) (cdr vs) (cons (cons (car ks) (car vs)) pares)))))))

;; crear-dict-pares: <list> -> <dict-lf>
;; make-dict(k1, v1, k2, v2, ...) crea el diccionario con esos pares, en orden.
;; Sin argumentos crea uno vacío, igual que create-dict().
(define crear-dict-pares
  (lambda (vals)
    (let loop ((resto vals) (claves '()) (valores '()))
      (cond
        ((null? resto) (crear-dict (reverse claves) (reverse valores)))
        ((null? (cdr resto))
         (eopl:error 'make-dict "Falta el valor de la clave ~a" (valor->mensaje (car resto))))
        (else (loop (cddr resto) (cons (car resto) claves) (cons (cadr resto) valores)))))))

;; Accesores. Validan que el valor sea del tipo de estructura esperado.
(define verificar-vector
  (lambda (nombre v)
    (if (vector-lf? v) v (eopl:error nombre "Se esperaba un vector y llegó ~s" v))))

(define verificar-dict
  (lambda (nombre d)
    (if (dict-lf? d) d (eopl:error nombre "Se esperaba un diccionario y llegó ~s" d))))

(define vector-celda-tipo
  (lambda (v) (cases estructura v (un-vector (tipo elementos) tipo) (un-dict (tipos pares) #f))))
(define vector-celda-elementos
  (lambda (v) (cases estructura v (un-vector (tipo elementos) elementos) (un-dict (tipos pares) #f))))
(define dict-celda-tipos
  (lambda (d) (cases estructura d (un-vector (tipo elementos) #f) (un-dict (tipos pares) tipos))))
(define dict-celda-pares
  (lambda (d) (cases estructura d (un-vector (tipo elementos) #f) (un-dict (tipos pares) pares))))

(define vector-elementos (lambda (v) (celda-valor (vector-celda-elementos v))))
(define vector-tipo (lambda (v) (celda-valor (vector-celda-tipo v))))
(define dict-pares (lambda (d) (celda-valor (dict-celda-pares d))))
(define dict-tipos (lambda (d) (celda-valor (dict-celda-tipos d))))

;; argumentos: <symbol> <number> <list> -> <list>
;; Verifica la cantidad de argumentos de una primitiva y los devuelve.
(define argumentos
  (lambda (nombre n vals)
    (if (= (length vals) n)
        vals
        (eopl:error nombre "Se esperaban ~s argumentos y llegaron ~s" n (length vals)))))

;; posicion-valida: <symbol> <scheme-value> <number> -> <number>
;; pos debe ser un entero entre 0 y limite - 1.
(define posicion-valida
  (lambda (nombre pos limite)
    (if (and (integer? pos) (exact? pos) (>= pos 0) (< pos limite))
        pos
        (eopl:error nombre "Posición fuera de rango: ~s (tamaño ~s)" pos limite))))

;; Auxiliares de listas de Racket por posición
(define quitar-en
  (lambda (lst pos)
    (if (= pos 0) (cdr lst) (cons (car lst) (quitar-en (cdr lst) (- pos 1))))))

(define insertar-en
  (lambda (lst pos val)
    (if (= pos 0) (cons val lst) (cons (car lst) (insertar-en (cdr lst) (- pos 1) val)))))

(define cambiar-en
  (lambda (lst pos val)
    (if (= pos 0) (cons val (cdr lst)) (cons (car lst) (cambiar-en (cdr lst) (- pos 1) val)))))

;; ---- Tipos de las estructuras ----

;; tipo->sexp: <tipo> -> <s-expression>
;; Pasa el tipo del árbol a una forma fácil de comparar con equal?:
;; int, float, ..., (list T), (vector T), (dict K V)
(define tipo->sexp
  (lambda (t)
    (cases tipo t
      (tipo-int () 'int)
      (tipo-float () 'float)
      (tipo-string () 'string)
      (tipo-bool () 'bool)
      (tipo-void () 'void)
      (tipo-sat () 'sat)
      (tipo-proc () 'proc)
      (tipo-list (t1) (list 'list (tipo->sexp t1)))
      (tipo-vector (t1) (list 'vector (tipo->sexp t1)))
      (tipo-dict (t1 t2) (list 'dict (tipo->sexp t1) (tipo->sexp t2))))))

;; ajustar-valor-a-tipo: <s-expression> <scheme-value> -> <scheme-value>
;; Verifica que val sea del tipo t y devuelve el valor que se guarda:
;;   - un int en una posición float se convierte a float (como float x = 20)
;;   - un vector o diccionario sin tipo lo recibe aquí
;;   - void acepta cualquier valor
(define ajustar-valor-a-tipo
  (lambda (t val)
    (cond
      ((eq? t 'void) val)
      ((eq? t 'int)
        (if (and (integer? val) (exact? val)) val (error-tipo t val)))
      ((eq? t 'float)
        (if (real? val) (exact->inexact val) (error-tipo t val)))
      ((eq? t 'string)
        (if (string? val) val (error-tipo t val)))
      ((eq? t 'bool)
        (if (boolean? val) val (error-tipo t val)))
      ((eq? t 'sat)
        (if (valor-sat? val) val (error-tipo t val)))
      ((eq? t 'proc)
        (if (procedimiento-lf? val)
         val
        (error-tipo t val)))
      ((eq? (car t) 'list)
        (if (list? val)
            (map (lambda (e) (ajustar-valor-a-tipo (cadr t) e)) val)
            (error-tipo t val)))
      ((eq? (car t) 'vector)
        (if (vector-lf? val) (ajustar-vector (cadr t) val) (error-tipo t val)))
      ((eq? (car t) 'dict)
        (if (dict-lf? val) (ajustar-dict (cadr t) (caddr t) val) (error-tipo t val)))
      (else (error-tipo t val)))))

;; ajustar-vector: <s-expression> <vector-lf> -> <vector-lf>
;; Si el vector ya tiene tipo, debe ser el mismo. Si no, valida sus elementos,
;; reemplaza las posiciones vacías de make-vector por el valor inicial del
;; tipo y le asigna el tipo. Se modifica el mismo objeto.
(define ajustar-vector
  (lambda (t-elem v)
    (let ((actual (vector-tipo v)))
      (cond
        ((not actual)
          (celda-cambiar! (vector-celda-elementos v)
                          (map (lambda (e) (ajustar-elemento t-elem e)) (vector-elementos v)))
          (celda-cambiar! (vector-celda-tipo v) t-elem)
          v)
        ((equal? actual t-elem) v)
        (else (eopl:error 'tipos "Se esperaba vector<~s> y llegó vector<~s>" t-elem actual))))))

;; ajustar-dict: <s-expression> <s-expression> <dict-lf> -> <dict-lf>
(define ajustar-dict
  (lambda (t-clave t-valor d)
    (let ((actual (dict-tipos d)))
      (cond
        ((not actual)
          (celda-cambiar! (dict-celda-pares d)
                          (map (lambda (par)
                                 (cons (ajustar-valor-a-tipo t-clave (car par))
                                       (ajustar-valor-a-tipo t-valor (cdr par))))
                               (dict-pares d)))
          (celda-cambiar! (dict-celda-tipos d) (cons t-clave t-valor))
          d)
        ((equal? actual (cons t-clave t-valor)) d)
        (else (eopl:error 'tipos "Se esperaba dict<~s, ~s> y llegó dict<~s, ~s>"
                          t-clave t-valor (car actual) (cdr actual)))))))

;; ajustar-elemento: como ajustar-valor-a-tipo, pero una posición vacía
;; (creada por make-vector) toma el valor inicial del tipo.
(define ajustar-elemento
  (lambda (t val)
    (if (eq? val sin-valor)
        (valor-inicial t)
        (ajustar-valor-a-tipo t val))))

;; valor-inicial: <s-expression> -> <scheme-value>
;; Valor con que make-vector llena sus posiciones según el tipo declarado.
;; sat y proc no tienen un valor inicial natural (una instancia FNC necesita
;; variables y cláusulas, un proc necesita cuerpo), así que es un error:
;; esos vectores se crean con el literal [...] o con append-vector.
(define valor-inicial
  (lambda (t)
    (cond
      ((eq? t 'int) 0)
      ((eq? t 'float) 0.0)
      ((eq? t 'string) "")
      ((eq? t 'bool) #f)
      ((eq? t 'void) sin-valor)
      ((not (pair? t))
        (eopl:error 'make-vector
                    "El tipo ~s no tiene valor inicial; use el literal [...] o append-vector"
                    t))
      ((eq? (car t) 'list) '())
      ((eq? (car t) 'vector) (ajustar-vector (cadr t) (crear-vector '())))
      (else (ajustar-dict (cadr t) (caddr t) (crear-dict '() '()))))))

;; tipo->texto: <s-expression> -> <string>
;; Escribe el tipo como en LogicFusion: (dict string (list int)) da
;; dict<string, list<int>>
(define tipo->texto
  (lambda (t)
    (if (pair? t)
        (string-append (symbol->string (car t))
                       "<" (string-join (map tipo->texto (cdr t)) ", ") ">")
        (symbol->string t))))

;; error-tipo: <s-expression> <scheme-value> -> error
(define error-tipo
  (lambda (t val)
    (eopl:error 'tipos "El valor ~a no es de tipo ~a"
                (valor->mensaje val)
                (tipo->texto t))))

;; ---- Listas (adendo 5) ----
;; Son listas de Racket: ninguna operación modifica la lista original.

;; verificar-lista: <symbol> <scheme-value> -> <list>
(define verificar-lista
  (lambda (nombre lst)
    (if (list? lst) lst (eopl:error nombre "Se esperaba una lista y llegó ~s" lst))))

;; lista-vacia?: True solo con la lista vacía (README)
(define lista-vacia?
  (lambda (v) (null? v)))

;; clase: <scheme-value> -> <symbol>
;; Tipo del valor en tiempo de ejecución, para comparar elementos de listas.
(define clase
  (lambda (v)
    (cond
      ((and (integer? v) (exact? v)) 'int)
      ((real? v) 'float)
      ((string? v) 'string)
      ((boolean? v) 'bool)
      ((list? v) 'list)
      ((vector-lf? v) 'vector)
      ((dict-lf? v) 'dict)
      (else 'otro))))

;; clase-de-lista: <list> -> <symbol|#f>
;; Clase común de los elementos, o #f si está vacía o mezcla tipos
;; (una list<void> puede mezclarlos).
(define clase-de-lista
  (lambda (lst)
    (if (null? lst)
        #f
        (let ((c (clase (car lst))))
          (if (todos-de-clase? c (cdr lst)) c #f)))))

;; todos-de-clase?: <symbol> <list> -> <boolean>
(define todos-de-clase?
  (lambda (c lst)
    (cond
      ((null? lst) #t)
      ((eq? (clase (car lst)) c) (todos-de-clase? c (cdr lst)))
      (else #f))))

;; verificar-mismo-tipo: los elementos que se combinan deben ser del mismo
;; tipo. Las listas no guardan su tipo, así que se compara la clase de los
;; elementos cuando ambas partes son homogéneas.
(define verificar-mismo-tipo
  (lambda (nombre c1 c2)
    (if (and c1 c2 (not (eq? c1 c2)))
        (eopl:error nombre "Los elementos deben ser del mismo tipo: ~s y ~s" c1 c2)
        #t)))

;; lista-agregar (make-list): agrega elem al inicio de lst
(define lista-agregar
  (lambda (elem lst)
    (verificar-lista 'make-list lst)
    (verificar-mismo-tipo 'make-list (clase elem) (clase-de-lista lst))
    (cons elem lst)))

;; lista-head: primer elemento. Error con lista vacía.
(define lista-head
  (lambda (lst)
    (verificar-lista 'head lst)
    (if (null? lst) (eopl:error 'head "La lista está vacía") (car lst))))

;; lista-tail: lista sin el primer elemento. Error con lista vacía.
(define lista-tail
  (lambda (lst)
    (verificar-lista 'tail lst)
    (if (null? lst) (eopl:error 'tail "La lista está vacía") (cdr lst))))

;; lista-append: nueva lista con los elementos de ambas
(define lista-append
  (lambda (l1 l2)
    (verificar-lista 'append l1)
    (verificar-lista 'append l2)
    (verificar-mismo-tipo 'append (clase-de-lista l1) (clase-de-lista l2))
    (append l1 l2)))

;; lista-ref (ref-list): elemento en la posición pos, desde 0
(define lista-ref
  (lambda (lst pos)
    (verificar-lista 'ref-list lst)
    (list-ref lst (posicion-valida 'ref-list pos (length lst)))))

;; lista-length (length): cantidad de elementos
(define lista-length
  (lambda (lst)
    (length (verificar-lista 'length lst))))

;; ---- Vectores (adendo 7) ----
;; Las operaciones que modifican cambian el mismo objeto y retornan void.

;; ajustar-a-vector: valida val con el tipo de elementos del vector, si ya lo tiene
(define ajustar-a-vector
  (lambda (v val)
    (let ((t (vector-tipo v)))
      (if t (ajustar-valor-a-tipo t val) val))))

;; vector-crear-tamano (make-vector): vector de n posiciones vacías. Al
;; declararse, toman el valor inicial del tipo (0, 0.0, "", False...).
(define vector-crear-tamano
  (lambda (n)
    (if (and (integer? n) (exact? n) (>= n 0))
        (crear-vector (let loop ((i 0)) (if (= i n) '() (cons sin-valor (loop (+ i 1))))))
        (eopl:error 'make-vector "El tamaño debe ser un entero no negativo: ~s" n))))

;; vector-ref-lf (ref-vector)
(define vector-ref-lf
  (lambda (v pos)
    (verificar-vector 'ref-vector v)
    (let ((elems (vector-elementos v)))
      (list-ref elems (posicion-valida 'ref-vector pos (length elems))))))

;; vector-set-lf! (set-vector)
(define vector-set-lf!
  (lambda (v pos val)
    (verificar-vector 'set-vector v)
    (let ((elems (vector-elementos v)))
      (posicion-valida 'set-vector pos (length elems))
      (celda-cambiar! (vector-celda-elementos v) (cambiar-en elems pos (ajustar-a-vector v val)))
      sin-valor)))

;; vector-agregar! (append-vector): agrega val al final
(define vector-agregar!
  (lambda (v val)
    (verificar-vector 'append-vector v)
    (celda-cambiar! (vector-celda-elementos v)
                    (append (vector-elementos v) (list (ajustar-a-vector v val))))
    sin-valor))

;; vector-eliminar! (delete-val-vector): quita la posición pos; los elementos
;; de la derecha se corren una posición a la izquierda
(define vector-eliminar!
  (lambda (v pos)
    (verificar-vector 'delete-val-vector v)
    (let ((elems (vector-elementos v)))
      (posicion-valida 'delete-val-vector pos (length elems))
      (celda-cambiar! (vector-celda-elementos v) (quitar-en elems pos))
      sin-valor)))

;; vector-insertar! (insert-val-vector): inserta val en pos; los elementos
;; desde pos se corren una posición a la derecha. pos puede ser el tamaño
;; del vector, para insertar al final.
(define vector-insertar!
  (lambda (v pos val)
    (verificar-vector 'insert-val-vector v)
    (let ((elems (vector-elementos v)))
      (posicion-valida 'insert-val-vector pos (+ (length elems) 1))
      (celda-cambiar! (vector-celda-elementos v) (insertar-en elems pos (ajustar-a-vector v val)))
      sin-valor)))

;; evaluar-argumentos-vector: <argumentos-vector> <ambiente> -> <list>
;; Evalúa los argumentos de delete-val-vector e insert-val-vector, vengan
;; con (...) o con [...].
(define evaluar-argumentos-vector
  (lambda (args env)
    (cases argumentos-vector args
      (argumentos-parentesis (exps) (map (lambda (e) (evaluar-expresion e env)) exps))
      (argumentos-corchetes (exps) (map (lambda (e) (evaluar-expresion e env)) exps)))))

;; ---- Diccionarios (adendo 6) ----

;; dict-ref (ref-dict): valor de la clave. Error si no existe.
(define dict-ref
  (lambda (d clave)
    (verificar-dict 'ref-dict d)
    (let ((par (assoc clave (dict-pares d))))
      (if par (cdr par) (eopl:error 'ref-dict "La clave no existe: ~s" clave)))))

;; dict-set! (set-dict, append-dict): agrega la clave o cambia su valor.
;; Si el diccionario ya tiene tipo, la clave y el valor deben respetarlo.
(define dict-set!
  (lambda (d clave valor)
    (verificar-dict 'set-dict d)
    (let* ((tipos (dict-tipos d))
           (k (if tipos (ajustar-valor-a-tipo (car tipos) clave) clave))
           (v (if tipos (ajustar-valor-a-tipo (cdr tipos) valor) valor))
           (pares (dict-pares d)))
      (celda-cambiar! (dict-celda-pares d)
                      (if (assoc k pares)
                          (map (lambda (par) (if (equal? (car par) k) (cons k v) par)) pares)
                          (append pares (list (cons k v)))))
      sin-valor)))

;; dict-claves (keys, keys-dict): lista de claves en orden de inserción
(define dict-claves
  (lambda (d)
    (map car (dict-pares (verificar-dict 'keys d)))))

;; dict-valores (values, values-dict): lista de valores en el mismo orden
(define dict-valores
  (lambda (d)
    (map cdr (dict-pares (verificar-dict 'values d)))))

;; --------------------------------------------------
;; Andrés Ramírez: Representacion interna de SAT
;; --------------------------------------------------

;; Una instancia SAT contiene la cantidad de variables
;; y una lista de clausulas.

(define-datatype valor-sat valor-sat?
  (instancia-sat-valor
    (num-vars integer?)
    (clausulas list?)))

;; --------------------------------------------------
;; Andrés Ramírez: Conversion de clausulas y literales SAT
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
;; Andrés Ramírez: Validaciones de instancias SAT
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
;; Andrés Ramírez: Evaluacion de literales SAT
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
;; Andrés Ramírez: Evaluacion de clausulas SAT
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
;; Andrés Ramírez: Evaluacion de formulas FNC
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
;; Andrés Ramírez: Generacion de asignaciones SAT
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
;; Andrés Ramírez: Busqueda de solucion SAT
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
;; Andrés Ramírez: Resolucion de instancias SAT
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

;; BLOCK
(scan&parse "GLOBALS { } PROGRAM { proc main() { return BLOCK { print(\"hola\"); (1 + 2); }; } }")

;; Funciones de cadenas
(scan&parse "GLOBALS { } PROGRAM { proc main() { longitud(\"hola\"); concatenar(\"a\", \"b\", \"c\"); } }")

;; mod, <>, and, or, not y print
(scan&parse "GLOBALS { } PROGRAM { proc main() { (7 mod 2); (1 <> 2); (True and False); (True or False); not(True); print(\"x: \", 1); } }")

;; Andrés Narváez: Ejemplos de procedimientos y control

;; Declaracion e invocacion de procedimientos

(scan&parse
  "GLOBALS {
     proc f = lambda(int x) {
       return (x + 1);
     };
   }
   PROGRAM {
     proc main() {
       f(2);
     }
   }")

;; Condicional if/else

(scan&parse
  "GLOBALS {}
   PROGRAM {
     proc main() {
       if True {
         return 1;
       } else {
         2;
       };
     }
   }")

;; Switch

(scan&parse
  "GLOBALS {}
   PROGRAM {
     proc main() {
       switch 2 {
         case 1: {
           10;
         }
         default: {
           20;
         }
       };
     }
   }")

;; While

(scan&parse
  "GLOBALS {
     int i = 0;
   }
   PROGRAM {
     proc main() {
       while (i < 3) {
         i -> (i + 1);
       };
     }
   }")

;; For

(scan&parse
  "GLOBALS {
     int i = 0;
   }
   PROGRAM {
     proc main() {
       for (i -> 0; (i < 3); i -> (i + 1)) {
         i;
       };
     }
   }")

;; Tipos compuestos y literales de estructuras (Martín Álvarez)
(scan&parse "GLOBALS { list<int> a = (1, 2, 3); list<float> b = empty; vector<int> v = [1, 2]; vector<float> w = []; } PROGRAM { proc main() { a; } }")
(scan&parse "GLOBALS { dict<string, int> d = {\"Juan\": 25, \"Ana\": 30}; dict<string, list<int>> e = {}; } PROGRAM { proc main() { d; } }")

;; Primitivas de listas
(scan&parse "GLOBALS { list<int> nums = (10, 20, 30); } PROGRAM { proc main() { empty?(nums); make-list(1, empty); list?(nums); head(nums); tail(nums); append(nums, nums); ref-list(nums, 1); length(nums); } }")

;; Primitivas de vectores
(scan&parse "GLOBALS { vector<int> v = make-vector(3); } PROGRAM { proc main() { vector?(v); ref-vector(v, 0); set-vector(v, 0, 5); append-vector(v, 40); } }")
(scan&parse "GLOBALS { vector<int> v = [10, 20, 30, 40]; } PROGRAM { proc main() { delete-val-vector(v, 1); delete-val-vector[v, 0]; insert-val-vector(v, 1, -5); insert-val-vector[v, 0, 7]; } }")

;; Primitivas de diccionarios
(scan&parse "GLOBALS { dict<string, int> d = create-dict(); dict<string, int> e = make-dict(); } PROGRAM { proc main() { dict?(d); set-dict(d, \"edad\", 34); append-dict(d, \"a\", 1); ref-dict(d, \"edad\"); keys(d); keys-dict(d); values(d); values-dict(d); } }")

;; --------------------------------------------------
;; Andrés Ramírez: Ejemplos scan&parse de SAT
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

;; Arranque del interpretador.
(interpretador)
