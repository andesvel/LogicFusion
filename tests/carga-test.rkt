#lang racket/base
;; Verifica que interpretador.rkt carga sin errores.
;; Las pruebas de comportamiento van en archivos aparte, uno por frente.

(require rackunit racket/runtime-path)

(define-runtime-path interpretador "../interpretador.rkt")

(test-not-exn "interpretador.rkt carga"
              (lambda () (dynamic-require interpretador #f)))
