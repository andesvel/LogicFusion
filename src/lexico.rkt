#lang eopl

(define especificacion-lexica '(
    (espacio (whitespace) skip)
    (comentario ("%" (arbno ( not #\newline ))) skip)
    (comentario ("#" (arbno ( not #\newline ))) skip)
    (entero (digit (arbno digit)) number)
    (flotante (digit (arbno digit) "." digit (arbno digit)) number)
    (identificador (letter (arbno (or letter digit "_" "?"))) symbol)
    (texto ("\"" (arbno (not #\")) "\"") string)
    )
  )

(provide especificacion-lexica)
