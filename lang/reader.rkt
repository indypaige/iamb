#lang racket/base

(require racket/port
         syntax/strip-context
         "../parse.rkt")

(provide (rename-out [iamb-read read]
                     [iamb-read-syntax read-syntax]))

(define (iamb-read in)
  (syntax->datum (iamb-read-syntax #f in)))

(define (iamb-read-syntax src in)
  (define source (port->string in))
  (define forms (parse-program source))

  (strip-context
   #`(module iamb-module iamb/main
       #,@forms)))
