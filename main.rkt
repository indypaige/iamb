#lang racket

(require (for-syntax racket)
         "parse.rkt")

(define ($ a b)
  (a b))

(define (& a b)
  (b a))

(define (:: a b)
  (cons a b))

(define (== a b)
  (eq? a b))

(define (/= a b)
  (not (eq? a b)))

(define (<> a b)
  (string-append a b))

(provide (except-out (all-from-out racket)
                     #%module-begin)
         (rename-out [begin-program #%module-begin])
         $
         &
         ==
         /=
         ::
         <>)

(define-syntax-rule (begin-program body ...)
  (#%plain-module-begin body ...))
