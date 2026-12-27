#lang racket

(require megaparsack/combinator
         megaparsack/text
         data/applicative
         syntax/srcloc
         data/functor
         megaparsack
         data/monad)

(define (match/p p)
  (do [box <- (lookahead/p (syntax-box/p p))]
      [chars <- (repeat/p (or (srcloc-span (syntax-box-srcloc box)) 0)
                          any-char/p)]
      (pure (list (apply string chars) (syntax-box-datum box)))))

(define (recognize/p p)
  (map first (match/p p)))

(define alnum/p (or/p letter/p digit/p))

(define upper/p
  (satisfy/p char-upper-case?))

(define symbols '(#\! #\# #\$ #\%
                  #\^ #\& #\* #\-
                  #\+ #\\ #\> #\<
                  #\| #\~ #\. #\/
                  #\=))

(define symbols/c
  (cons #\: symbols))

(define op-table
  (hash "+" '(10 left)
        "-" '(10 left)
        "*" '(20 left)
        "/" '(20 left)
        "$" '(0 right)
        "==" '(5 left)
        "<>" '(5 right)))

(define hspace/p
  (many/p
   (or/p
    (char/p #\tab)
    (char/p #\space))))

(define aspace/p
  (many/p space/p))

(define (spaced/p p)
  (do [x <- p]
      hspace/p
      (pure x)))

(define (lexeme/p p)
  (do [x <- p]
      aspace/p
      (pure x)))

(define (between/p p #:lhs lhs #:rhs [rhs lhs])
  (do (lexeme/p (char/p lhs))
      [x <- p]
      (char/p rhs)
      (pure x)))

(define (backticks/p p)
  (between/p p #:lhs #\`))

(define (brackets/p p)
  (between/p p
             #:lhs #\[
             #:rhs #\]))

(define (parens/p p)
  (between/p p
             #:lhs #\(
             #:rhs #\)))

(define (join-syntax a lst b)
  (datum->syntax #f lst (build-source-location-syntax a b)))

(define (join-vector a b)
  (datum->syntax #f (list b a) (build-source-location-vector b a)))

(define (name->keyword n)
  (string->keyword
   (symbol->string
    (syntax-e n))))

(define (symbol-downcase s)
  (string->symbol
   (string-downcase
    (symbol->string
     (syntax-e s)))))

(define (format-param param)
  (match param
    [(cons name #t) (list (name->keyword name) name)]
    [(cons name #f) (list name)]
    [(cons name expr) (list (name->keyword name)
                            #`[#,name #,expr])]))

(define (format-arg arg)
  (match arg
    [(cons name #f) (list name)]
    [(cons name expr) (list (name->keyword name) expr)]))

(define (ne? x y)
  (not (eq? x y)))

(define esc/p
  (let ([escapes
         '((#\b . #\backspace)
           (#\n . #\newline)
           (#\r . #\return)
           (#\v . #\vtab)
           (#\f . #\page)
           (#\t . #\tab)
           (#\0 . #\nul)
           (#\" . #\")
           (#\' . #\')
           (#\\ . #\\))])
    (do (char/p #\\)
        (apply or/p
               (for/list ([x (in-list escapes)])
                 (do (char/p (car x))
                     (pure (cdr x))))))))

(define (till-eof/p p)
  (do [x <- p]
      eof/p
      (pure x)))

(define blank/p
  (many/p (char-in/p " \t\r\n")))

(define (top/p p)
  (do [x <- p]
      blank/p
      (pure x)))

(define reserved
  '("let" "in" "|" "data" "match" "with" "->" "where"))

(define (syntax-reserved? x)
  (eq? (member (symbol->string (syntax-e x)) reserved) #f))

(provide syntax-reserved?
         symbol-downcase
         name->keyword
         format-param
         recognize/p
         join-vector
         join-syntax
         backticks/p
         format-arg
         till-eof/p
         brackets/p
         between/p
         symbols/c
         reserved
         spaced/p
         parens/p
         lexeme/p
         op-table
         aspace/p
         hspace/p
         blank/p
         upper/p
         symbols
         alnum/p
         top/p
         esc/p
         ne?)
