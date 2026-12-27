#lang racket

(require megaparsack/combinator
         megaparsack/text
         data/applicative
         racket/syntax
         data/functor
         megaparsack
         data/monad
         "util.rkt")

(define varsym/p
  (syntax/p
   (do [ident <- (recognize/p
                  (many+/p
                   (one-of/p symbols/c)))]
       (pure (string->symbol ident)))))

(define consym/p
  (syntax/p
   (do [ident <- (recognize/p
                  (do (char/p #\:)
                      (many+/p
                       (one-of/p symbols))
                      (char/p #\:)))]
       (pure (string->symbol ident)))))

(define escid/p
  (syntax/p
   (do [ident <- (backticks/p
                  (recognize/p
                   (many+/p (char-not/p #\`))))]
       (pure (string->symbol ident)))))

(define varid/p
  (syntax/p
   (do [ident <- (recognize/p
                  (do (or/p letter/p
                            (char/p #\_))
                      (many/p
                       (or/p alnum/p
                             (char/p #\_)))))]
       (pure (string->symbol ident)))))

(define conid/p
  (syntax/p
   (do [ident <- (recognize/p
                  (do upper/p
                      (many/p
                       (or/p alnum/p
                             (char/p #\_)))))]
       (pure (string->symbol ident)))))

(define (guard-reserved/p p)
  (guard/p p
           syntax-reserved?
           "non-keyword idetifier"))

(define con-ident/p
  (guard-reserved/p conid/p))

(define ident/p
  (guard-reserved/p (or/p escid/p varid/p)))

(define oper/p
  (do [sym <- (guard-reserved/p (spaced/p varsym/p))]
      (define name (syntax->datum sym))
      (pure (cons sym
                  (hash-ref op-table
                            (symbol->string name)
                            (λ () (list 9 'left)))))))

(define bool/p
  (syntax/p
   (or/p
    (do [x <- (string/p "false")] (pure #f))
    (do [x <- (string/p "true")] (pure #t)))))

(define num/p (syntax/p integer/p))

(define str/p
  (syntax/p
   (do (char/p #\")
       [x <- (many/p (or/p esc/p (char-not/p #\")))]
       (char/p #\")
       (pure (list->string x)))))

(define chr/p
  (syntax/p
   (do (char/p #\')
       [x <- (or/p esc/p any-char/p)]
       (char/p #\')
       (pure x))))

(define dec/p
  (syntax/p
   (do [x <- (recognize/p
              (do integer/p
                  (char/p #\.)
                  integer/p))]
       (pure (string->number x)))))

(define lit/p
  (or/p
   (try/p str/p)
   (try/p chr/p)
   (try/p dec/p)
   (try/p num/p)
   (try/p bool/p)))

(define lst/p
  (syntax/p
   (do [x <- (brackets/p
              (many/p (lexeme/p (delay/p exp/p))
                      #:sep (lexeme/p
                             (char/p #\,))))]
       (pure `(list ,@x)))))

(define tup/p
  (syntax/p
   (do [x <- (parens/p
              (many/p (lexeme/p (delay/p exp/p))
                      #:sep (lexeme/p (char/p #\,))
                      #:min 2
                      #:max 2))]

       (pure `(cons ,(car x) ,(cadr x))))))

(define atom/p
  (spaced/p
   (or/p
    (try/p lst/p)
    (try/p tup/p)
    (try/p lit/p)
    (try/p ident/p)
    (try/p
     (parens/p
      (delay/p exp/p))))))

(define (bin/p [min-bp 0])
  (define (climb lhs)
    (or/p
     (do [op-info <- (try/p
                      (guard/p oper/p
                               (λ (x) (>= (second x) min-bp))))]

          (define-values (op prec assoc) (apply values op-info))

          [rhs <- (bin/p (if (eq? assoc 'left) (add1 prec) prec))]

          (climb (join-syntax lhs (list op lhs rhs) rhs)))
      (pure lhs)))
  (do [lhs <- atom/p]
      (climb lhs)))

(define app/p
  (syntax/p
   (do [f <- atom/p]
       [x <- (many+/p
              (or/p
               (do (spaced/p (char/p #\~))
                   [name <- (spaced/p ident/p)]
                   (spaced/p (char/p #\:))
                   [expr <- (spaced/p atom/p)]
                   (pure (cons name expr)))
               (do [name <- (spaced/p atom/p)]
                   (pure (cons name #f)))))]
       (pure `(,f ,@(append-map format-arg x))))))

(define abs/p
  (syntax/p
   (do (char/p #\\)

       [params <- (many+/p
                   (lexeme/p
                    (or/p
                     (do (spaced/p (char/p #\?))
                         (parens/p
                          (do [name <- (spaced/p ident/p)]
                              (spaced/p (char/p #\=))
                              [expr <- exp/p]
                              (pure (cons name expr)))))
                     (do (spaced/p (char/p #\~))
                         [name <- ident/p]
                         (pure (cons name #t)))
                     (do [name <- ident/p]
                         (pure (cons name #f))))))]

     (lexeme/p (string/p "->"))

     [expr <- exp/p]
     (pure `(λ (,@(append-map format-param params)) ,expr)))))

(define pattern/p
  (let
      ([atom/p (or/p
                ;; [(struct name () expr]
                ;; match an entire datatype
                (do (spaced/p (string/p "data"))
                    [x <- (spaced/p con-ident/p)]
                    (pure `(struct ,x ())))

                ;; [(struct -name (pat ...)) expr]
                ;; match constructor fields
                (do [x <- (spaced/p con-ident/p)]

                    [y <- (many/p
                           (spaced/p pattern/p))]

                    (define n (format-id x "-~a" x))

                    (pure `(struct ,n (,@y))))

                ;; [var expr]
                (do [x <- (spaced/p ident/p)]
                    (pure x))

                ;; [_ expr]
                (do (spaced/p
                     (char/p #\_))
                    pure '_)

                ;; [literal expr]
                (do (spaced/p lit/p))

                ;; (list a b)
                (do [x <- (brackets/p
                           (many/p
                            (delay/p pattern/p)
                            #:sep (lexeme/p (char/p #\,))))]

                    (if (null? x)
                        (pure ''())
                        (pure`(list ,@x))))

                ;; (cons a b)
                (do [x <- (parens/p
                           (many/p
                            (delay/p pattern/p)
                            #:sep (lexeme/p (char/p #\,))
                            #:min 2
                            #:max 2))]

                    (pure `(cons ,(car x) ,(cadr x))))

                (parens/p (delay/p pattern/p)))])

      (syntax/p
       (or/p
        ;; (list-rest a b)
        (try/p
         (do [x <- (many/p
                    (delay/p atom/p)
                    #:sep (spaced/p (char/p #\:))
                    #:min 2)]

             (pure `(list-rest ,@x))))

        atom/p))))

(define branch/p
  (syntax/p
   (do [x <- (lexeme/p pattern/p)]

       [d <- (many/p
              (do (lexeme/p (string/p "do"))
                  (delay/p iamb/p))
              #:max 1)]

       [c <- (many/p
              (do (spaced/p (char/p #\|))
                  (lexeme/p (delay/p exp/p)))
              #:max 1)]

       (lexeme/p
        (string/p "->"))

       [y <- exp/p]

       (pure `[,x
               ,@(if (null? d) '() `(#:do ,@d))
               ,@(if (null? c) '() `(#:when ,@c))
               ,y]))))

(define match/p
  (syntax/p
   (do (lexeme/p (string/p "match"))
       [expr <- (lexeme/p exp/p)]
       (lexeme/p (string/p "with"))

       [pats <- (many+/p (lexeme/p branch/p)
                         #:sep (many/p
                                (lexeme/p (char/p #\|))
                                #:max 1))]

       (pure `(match ,expr ,@pats)))))

(define exp/p
  (or/p
   (try/p match/p)
   (try/p abs/p)
   (try/p (parens/p
           (delay/p exp/p)))
   (try/p (delay/p let/p))
   (try/p tup/p)
   (try/p lst/p)
   (try/p app/p)
   (try/p (bin/p))))

(define fun/p
  (do [name <- (lexeme/p
                (or/p
                 (parens/p varsym/p)
                 ident/p))]

      [params <- (many/p
                  (lexeme/p
                   (or/p
                    (do (spaced/p (char/p #\?))
                        (parens/p
                         (do [name <- (spaced/p ident/p)]
                             (spaced/p (char/p #\=))
                             [expr <- exp/p]
                             (pure (cons name expr)))))
                    (do (spaced/p (char/p #\~))
                        [name <- ident/p]
                        (pure (cons name #t)))
                    (do [name <- ident/p]
                        (pure (cons name #f))))))]

      (lexeme/p (char/p #\=))

      [expr <- exp/p]
      (pure (list name params expr))))

(define let/p
  (syntax/p
   (do (lexeme/p (string/p "let"))

       [r <- (many+/p
              (try/p
               (lexeme/p fun/p)))]

       (lexeme/p
        (string/p "in"))

       [x <- exp/p]

       (define (binding x)
         (match x
           [(list name params expr)
            (if (> (length params) 0)
                `([,name (λ (,@(append-map format-param params)) ,expr)])
                `([,name ,expr]))]))

       (define bindings (append-map binding r))

       (pure `(let* ,bindings ,x)))))

(define def/p
  (syntax/p
   (do (lexeme/p (string/p "let"))
       [r <- fun/p]

       (match-define (list name params expr) r)

       (if (> (length params) 0)
           (pure `(define (,name ,@(append-map format-param params)) ,expr))
           (pure `(define ,name ,expr))))))

(define data-ident/p
  (or/p
   (parens/p consym/p)
   con-ident/p))

(define (cons/p sum #:transparent [transparent? #t] #:mutable [mutable? #f])
  (syntax/p
   (do [name <- (spaced/p data-ident/p)]
       [vals <- (many/p
                 (spaced/p ident/p))]

       (define n (format-id name "-~a" name))

       (define d
         `(struct ,name ,sum (,@vals)
            ,@(if transparent? '(#:transparent) '())
            ,@(if mutable? '(#:mutable) '())
            #:constructor-name ,n
            #:name ,(format-id name "-~a" name)
            ))

       (define c
         (if (null? vals)
             `(define
                ,name
                (,n))
             `(define
                (,name ,@(append-map (λ (y) `(,(name->keyword y) ,y)) vals))
                (,n ,@vals))))
       (pure `(begin ,d ,c)))))

(define data/p
  (syntax/p
   (do (lexeme/p (string/p "data"))

       [name <- (lexeme/p data-ident/p)]

       (lexeme/p (char/p #\=))

       [cs <- (many+/p
               (lexeme/p
                (cons/p name))
               #:sep (lexeme/p
                       (char/p #\|)))]

       (define dt `(struct ,name () #:transparent))

       (pure `(begin, dt ,@cs)))))

(define iamb/p
   (do blank/p
       (many/p (top/p
                (or/p (try/p data/p)
                      (try/p def/p)
                      exp/p)))))

(define (parse-program in)
  (parse-result!
   (parse-string iamb/p in)))

(provide parse-program)
