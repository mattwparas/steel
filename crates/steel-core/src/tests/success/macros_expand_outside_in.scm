;; A procedural macro gets its arguments as they're written, before any macro in them expands
(define-syntax (as-written stx) (syntax-case stx () [(_ e) #''e]))
(assert! (equal? (as-written (when #t 1)) '(when #t 1)))

;; The reader reads `,` and `,@` as unquote and unquote-splicing, as Racket does
(assert! (equal? (as-written `(a ,b ,@c))
                 '(quasiquote (a (unquote b) (unquote-splicing c)))))
(assert! (equal? (as-written #`(a #,b #,@c))
                 '(quasisyntax (a (unsyntax b) (unsyntax-splicing c)))))

;; match reads quasiquote patterns itself
(define (shape x)
  (match x
    [`(map ,f ,xs) (list 'map f xs)]
    [`(add ,a ,@rest) (list 'add a rest)]
    [`(nested (,a ,b)) (list a b)]
    [_ 'other]))
(assert! (equal? (shape '(map car lst)) '(map car lst)))
(assert! (equal? (shape '(add 1 2 3)) '(add 1 (2 3))))
(assert! (equal? (shape '(nested (x y))) '(x y)))
(assert! (equal? (shape '(map car)) 'other))

;; unquote and the like in quoted data are symbols
(assert! (equal? (car '(unquote x)) 'unquote))
(assert! (equal? (length '(unquote-splicing x)) 2))
(assert! (equal? '(quasiquote (unquote x)) (list 'quasiquote (list 'unquote 'x))))

;; quasiquote counts depth itself, so the long forms and macro-written ones work too.
;; Expected values are Racket's.
(define qx 4)
(assert! (equal? (quasiquote (1 (unquote qx))) '(1 4)))
(define-syntax make-qq (syntax-rules () [(_ e) (quasiquote (2 (unquote e)))]))
(assert! (equal? `(0 ,(make-qq qx)) '(0 (2 4))))
(assert! (equal? `(1 `(2 ,(3 ,qx))) '(1 (quasiquote (2 (unquote (3 4)))))))
(assert! (equal? `(1 `(2 ,,qx)) '(1 (quasiquote (2 (unquote 4))))))
(assert! (equal? `(a ,@(list 1 2) b . ,qx) '(a 1 2 b . 4)))
(assert! (equal? `#(1 ,qx ,@(list 5 6)) #(1 4 5 6)))
(assert! (equal? `(1 ',qx) '(1 (quote 4))))
;; A local unquote is a different binding, so it isn't an unquote
(define (local-unquote unquote) `(1 ,2))
(assert! (equal? (local-unquote 9) '(1 (unquote 2))))
