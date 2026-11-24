;; The language's `let`: the stdlib's, with its names checked first, as Racket's `let` is a
;; checked layer over a plainer one. A use spelled `let` is compiled straight to the core form,
;; which checks its names itself, so the check only runs for one under another name.
(provide let)

(require (only-in "#%private/steel/stdlib" [let #%stdlib-let]))

(begin-for-syntax
  ;; The first of a list of syntax that isn't an identifier, or #f
  (define (#%first-non-identifier xs)
    (cond
      [(null? xs) #f]
      [(identifier? (car xs)) (#%first-non-identifier (cdr xs))]
      [else (car xs)]))
  ;; The first name that binds again one bound earlier in the list, or #f
  (define (#%first-duplicate xs)
    (cond
      [(null? xs) #f]
      [(#%bound-later (car xs) (cdr xs))]
      [else (#%first-duplicate (cdr xs))]))
  (define (#%bound-later x xs)
    (cond
      [(null? xs) #f]
      [(bound-identifier=? x (car xs)) (car xs)]
      [else (#%bound-later x (cdr xs))]))
  ;; Why these binder names can't be bound, as syntax, or #f
  (define (#%bad-binders names)
    (let ([bad (#%first-non-identifier names)])
      (if bad
          (with-syntax ([bad bad])
            #'(syntax-error "let: a binding's name has to be an identifier:" bad))
          (let ([twice (#%first-duplicate names)])
            (and twice
                 (with-syntax ([twice twice])
                   #'(syntax-error "let: duplicate identifier:" twice))))))))

(define-syntax (#%checked-let stx)
  (syntax-case stx ()
    [(_ ((x e) ...) body0 body ...)
     (or (#%bad-binders (syntax->list #'(x ...)))
         #'(#%stdlib-let ((x e) ...) body0 body ...))]
    [(_ name ((x e) ...) body0 body ...)
     (let ([bad (#%bad-binders (syntax->list #'(x ...)))])
       (cond
         ;; Bindings the first clause didn't take are the stdlib's rules' to explain
         [(let ([d (syntax-e #'name)]) (or (pair? d) (null? d) (vector? d)))
          #'(#%stdlib-let name ((x e) ...) body0 body ...)]
         [(not (identifier? #'name))
          #'(syntax-error "let: expected bindings, or a name and bindings:" name)]
         [bad bad]
         [else #'(#%stdlib-let name ((x e) ...) body0 body ...)]))]
    ;; Any other shape is the stdlib's rules' to explain
    [(_ . rest) #'(#%stdlib-let . rest)]))

;; What the module provides is a syntax-rules macro, which phase 1 code can use too, over the
;; procedural one
(define-syntax let
  (syntax-rules ()
    [(_ . rest) (#%checked-let . rest)]))
