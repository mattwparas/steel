;; `define` is a macro over the core form `#%define`. It takes apart curried definitions,
;; `(define ((f a) b) body ...)`, which define `f` as a function returning a function.
(define-syntax define
  (syntax-rules ()
    [(_ ((head . args) . more) body ...) (define (head . args) (lambda more body ...))]
    [(_ . rest) (#%define . rest)]))

(define-syntax defn
  (syntax-rules ()
    [(_ . rest) (define . rest)]))

;; `let` is a macro too. A use of this one is compiled straight to a function call, as the parser
;; did when `let` was a core form; these rules are what it means, which a renamed `let` or one
;; that expands to this one gets. The language's `let` is #%private/steel/let's, which checks the
;; names and then expands to this one. This one doesn't check them, as Racket's inner `let` doesn't:
;; renamed from here, a name that isn't an identifier is `lambda`'s to take, which can read
;; `(a 5)` as an optional parameter and `#:k` as a keyword.
;; A named let is Racket's `((letrec ([name (lambda ...)]) name) e ...)`: the arguments are
;; evaluated outside the loop's scope, and the rule introduces no binders of its own.
(define-syntax let
  (syntax-rules ()
    [(_ ((x e) ...) body0 body ...) ((lambda (x ...) body0 body ...) e ...)]
    [(_ name ((x e) ...) body0 body ...) (#%named-let name name ((x e) ...) body0 body ...)]
    [(_ . rest) (#%let-error rest)]))

;; A named let, once its name is known to be one. A list there is bindings the first rule of
;; `let` didn't take, and a vector is neither.
(define-syntax #%named-let
  (syntax-rules ()
    [(_ (n . ns) name . rest) (#%let-error (name . rest))]
    [(_ #(v ...) name . rest) (#%let-error (name . rest))]
    [(_ n name ((x e) ...) body0 body ...)
     (((lambda () (#%define name (lambda (x ...) body0 body ...)) name)) e ...)]))

;; R7RS: reports a use that a syntax-rules macro doesn't take. The error points at the first
;; form, when the use wrote it, or else at the use.
(define-syntax syntax-error
  (syntax-rules ()
    [(_ message form ...) (#%syntax-error message form ...)]
    [(_) (#%syntax-error "syntax-error: expected a message")]))

;; What's wrong with a `let` that neither rule takes. `syntax-rules` can't tell an identifier
;; from other atoms, so names that aren't are left to `lambda`, or to the language's `let` in
;; #%private/steel/let, which checks them first. What an error shows is passed whole as well as
;; taken apart, so it points at what the use wrote.
(define-syntax #%let-error
  (syntax-rules ()
    [(_ ()) (syntax-error "let: expected bindings, or a name and bindings")]
    [(_ (first . rest)) (#%let-error-after first first rest)]
    [(_ rest) (syntax-error "let: expected bindings, or a name and bindings:" rest)]))

;; After `let`: the bindings, or the name of a named let
(define-syntax #%let-error-after
  (syntax-rules ()
    [(_ #(v ...) all body) (syntax-error "let: expected bindings, or a name and bindings:" all)]
    [(_ () all body) (#%let-bindings-error () all body ())]
    [(_ (b . bs) all body) (#%let-bindings-error (b . bs) all body ())]
    [(_ name all ()) (syntax-error "let: expected bindings after the name:" name)]
    [(_ name all (bindings . body)) (#%let-bindings-error bindings bindings body (name))]
    [(_ name all body) (syntax-error "let: expected bindings after the name:" name)]))

;; Walks a let's bindings to the first bad one. When they're all good, the body is what's wrong.
(define-syntax #%let-bindings-error
  (syntax-rules ()
    [(_ () all () name) (syntax-error "let: expected a body after the bindings:" all)]
    [(_ () all body name) (syntax-error "let: the body has to be a list of forms:" body)]
    [(_ ((x e) . more) all body name) (#%let-bindings-error more all body name)]
    [(_ (binding . more) all body name)
     (syntax-error "let: a binding has to be [name expression]:" binding)]
    [(_ more all body name) (syntax-error "let: expected a list of bindings:" all)]))

(provide caar
         syntax-error
         datum->syntax
         identifier?
         syntax->list
         bound-identifier=?
         free-identifier=?
         cadr
         cdar
         cddr
         caaar
         caadr
         cadar
         caddr
         cdaar
         cdadr
         cddar
         cdddr
         caaaar
         caadar
         caaddr
         cadaar
         cadadr
         caddar
         cadddr
         cdaaar
         cdadar
         cdaddr
         cddaar
         cddadr
         cdddar
         cdddr
         id
         flip
         curry
         curry2
         foldl
         map
         foldr
         unfold
         fold
         reduce
         max
         min
         mem-helper
         memv
         memf
         contains?
         assoc
         assq
         assv
         assf
         findf
         filter
         even-rec?
         odd-rec?
         sum
         add1
         sub1
         zero?
         drop
         slice
         flatten
         for-each
         *meta-continuation*
         *abort
         *reset
         *shift
         force
         values
         call-with-values
         #%register-struct-finalizer
         #%start-will-executor
         with-finalizer
         ;; Macros, so code that imports the prelude gets them like any module's
         define
         defn
         let
         syntax
         define-for-syntax
         quote-syntax
         quasiquote
         define-syntax-rule
         let-syntax
         letrec-syntax
         quasisyntax
         or
         and
         when
         unless
         cond
         case
         while
         f>
         ->
         ~>
         l>
         ~>>
         ->>
         swap
         let*
         let*-values
         let-values
         define-values
         letrec*
         letrec
         module
         do
         reset
         shift
         with-handler
         case-lambda
         help
         dbg!
         contract/out
         delay
         @doc
         #%require-dylib
         vector->list
         gcd
         lcm
         caaadr
         cdaadr
         cddddr
         make-parameter
         ;; For the control module
         #%push-parameter-binding!
         #%pop-parameter-binding!
         ;; For steel/fibers, which gives each fiber its own
         #%parameterization
         #%set-parameter-printer!
         ;; For the kernel, which runs transformers
         #%syntax-bindings
         #%syntax-binding-kind
         #%spec-answer
         #%run-transformer
         #%resume-transformer)

(require-builtin steel/base)

; (define-syntax steel/base
;   (syntax-rules ()
;     [(steel/base) (require-builtin steel/base)]))

; (define-syntax quasiquote
;   (syntax-rules (unquote unquote-splicing)
;     ((_ ((unquote x) . xs))          (cons x (quasiquote xs)))
;     ((_ ((unquote-splicing x) . xs)) (append x (quasiquote xs)))
;     ((_ (unquote x))                 x)
;     ((_ (x  . xs))                   (cons (quasiquote x) (quasiquote xs)))
;     ((_ x)                           (quote x))))

;; A transformer's question to the compiler (see `spec_requests`). The transformer waits where
;; it asked: it escapes to the kernel with a continuation that resumes it, without leaving its
;; dynamic extent, and the kernel resumes it with (#t answer) or (#f error). The kernel keeps
;; what to escape to (`#%transformer-host`) for each call.
(define (#%spec-answer kind value)
  (#%spec-check kind value)
  (let ([answer (#%prim.call/cc (lambda (resume) ((#%transformer-host) resume)))])
    (if (car answer)
        (cadr answer)
        (raise-error (cadr answer)))))

;; Calls a transformer that can ask. Returns what it returns, or the continuation to resume it
;; with once it has asked.
(define (#%run-transformer transformer input)
  (#%prim.call/cc (lambda (host)
                    (#%set-transformer-host! host)
                    (transformer input))))

(define (#%resume-transformer resume answer)
  (#%prim.call/cc (lambda (host)
                    (#%set-transformer-host! host)
                    (resume answer))))

(define #%global-will-executor (#%prim.make-will-executor))

(define #%will-executor-running (box #f))

(define (#%start-will-executor)
  (unless (unbox #%will-executor-running)
    (#%run-will-executor)))

(define (#%run-will-executor)
  (define (loop)
    ; (stdout-simple-displayln "Running loop")
    (will-execute #%global-will-executor)
    (loop))
  (define will (spawn-native-thread loop))
  (set-box! #%will-executor-running #true))

(define (#%register-struct-finalizer value finalizer)
  ; (stdout-simple-displayln "Registering finalizer")
  (#%prim.will-register #%global-will-executor value finalizer)
  ; (stdout-simple-displayln "Done registering")
  value)

(define with-finalizer #%register-struct-finalizer)

;; Note: The syntax-bindings and binding-kind will get updated in the kernel
(define-syntax syntax
  (syntax-rules (#%syntax/raw quote)

    ;; HACK: This makes it so that quasisyntax is happy.
    [(syntax (#%syntax/raw x ...))
     (#%expand-syntax-case (#%syntax/raw x ...) (#%syntax-bindings) (#%syntax-binding-kind))]

    [(syntax (quote x))
     (#%expand-syntax-case (quote (quote x)) (#%syntax-bindings) (#%syntax-binding-kind))]

    ;; Otherwise, if its not quoted, just quote it
    ;; Quasisyntax isn't quite right here. We actually just want the syntax raw behavior without really any unquote?
    [(syntax x) (#%expand-syntax-case (quote x) (#%syntax-bindings) (#%syntax-binding-kind))]))

;; A phase 1 definition, as `(begin-for-syntax (define ...))`
(define-syntax define-for-syntax
  (syntax-rules ()
    [(define-for-syntax name-and-args body ...) (begin-for-syntax (define name-and-args body ...))]))

;; Syntax as written, without filling in pattern variables
(define-syntax quote-syntax
  (syntax-rules ()
    [(quote-syntax x) (#%expand-syntax-case (quote x) (#%prim.hash) (#%prim.hash))]))

(define-syntax quasiquote
  (syntax-rules ()
    [(quasiquote x) (#%quasiquote x ())]))

;; Builds a quasiquote template. `depth` has an element for each quasiquote it's nested in
;; inside the outer one: only an unquote at depth () is evaluated.
(define-syntax #%quasiquote
  (syntax-rules (quasiquote unquote unquote-splicing)
    [(_ (unquote x) ()) x]
    [(_ (unquote x) (d . depth)) (list 'unquote (#%quasiquote x depth))]
    [(_ ((unquote-splicing x) . rest) ()) (append x (#%quasiquote rest ()))]
    [(_ ((unquote-splicing x) . rest) (d . depth))
     (cons (list 'unquote-splicing (#%quasiquote x depth)) (#%quasiquote rest (d . depth)))]
    [(_ (quasiquote x) depth) (list 'quasiquote (#%quasiquote x (#t . depth)))]
    [(_ (x . rest) depth) (cons (#%quasiquote x depth) (#%quasiquote rest depth))]
    [(_ #(x ...) depth) (list->vector (#%quasiquote (x ...) depth))]
    [(_ x depth) 'x]))

(define-syntax #%proto-syntax-object
  (syntax-rules ()
    [(#%proto-syntax-object x) (#%syntax/raw 'x 'x (#%syntax-span x))]))

;;@doc
;; (define-syntax-rule (name . pattern) template)
;;
;; Defines a macro with a single pattern, like `(define-syntax name (syntax-rules () [(_ . pattern) template]))`.
;;
;; # Examples
;; ```scheme
;; (define-syntax-rule (swap! a b) (let ([tmp a]) (set! a b) (set! b tmp)))
;; ```
(define-syntax define-syntax-rule
  (syntax-rules ()
    [(_ (name . pattern) template)
     (define-syntax name
       (syntax-rules ()
         [(_ . pattern) template]))]))

;; Macros visible in the body only, as local define-syntax forms. Their own templates see the
;; macros outside, which the marker tells the expander.
(define-syntax let-syntax
  (syntax-rules ()
    [(_ ([name transformer] ...) body ...)
     (let ()
       '#%let-syntax
       (define-syntax name transformer) ...
       (let ()
         body ...))]))

(define-syntax letrec-syntax
  (syntax-rules ()
    [(_ ([name transformer] ...) body ...)
     (let ()
       (define-syntax name transformer) ...
       (let ()
         body ...))]))

;; Each #, and #,@ in the template becomes a pattern variable, and the rest is a syntax template
(define-syntax quasisyntax
  (syntax-rules ()
    [(quasisyntax x) (#%quasisyntax x)]))

;;@doc
;; Syntax:
;; If no exprs are provided, then the result is `#false`
;;
;; If a single expr is provided, then it is in tail position, so the results
;; of the `or` expressions are the results of the `expr`.
;;
;; Otherwise, the first `expr` is evaluated. If it produces a value other
;; than `#f`, that result is the result of the `or` expression. Otherwise,
;; the result is the same as an `or` expression witih
;; the remaining `expr`s in tail position with respect to the original
;; `or` form.
;;
;; # Examples
;; ```scheme
;; (or) ;; => #f
;; (or 1) ;; => `
;; (or 5 (error "should not get here")) ;; => 5
;; (or #f 5) ;; => 5
;; ```
(define-syntax or
  (syntax-rules ()
    [(or) #f]
    [(or x) x]
    [(or x y) (let ([z x]) (if z z y))]
    [(or x y ...) (or x (or y ...))]))

;;@doc
;; Syntax:
;; If no `expr`s are provided, the the result is #t.
;;
;; If a single `expr` is provided, then it is in tail position, so the results of
;; the `and` expression are the results of the `expr`.
;;
;; Otherwise, the first `expr` is evaluated. If it produces `#f`, the result
;; of the `and` expression is `#f`. Otherwise, the result is the same as an
;; `and` expression with the remaining `expr`s in tail position with
;; respect to the original `and` form.
;;
;; # Examples
;; ```scheme
;; (and) ;; => #t
;; (and 1) ;; => 1
;; (and #f (error "should not get here")) ;; => #f
;; (and #t 5) ;; => 5
;; ```
(define-syntax and
  (syntax-rules ()
    [(and) #t]
    [(and x) x]
    [(and x y) (if x y #f)]
    [(and x y ...) (and x (and y ...))]))

;;@doc
;; Syntax:
;;
;; ```scheme
;; (when test-expr body ...)
;; ```
;;
;; Evaluates `test-expr`. If the result is `#f`, then the result of the `when`
;; expression is `#<void>`. Otherwise, the `body`s are evaluated, and the
;; last `body` is in tail position with respect to the `when` form.
;;
;; # Examples
;; ```scheme
;; (when (positive? -f)
;;     "found positive") ;; => #<void>
;;
;; (when (positive? 5)
;;      10
;;      20) ;; => 20
;; ```
(define-syntax when
  (syntax-rules ()
    [(when a
       b ...)
     (if a
         (let ()
           b ...)
         void)]))

;;@doc
;; Syntax:
;;
;; Equivalent to:
;; ```scheme
;; (when (not test-expr) body ...)
;; ```
(define-syntax unless
  (syntax-rules ()
    [(unless a
       b ...)
     (if a
         void
         (let ()
           b ...))]))

(define-syntax cond
  (syntax-rules (else =>)
    [(cond
       [else
        =>
        e1 ...])
     (begin
       e1 ...)]
    [(cond
       [else
        e1 ...])
     (let ()
       e1 ...)]
    [(cond
       [e1
        =>
        e2 ...])
     (let ([res e1])
       (if res
           ((begin
              e2 ...)
            res)
           void))]
    ;; A clause with no body returns the value of its test (R7RS 4.2.1).
    [(cond
       [e1])
     e1]
    [(cond
       [e1]
       c1 ...)
     (let ([res e1])
       (if res
           res
           (cond
             c1 ...)))]
    [(cond
       [e1
        e2 ...])
     (when e1
       e2 ...)]
    [(cond
       [e1
        =>
        e2 ...]
       c1 ...)
     ;; The function is only evaluated when the test is true
     (let ([res e1])
       (if res
           ((begin
              e2 ...)
            res)
           (cond
             c1 ...)))]
    [(cond
       [e1
        e2 ...]
       c1 ...)
     (if e1
         (let ()
           e2 ...)
         (cond
           c1 ...))]))

;;@doc
;; Syntax:
;;
;; ```scheme
;; (case val-expr case-clause ...)
;;
;;   case-clause = [(datum ...) then-body ...]
;;               | [else then-body ...]
;; ```
;;
;; Evaluates `val-expr` and uses the result to select a `case-clause`. The selected
;; clause is the first one with a `datum` whose `quote`d form is `equal?` to the
;; result of `val-expr`. If no such `datum` is present, the `else` case-clause is
;; selected. If no `else` case-clause is present, then the result of the `case`
;; form is `#<void>`.
;;
;; For the selected `case-clause`, the results of the last `then-body`, which is
;; in tail position with respect to the `case` form, are the results for the whole
;; `case` form.
;;
;; A `case-clause` that starts with `else` must be the last case-clause.
;;
;; # Examples
;; ```scheme
;; (case (+ 7 5)
;;    [(1 2 3) 'small]
;;    [(10 11 12) 'big]) ;; => 'big
;;
;; (case (- 7 5)
;;    [(1 2 3) 'small]
;;    [(10 11 12) 'big]) ;; => 'small
;; ```
(define-syntax case
  (syntax-rules (else)
    [(case (key ...)
       clauses ...)
     (let ([atom-key (key ...)])
       (case atom-key
         clauses ...))]
    [(case key
       [else
        result1
        result2 ...])
     (let ()
       result1
       result2 ...)]

    [(case key
       [(atoms)
        result1
        result2 ...])
     (when (eqv? key (quote atoms))
       (let ()
         result1
         result2 ...))]

    [(case key
       [(atoms ...)
        result1
        result2 ...])
     (when (#%case-member? key (quote (atoms ...)))
       (let ()
         result1
         result2 ...))]

    ; [(case key
    ;        ((atoms ...) result1 ...)
    ;        clause clauses ...)
    ;      (if (member key '(atoms ...))
    ;          (begin result1 ...)
    ;          (case key clause clauses ...))]

    [(case key
       [(atoms)
        result1
        result2 ...]
       clause
       clauses ...)
     (if (eqv? key (quote atoms))
         (let ()
           result1
           result2 ...)
         (case key
           clause
           clauses ...))]

    [(case key
       [(atoms ...)
        result1
        result2 ...]
       clause
       clauses ...)
     (if (#%case-member? key (quote (atoms ...)))
         (let ()
           result1
           result2 ...)
         (case key
           clause
           clauses ...))]))
;;@doc
;; Syntax:
;;
;; ```scheme
;; (while test body ...)
;; ```
;;
;; A while loop. Each iteration of the loop evaluates the test
;; expression, and if it evaluates to a true value, the
;; body expressions are evaluates sequentially.
;;
;; ```scheme
;; (while #t (displayln "hello world"))
;; ```
(define-syntax while
  (syntax-rules (do)
    [(while cond do body ...)
     (begin
       (define (loop)
         (when cond
           body ...
           (loop)))
       (loop))]
    [(while cond body ...)
     (begin
       (define (loop)
         (when cond
           body ...
           (loop)))
       (loop))]))

(define-syntax f>
  (syntax-rules ()
    [(f> fun) fun]
    [(f> fun args* ...) (lambda (x) (fun x args* ...))]))

;;@doc
;; Syntax:
;; Alias for `~>`. Prefer to use `~>` over `->`.
(define-syntax ->
  (syntax-rules ()
    [(-> a) a]
    [(-> a (b c ...)) ((f> b c ...) a)]
    [(-> a (b)) ((f> b) a)]
    [(~> a b) ((f> b) a)]
    [(-> a b c ...) (-> (-> a b) c ...)]))

;;@doc
;; Syntax:
;;
;; This can be read as "thread-first". It is used to pipe expressions
;; through to the first argument of the next expression in order to avoid
;; nesting.
;;
;; # Examples
;; ```scheme
;; (~> 10) ;; => 10
;; (~> 10 list) ;; equivalent to (list 10)
;; (~> 10 list car) ;; equivalent to (car (list 10))
;; (~> 10 list ((lambda (m) (map add1 m)))) ;; => '(11)
;; ```
(define-syntax ~>
  (syntax-rules ()
    [(~> a) a]
    [(~> a (b c ...)) ((f> b c ...) a)]
    [(~> a (b)) ((f> b) a)]
    [(~> a b) ((f> b) a)]
    [(~> a b c ...) (~> (~> a b) c ...)]))

(define-syntax l>
  (syntax-rules ()
    [(l> fun) fun]
    [(l> fun args* ...) (lambda (x) (fun args* ... x))]))

;;@doc
;; Syntax:
;;
;; This can be read as "thread-last". It is used to pipe expressions
;; through to the last argument of the next expression in order to avoid
;; nesting.
;;
;; # Examples
;; ```scheme
;; (~>> 10) ;; => 10
;; (~>> 10 list) ;; equivalent to (list 10)
;; (~>> 10 list car) ;; equivalent to (car (list 10))
;; (~>> 10 list (map add1)) ;; => '(11)
;; ```
(define-syntax ~>>
  (syntax-rules ()
    [(~>> a) a]
    [(~>> a (b c ...)) ((l> b c ...) a)]
    [(~>> a (b)) ((l> b) a)]
    [(~>> a b) ((l> b) a)]
    [(~>> a b c ...) (~>> (~>> a b) c ...)]))

;;@doc
;; Syntax:
;; Alias for `~>>`. Prefer to use `~>>` over `->>`.
(define-syntax ->>
  (syntax-rules ()
    [(->> a) a]
    [(->> a (b c ...)) ((l> b c ...) a)]
    [(->> a (b)) ((l> b) a)]
    [(~>> a b) ((l> b) a)]
    [(->> a b c ...) (->> (->> a b) c ...)]))

;;@doc
;; Syntax:
;;
;; Swap the values for the given identifiers
;;
;; ```scheme
;; (define a 10)
;; (define b 20)
;; (swap a b)
;; a ;; => 20
;; b ;; => 10
;; ```
(define-syntax swap
  (syntax-rules ()
    [(swap a b)
     (let ([tmp b])
       (begin
         (set! b a)
         (set! a tmp)))]))

;;@doc
;; Syntax:
;;
;; ```scheme
;; (let* ([id val-expr] ...) body ...)
;; ```
;;
;; Like `let`, but evaluates the `val-expr`s one by one.
;; Each id is bound in the remaining `val-expr` as well
;; as the `body`s. The `id`s do not need to be distinct;
;; later bindings will shadow earlier bindings.
;;
;; # Examples
;; ```scheme
;; (let* ([x 1]
;;        [y (+ x 1)])
;;     (list y x)) ;; => '(2 1)
;; ```
(define-syntax let*
  (syntax-rules ()
    [(let* ()
       body ...) ; base case
     ((lambda ()
        body ...))]
    [(let* ([var val]
            rest ...)
       body ...) ; binding case
     ((lambda (var)
        (let* (rest ...)
          body ...))
      val)]))

;; Multiple values are a list, and one value can be given as it is.
(define-syntax #%values->list
  (syntax-rules ()
    [(#%values->list expr) ((lambda (produced) (if (#%prim.list? produced) produced (#%prim.list produced))) expr)]))

;; One value for one formal. `values` is `list`, so a list of one is what `(values x)` gives,
;; and any other value is itself.
(define-syntax #%single-value
  (syntax-rules ()
    [(_ expr)
     ((lambda (v)
        (if (#%prim.list? v)
            (if (#%prim.null? v)
                v
                (if (#%prim.null? (#%prim.cdr v))
                    (#%prim.car v)
                    v))
            v))
      expr)]))

;; The values for some formals
(define-syntax #%values-for
  (syntax-rules ()
    [(_ (x) expr) (#%prim.list (#%single-value expr))]
    [(_ formals expr) (#%values->list expr)]))

;;@doc
;; (let*-values ([formals expr] ...) body ...)
;;
;; Binds the values of each expression to its formals in turn, so a later
;; expression can use what an earlier one bound.
;;
;; # Examples
;; ```scheme
;; (let*-values ([(a b) (values 1 2)]
;;               [(c) (values (+ a b))])
;;     (list a b c)) ;; => '(1 2 3)
;; ```
(define-syntax let*-values
  (syntax-rules ()
    [(let*-values ()
       body ...)
     ((lambda ()
        body ...))]
    [(let*-values ([formals expr]
                   rest ...)
       body ...)
     (#%prim.apply (lambda formals
                     (let*-values (rest ...)
                       body ...))
                   (#%values-for formals expr))]))

;;@doc
;; (let-values ([formals expr] ...) body ...)
;;
;; Binds the values of each expression to its formals. Every expression is
;; evaluated before any of the formals are bound.
;;
;; # Examples
;; ```scheme
;; (let-values ([(a b) (values 1 2)]
;;              [(c . rest) (values 3 4 5)])
;;     (list a b c rest)) ;; => '(1 2 3 (4 5))
;; ```
(define-syntax let-values
  (syntax-rules ()
    [(let-values ()
       body ...)
     ((lambda ()
        body ...))]
    [(let-values ([formals expr] ...)
       body ...)
     ((lambda (produced) (#%let-values-bind produced (formals ...) body ...))
      (#%prim.list (#%values-for formals expr) ...))]))

(define-syntax #%let-values-bind
  (syntax-rules ()
    [(#%let-values-bind produced () body ...)
     ((lambda ()
        body ...))]
    [(#%let-values-bind produced (formals rest ...) body ...)
     (#%prim.apply (lambda formals
                     (#%let-values-bind (#%prim.cdr produced) (rest ...) body ...))
                   (#%prim.car produced))]))

;;@doc
;; (define-values (name ...) expr)
;;
;; Defines each name as one of the values of the expression, in order.
;;
;; # Examples
;; ```scheme
;; (define-values (a b) (values 1 2))
;; (list a b) ;; => '(1 2)
;; ```
(define-syntax define-values
  (syntax-rules ()
    [(define-values () expr) (define packed (#%expect-values () expr))]
    [(define-values (name) expr) (define name (#%single-value expr))]
    [(define-values (name ...) expr)
     (begin
       (define packed (#%expect-values (name ...) expr))
       (#%define-values-each packed 0 name ...))]))

;; The values of an expression, which have to be as many as the names, as Racket checks. One
;; name takes any value, since `values` is `list` and a list is one value too.
(define-syntax #%expect-values
  (syntax-rules ()
    [(_ (name ...) expr)
     ((lambda (produced expected)
        (if (#%prim.= (#%prim.length produced) expected)
            produced
            (error! "define-values: result arity mismatch; expected number of values not received, expected:"
                    expected
                    "received:"
                    (#%prim.length produced))))
      (#%values->list expr)
      (#%prim.length '(name ...)))]))

(define-syntax #%define-values-each
  (syntax-rules ()
    [(#%define-values-each packed index name) (define name (#%prim.list-ref packed index))]
    [(#%define-values-each packed index name rest ...)
     (begin
       (define name (#%prim.list-ref packed index))
       (#%define-values-each packed (#%prim.+ index 1) rest ...))]))

(define-syntax #%letrec*-helper
  (syntax-rules ()
    ;; The body is a definition context of its own, as in Racket: its defines aren't seen by
    ;; the values
    [(#%letrec*-helper () body ...)
     ((lambda ()
        body ...))]
    [(#%letrec*-helper ((var val) rest ...) body ...)
     (begin
       (define var val)
       (#%letrec*-helper (rest ...) body ...))]))

;;@doc
;;
;; Syntax:
;;
;; Alias for `letrec`.
(define-syntax letrec*
  (syntax-rules ()
    [(letrec* bindings body ...) ((lambda () (#%letrec*-helper bindings body ...)))]))

;;@doc
;; Syntax:
;;
;; ```scheme
;; (letrec ([id val-expr] ...) body ...)
;; ```
;;
;; Let `let`, but the identifiers are created first, meaning
;; `id`s within `val-expr`s can reference later `id`s in the
;; letrec.
;;
;; # Examples
;; ```scheme
;; (letrec ([is-even? (lambda (n)
;;                       (or (zero? n)
;;                           (is-odd? (sub1 n))))]
;;           [is-odd? (lambda (n)
;;                      (and (not (zero? n))
;;                           (is-even? (sub1 n))))])
;;    (is-odd? 11)) ;; => #t
;; ```
(define-syntax letrec
  (syntax-rules ()
    [(letrec bindings
       body ...)
     ((lambda () (#%letrec*-helper bindings body ...)))]))

(define-syntax module
  (syntax-rules (provide gen-defines
                         contract/out)
    [(module name (provide ids ...)
       funcs ...)
     (begin
       (define name
         ((lambda ()
            funcs ...
            (module provide ids
              ...))))
       (module gen-defines name
         ids ...))]

    ;; in the contract case, ignore the contract in the hash
    [(module provide (contract/out name contract)
       )
     (%proto-hash% 'name name)]
    ;; Normal case
    [(module provide name
       )
     (%proto-hash% 'name name)]

    ;; in the contract case, ignore the contract in the hash
    [(module provide (contract/out name contract)
       rest ...)
     (%proto-hash-insert% (module provide rest
                            ...)
                          'name
                          name)]

    ;; Normal case
    [(module provide name
       rest ...)
     (%proto-hash-insert% (module provide rest
                            ...)
                          'name
                          name)]

    ;; Module contract provides
    [(module gen-defines mod
       (contract/out name contract))
     (define name
       (bind/c contract (%proto-hash-get% mod 'name) 'name))]
    [(module gen-defines mod
       (contract/out name contract)
       rest ...)
     (begin
       (define name
         (bind/c contract (%proto-hash-get% mod 'name) 'name))
       (module gen-defines mod
         rest ...))]

    ;; Normal provides
    [(module gen-defines mod
       name)
     (define name
       (%proto-hash-get% mod 'name))]
    [(module gen-defines mod
       name
       rest ...)
     (begin
       (define name
         (%proto-hash-get% mod 'name))
       (module gen-defines mod
         rest ...))]))

(define-syntax do
  (syntax-rules ()
    [(do ((var init step ...) ...) (test expr ...) command ...)
     (letrec* ([loop
                (lambda (var ...)
                  (if test
                      (begin
                        expr ...)
                      (begin
                        command ...
                        (loop (do "step" var step ...) ...))))])
              (loop init ...))]
    [(do "step" x) x]
    [(do "step" x y) y]))

;; TODO: Replace some of these with just list ref to abuse the underlying implementation
(define caar (lambda (pair) (car (car pair))))
(define cadr (lambda (pair) (car (cdr pair))))
(define cdar (lambda (pair) (cdr (car pair))))
(define cddr (lambda (pair) (cdr (cdr pair))))
(define caaar (lambda (pair) (car (car (car pair)))))
(define caadr (lambda (pair) (car (car (cdr pair)))))
(define cadar (lambda (pair) (car (cdr (car pair)))))
(define caddr (lambda (pair) (car (cdr (cdr pair)))))
(define cdaar (lambda (pair) (cdr (car (car pair)))))
(define cdadr (lambda (pair) (cdr (car (cdr pair)))))
(define cddar (lambda (pair) (cdr (cdr (car pair)))))
(define cdddr (lambda (pair) (cdr (cdr (cdr pair)))))
(define caaaar (lambda (pair) (car (car (car (car pair))))))
(define caaadr (lambda (pair) (car (car (car (cdr pair))))))
(define caadar (lambda (pair) (car (car (cdr (car pair))))))
(define caaddr (lambda (pair) (car (car (cdr (cdr pair))))))
(define cadaar (lambda (pair) (car (cdr (car (car pair))))))
(define cadadr (lambda (pair) (car (cdr (car (cdr pair))))))
(define caddar (lambda (pair) (car (cdr (cdr (car pair))))))
(define cadddr (lambda (pair) (car (cdr (cdr (cdr pair))))))
(define cdaaar (lambda (pair) (cdr (car (car (car pair))))))
(define cdaadr (lambda (pair) (cdr (car (car (cdr pair))))))
(define cdadar (lambda (pair) (cdr (car (cdr (car pair))))))
(define cdaddr (lambda (pair) (cdr (car (cdr (cdr pair))))))
(define cddaar (lambda (pair) (cdr (cdr (car (car pair))))))
(define cddadr (lambda (pair) (cdr (cdr (car (cdr pair))))))
(define cdddar (lambda (pair) (cdr (cdr (cdr (car pair))))))
(define cddddr (lambda (pair) (cdr (cdr (cdr (cdr pair))))))
(define id (lambda (obj) obj))
(define flip (lambda (func) (lambda (arg1 arg2) (func arg2 arg1))))
(define curry (lambda (func arg1) (lambda (arg) (func arg1 arg))))
(define curry2 (lambda (func arg1) (lambda (arg2 arg3) (func arg1 arg2 arg3))))

;;@doc
;; Applies `func` to the elements of the `lsts` from the first
;; elements to the last. The `func` argument must accept the same
;; number of arguments as the number of supplied `lsts`, and all
;; `lsts` must have the same number of elements. The result is a list
;; containing each result of `func` in order.
;;
;; (map func lst . lsts) -> list?
;;
;; # Examples
;; ```scheme
;; (map add1 (range 0 5)) ;; '(1 2 3 4 5)
;; ```
(define (map function list1 . more-lists)
  (define (some? function list)
    (and (pair? list) (or (function (car list)) (some? function (cdr list)))))

  (define (map1 func accum lst)
    (if (null? lst) (reverse accum) (map1 func (cons (func (car lst)) accum) (cdr lst))))

  ;; Two lists is the common multi-list case, and `map-many` pays an `apply`
  ;; plus two temporary lists per element, so it gets its own loop.
  (define (map2 func accum l1 l2)
    (if (or (null? l1) (null? l2))
        (reverse accum)
        (map2 func (cons (func (car l1) (car l2)) accum) (cdr l1) (cdr l2))))

  (define (map-many func accum lsts)
    (if (some? null? lsts)
        (reverse accum)
        (map-many func (cons (apply func (map1 car '() lsts)) accum) (map1 cdr '() lsts))))

  (cond
    [(null? more-lists) (map1 function '() list1)]
    [(null? (cdr more-lists)) (map2 function '() list1 (car more-lists))]
    [else
     (let ([lists (cons list1 more-lists)])
       (if (some? null? lists) '() (map-many function '() lists)))]))

(define (foldl func accum lst)
  (if (null? lst) accum (foldl func (func (car lst) accum) (cdr lst))))

(define (foldr func accum lst)
  (if (null? lst) accum (func (car lst) (foldr func accum (cdr lst)))))

(define (unfold func init stop?)
  (if (stop? init) (cons init '()) (cons init (unfold func (func init) stop?))))

(define fold foldl)
(define reduce fold)

(define mem-helper
  (lambda (pred op) (lambda (acc next) (if (and (not acc) (pred (op next))) next acc))))

;;@doc
;; Return the first tail of the list, where the car is `eqv?` to the given obj.
;; Returns `#f`, if no element is found.
;;
;; This procedure is equivalent to `member`, but using `eqv?` instead of `equal?`.
;;
;; (memv obj lst) -> (or/c list? #f)
;;
;; * obj : any/c
;; * lst : list?
;;
;; ```scheme
;; (memv #\c '(#\a #\b #\c #\d #\e)) ;; => '(#\c #\d #\e)
;; (memv 5 '(0 1 2 3 4)) ;; => #f
;; ```
(define (memv obj lst)
  (cond
    [(null? lst) #f]
    [(eqv? obj (car lst)) lst]
    [else (memv obj (cdr lst))]))

;;@doc
;; Return the first tail of the list, where the given proc returns a true value,
;; when applied to the car. Returns `#f`, if no element is found.
;;
;; This procedure is equivalent to `member`, but using the given procedure
;; instead of `equal?`.
;;
;; (memf proc lst) -> (or/c list? #f)
;;
;; * proc : procedure?
;; * lst : list?
;;
;; # Examples
;;
;; ```scheme
;; (memf odd? '(0 2 1 3 4)) ;; => '(1 3 4)
;; (memf (λ (x) (char-ci=? #\D x)) '(#\a #\b #\c #\d #\e)) ;; => '(#\d #\e)
;; (memf (λ (x) (> x 5)) '(0 2 1 3 4)) ;; => #f
;; ```
(define (memf proc lst)
  (cond
    [(null? lst) #f]
    [(proc (car lst)) lst]
    [else (memf proc (cdr lst))]))

(define (contains? pred? lst)
  (cond
    [(empty? lst) #f]
    [(pred? (car lst)) #t]
    [else (contains? pred? (cdr lst))]))

;;@doc
;; Returns the first pair in the given list, where the car element is `equal?`
;; to the given obj, returning `#f` if nothing was found.
;;
;; It is an error if the given list is not a list of pairs.
;;
;; (assoc obj lst) -> (or/c pair? #f)
;;
;; * obj : any/c
;; * lst : (listof pair?)
;;
;; # Examples
;;
;; ```scheme
;; (assoc 2 '((1 1) (2 4) (3 9))) ;; => '(2 4)
;; (assoc 'b '((a 1) (b 2) (c 3))) ;; => '(b 2)
;; (assoc #\B '((#\a 1) (#\b 2) (#\c 3))) ;; => #f
;; ```
(define (assoc obj lst)
  (cond
    [(null? lst) #f]
    [(equal? (car (car lst)) obj) (car lst)]
    [else (assoc obj (cdr lst))]))

;;@doc
;; Returns the first pair in the given list, where the car element is `eq?`
;; to the given obj, returning `#f` if nothing was found.
;;
;; This procedure is equivalent to `assoc`, but using `eq?` instead of `equal?`.
;;
;; It is an error if the given list is not a list of pairs.
;;
;; (assq obj lst) -> (or/c pair? #f)
;;
;; * obj : any/c
;; * lst : (listof pair?)
;;
;; # Examples
;;
;; ```scheme
;; (assq 2 '((1 1) (2 4) (3 9))) ;; => '(2 4)
;; (assq 'b '((a 1) (b 2) (c 3))) ;; => '(b 2)
;; (assq #\B '((#\a 1) (#\b 2) (#\c 3))) ;; => #f
;; ```
(define (assq obj lst)
  (cond
    [(null? lst) #f]
    [(eq? (car (car lst)) obj) (car lst)]
    [else (assq obj (cdr lst))]))

;;@doc
;; Returns the first pair in the given list, where the car element is `eqv?`
;; to the given obj, returning `#f` if nothing was found.
;;
;; This procedure is equivalent to `assoc`, but using `eqv?` instead of `equal?`.
;;
;; It is an error if the given list is not a list of pairs.
;;
;; (assv obj lst) -> (or/c pair? #f)
;;
;; * obj : any/c
;; * lst : (listof pair?)
;;
;; # Examples
;;
;; ```scheme
;; (assv 2 '((1 1) (2 4) (3 9))) ;; => '(2 4)
;; (assv 'b '((a 1) (b 2) (c 3))) ;; => '(b 2)
;; (assv #\B '((#\a 1) (#\b 2) (#\c 3))) ;; => #f
;; ```
(define (assv obj lst)
  (cond
    [(null? lst) #f]
    [(eqv? (car (car lst)) obj) (car lst)]
    [else (assv obj (cdr lst))]))

;;@doc
;; Returns the first pair in the given list, where the given proc returns a true
;; value, when applied to the car element. returning `#f`, if no element is found.
;;
;; This procedure is equivalent to `assoc`, but using using the given procedure
;; instead of `equal?`.
;;
;; It is an error if the given list is not a list of pairs.
;;
;; (assf proc lst) -> (or/c pair? #f)
;;
;; * proc : procedure?
;; * lst : (listof pair?)
;;
;; # Examples
;;
;; ```scheme
;; (assf odd? '((0 a) (2 b) (1 c))) ;; => '(1 c)
;; (assf (λ (x) (char-ci=? #\B x)) '((#\a 1) (#\b 2) (#\c 3))) ;; => '(#\b 2)
;; (assf (λ (x) (> x 5)) '((1 1) (2 4) (3 9))) ;; => #f
;; ```
(define (assf proc lst)
  (cond
    [(null? lst) #f]
    [(proc (car (car lst))) (car lst)]
    [else (assf proc (cdr lst))]))

;;@doc
;; Returns the first element of the list, where the given proc returns a true
;; value, when applied to it. Returns `#f`, if no element is found.
;;
;; If `#f` is an element of *lst*, a return value of `#f` is ambiguous: it
;; might indicate that no element satisfies *proc* or it may indicate, that
;; `#f` satisfies *proc*.
;;
;; (findf proc lst) -> (or/c any/c #f)
;;
;; - proc : procedure?
;; - lst: list?
;;
;; # Examples
;;
;; ```scheme
;; (findf odd? '(0 2 1 3 4)) ;; => 1
;; (findf (λ (x) (char-ci=? #\D x)) '(#\a #\b #\c #\d #\e)) ;; => #\d
;; (findf (λ (x) (> x 5)) '(0 2 1 3 4)) ;; => #f
;; ```
(define (findf proc lst)
  (cond
    [(null? lst) #f]
    [(proc (car lst)) (car lst)]
    [else (findf proc (cdr lst))]))

;;@doc
;; Returns new list, keeping elements from `lst` which applying `pred` to the element
;; returns #t.
;;
;;
;; # Examples
;;
;; ```scheme
;; (filter even? (range 0 5)) ;; '(0 2 4)
;; ```
(define (filter function lst)
  (define (filter-inner function accum lst)
    (if (null? lst)
        (reverse accum)
        (let ([next (car lst)])
          (if (function next)
              (filter-inner function (cons next accum) (cdr lst))
              (filter-inner function accum (cdr lst))))))

  (filter-inner function '() lst))

(define even-rec? (lambda (x) (if (= x 0) #t (odd-rec? (- x 1)))))
(define odd-rec? (lambda (x) (if (= x 0) #f (even-rec? (- x 1)))))

(define sum (lambda (x) (reduce + 0 x)))

(define (add1 n)
  (+ 1 n))
(define (sub1 n)
  (- n 1))
(define (zero? n)
  (= n 0))

;;@doc
;; Returns the list l after the first n elements.
;;
;; (drop l n) -> list?
;;
;; * l : list?
;; * n : (and/c positive? int?)
;;
;; # Examples
;;
;; ```scheme
;; > (drop '(1 2 3 4) 2) ;; => '(3 4)
;; > (drop (range 0 10) 6) ;; => '(6 7 8 9)
;; ```
(define (drop lst n)
  (define (loop lst n)
    (if (zero? n) lst (loop (cdr lst) (sub1 n))))
  (if (< n 0) (error 'drop "expects a positive number") (loop lst n)))

(define (slice l offset n)
  (take (drop l offset) n))

;;@doc
;; Recursively flatten an arbitray structure of pairs into a single list.
;;
;; (flatten any/c) -> list?
;;
;; # Examples
;;
;; ```scheme
;; (flatten '(a (b (c . d)) e ())) ;; => '(a b c d e)
;; (flatten 'a) => '(a)
;; ```
(define (flatten lst)
  (cond
    [(null? lst) '()]
    [(pair? lst) (append (flatten (car lst)) (flatten (cdr lst)))]
    [else (list lst)]))

(define (gcd a b)
  (cond
    [(= b 0) (abs a)]
    [else (gcd b (modulo a b))]))

(define (lcm a b)
  (if (or (zero? a) (zero? b)) 0 (abs (* b (floor (/ a (gcd a b)))))))

(define (#%for-each func2 lst2)
  (unless (null? lst2)
    (func2 (car lst2))
    (#%for-each func2 (cdr lst2))))

;;@doc
;; Applies a procedure to all elements of a list
;;
;; (for-each procedure? list?) ;; => void?
;;
;; # Examples
;;
;; ```scheme
;; > (for-each (λ (x) (println x)) '(a b c))
;; 'a
;; 'b
;; 'c
;; ```
(define (for-each func lst)
  (if (function? func)
      (if (list? lst)
          (#%for-each func lst)
          (error-with-span (current-function-span) "for-each expected a list, found: " lst))
      (error-with-span (current-function-span) "for-each expected a function, found: " func)))

;; TODO: Just make this a built in!
(define (vector->list v . remaining)
  (cond
    [(immutable-vector? v) (apply immutable-vector->list (cons v remaining))]
    [(flat-vector? v) (apply flat-vector->list (cons v remaining))]
    [(mutable-vector? v) (apply mutable-vector->list (cons v remaining))]
    [else (error "vector->list expects a vector, found: " v)]))

;;; Macros go here:

(define-syntax reset
  (syntax-rules ()
    [(reset ?e) (*reset (lambda () ?e))]))

(define-syntax shift
  (syntax-rules ()
    [(shift ?k ?e) (*shift (lambda (?k) ?e))]))

;; TODO: This should be boxed at some point, we don't want it
;; to be globally accessible directly (I think)
; (define (*meta-continuation* v)
;   (error "You forgot the top-level reset..."))

;; TODO: This doesn't just need to be TLS - it also
;; needs to be captured by the children below. A global
;; reference unforuntately isn't enough - it needs to be
;; a copy of the underlying value.
(define *meta-continuation* (make-tls (lambda (_) (error "You forgot the top-level reset..."))))

(define (*abort thunk)
  (let ([v (thunk)]) ((get-tls *meta-continuation*) v)))

(define (*reset thunk)
  ; (let ([mc *meta-continuation*])
  (let ([mc (get-tls *meta-continuation*)])
    (call/cc (lambda (k)
               (begin
                 ; (set! *meta-continuation*
                 ;       (lambda (v)
                 ;         (set! *meta-continuation* mc)
                 ;         (k v)))

                 (set-tls! *meta-continuation*
                           (lambda (v)
                             (set-tls! *meta-continuation* mc)
                             (k v)))

                 (*abort thunk))))))

(define (*shift f)
  (call/cc (lambda (k) (*abort (lambda () (f (lambda (v) (reset (k v)))))))))

;; The handler runs in place of the frame that installed it, and what it
;; returns is what the form returns.
(define-syntax with-handler
  (syntax-rules ()
    [(with-handler handler expr)
     (call-with-exception-handler (lambda (err) (handler err)) (lambda () expr))]
    [(with-handler handler expr ...)
     (call-with-exception-handler (lambda (err) (handler err))
                                  (lambda ()
                                    expr ...))]))

(define-syntax case-lambda
  (syntax-rules ()
    [(case-lambda) (lambda args (#%error "CASE-LAMBDA without any clauses."))]
    [(case-lambda
       [?a1
        ?e1 ...]
       ?clause1 ...)
     (lambda args
       (let ([l (#%prim.length args)])
         (case-lambda
           "CLAUSE"
           args
           l
           [?a1
            ?e1 ...]
           ?clause1 ...)))]
    [(case-lambda
       "CLAUSE"
       ?args
       ?l
       [(?a1 ...)
        ?e1 ...])
     (if (#%prim.= ?l (#%prim.length '(?a1 ...)))
         (#%prim.apply (lambda (?a1 ...)
                         ?e1 ...)
                       ?args)
         (#%error "Arity mismatch in case lambda: attempted to call function with arg length: "
                 ?l
                 "expecting length: "
                 (#%prim.length '(?a1 ...))))]
    [(case-lambda
       "CLAUSE"
       ?args
       ?l
       [(?a1 ...)
        ?e1 ...]
       ?clause1 ...)
     (if (#%prim.= ?l (#%prim.length '(?a1 ...)))
         (#%prim.apply (lambda (?a1 ...)
                         ?e1 ...)
                       ?args)
         (case-lambda
           "CLAUSE"
           ?args
           ?l
           ?clause1 ...))]
    [(case-lambda
       "CLAUSE"
       ?args
       ?l
       [(?a1 . ?ar)
        ?e1 ...]
       ?clause1 ...)
     (case-lambda
       "IMPROPER"
       ?args
       ?l
       1
       [?a1
        . ?ar]
       [?ar
        ?e1 ...]
       ?clause1 ...)]
    [(case-lambda
       "CLAUSE"
       ?args
       ?l
       [?a1
        ?e1 ...])
     (let ([?a1 ?args])
       ?e1 ...)]
    [(case-lambda
       "CLAUSE"
       ?args
       ?l)
     (error "Wrong number of arguments to CASE-LAMBDA.")]
    [(case-lambda
       "IMPROPER"
       ?args
       ?l
       ?k
       ?al
       [(?a1 . ?ar)
        ?e1 ...]
       ?clause1 ...)
     (case-lambda
       "IMPROPER"
       ?args
       ?l
       [#%prim.+
        ?k
        1]
       ?al
       [?ar
        ?e1 ...]
       ?clause1 ...)]
    [(case-lambda
       "IMPROPER"
       ?args
       ?l
       ?k
       ?al
       [?ar
        ?e1 ...]
       ?clause1 ...)
     (if (#%prim.>= ?l ?k)
         (#%prim.apply (lambda ?al
                         ?e1 ...)
                       ?args)
         (case-lambda
           "CLAUSE"
           ?args
           ?l
           ?clause1 ...))]))

(define max
  (case-lambda
    [(x) x]
    [(x y) (if (> y x) y x)]
    [(x . rest) (fold (lambda (y z) (if (> y z) y z)) x rest)]))

(define min
  (case-lambda
    [(x) x]
    [(x y) (if (< y x) y x)]
    [(x . rest) (fold (lambda (y z) (if (< y z) y z)) x rest)]))

;;;;;; Parameters ;;;;;;

;; Here so the stdlib can make parameters, as racket/base does. The control module has
;; `parameterize` and gives parameters their printer.

;; (struct Parameter (getter value) #:mutable #:prop:procedure 0), expanded by hand
(define ___Parameter-options___
  (hash (quote #:mutable)
        #true
        (quote #:name)
        (quote Parameter)
        (quote #:fields)
        (quote (getter value))
        (quote #:prop:procedure)
        0
        (quote #:transparent)
        #false))
(define Parameter (quote unintialized))
(define struct:Parameter (quote uninitialized))
(define Parameter? (quote uninitialized))
(define Parameter-getter (quote uninitialized))
(define Parameter-value (quote uninitialized))
(define set-Parameter-getter! (quote unintialized))
(define set-Parameter-value! (quote unintialized))
(%plain-let
 ((prototypes2 (make-struct-type (quote Parameter) 2)))
 (%plain-let
  ((struct-type-descriptor3 (list-ref prototypes2 0)) (constructor-proto3 (list-ref prototypes2 1))
                                                      (predicate-proto3 (list-ref prototypes2 2))
                                                      (getter-proto3 (list-ref prototypes2 3))
                                                      (getter-proto-list3 (list-ref prototypes2 4)))
  ;; A mutable struct, with its fields inline and its type named by key, as
  ;; `struct` with `#:mutable` expands.
  (%plain-let
   ((struct-key3 (#%struct-type-key struct-type-descriptor3)))
   (begin
     (set! struct:Parameter struct-type-descriptor3)
     (#%vtable-update-entry! struct-type-descriptor3 0 ___Parameter-options___)
     (set! Parameter (λ (getter4 value4) (#%mstruct struct-key3 getter4 value4)))
     (set! Parameter? predicate-proto3)
     (set! Parameter-getter (λ (this4) (#%mstruct-ref struct-key3 this4 0)))
     (set! Parameter-value (λ (this4) (#%mstruct-ref struct-key3 this4 1)))
     (set! set-Parameter-getter! (λ (this4 value4) (#%mstruct-set! struct-key3 this4 0 value4)))
     (set! set-Parameter-value! (λ (this4 value4) (#%mstruct-set! struct-key3 this4 1 value4)))
     void))))

;; The bindings this thread made with parameterize, innermost first. A new
;; thread starts with its spawner's bindings.
(define parameterization (make-tls '()))
(define #%parameterization parameterization)

(define (parameter-binding param bindings)
  (cond
    [(null? bindings) #f]
    [(eq? (car (car bindings)) param) (car bindings)]
    [else (parameter-binding param (cdr bindings))]))

(define (replace-parameter-binding param value bindings)
  (if (eq? (car (car bindings)) param)
      (cons (cons param value) (cdr bindings))
      (cons (car bindings) (replace-parameter-binding param value (cdr bindings)))))

(define (remove-parameter-binding param bindings)
  (cond
    [(null? bindings) bindings]
    [(eq? (car (car bindings)) param) (cdr bindings)]
    [else (cons (car bindings) (remove-parameter-binding param (cdr bindings)))]))

(define (#%push-parameter-binding! param value)
  (unless (Parameter? param)
    (error "parameterize expects a parameter, found:" param))
  (set-tls! parameterization (cons (cons param value) (get-tls parameterization))))

(define (#%pop-parameter-binding! param)
  (set-tls! parameterization (remove-parameter-binding param (get-tls parameterization))))

(define (make-parameter value)
  (define param (Parameter 'uninitialized value))

  ;; With no arguments it reads, with one it sets. Not `case-lambda`, which makes
  ;; a closure for the clause and `apply`s it on every call.
  (set-Parameter-getter!
   param
   (lambda args
     (cond
       [(null? args)
        (let ([bindings (get-tls parameterization)])
          (if (null? bindings)
              (Parameter-value param)
              (let ([binding (parameter-binding param bindings)])
                (if binding (cdr binding) (Parameter-value param)))))]
       [(null? (cdr args))
        (let ([new-value (car args)]
              [bindings (get-tls parameterization)])
          (if (parameter-binding param bindings)
              (set-tls! parameterization (replace-parameter-binding param new-value bindings))
              (set-Parameter-value! param new-value)))]
       [else
        (error "parameter: expects 0 or 1 arguments, given:" (length args))])))

  param)

(define (#%set-parameter-printer! printer)
  (#%vtable-update-entry! struct:Parameter
                          0
                          (hash-insert ___Parameter-options___ '#:printer printer)))

;; The pattern variables of the syntax-case clauses a template is in, which `syntax` reads
(define #%syntax-bindings (make-parameter (hash)))
(define #%syntax-binding-kind (make-parameter (hash)))

;; help loads steel/markdown the first time it's used, for render-doc: a
;; doc's markdown in, the text to print out. So it has to be used where a
;; require can go, at the top level.
(define-syntax help
  (syntax-rules ()
    [(help) (simple-displayln "help expects an identifier to lookup documentation for")]
    [(help ident)
     (begin
       (require (only-in "steel/markdown" render-doc))
       (#%private-help ident render-doc))]
    [(help module ident)
     (begin
       (require (only-in "steel/markdown" render-doc))
       (#%private-module-help (#%join-identifiers %-builtin-module- module) (quote ident) render-doc))]))

(define (#%private-help func render)
  (let ([doc (or (#%native-fn-ptr-doc->string func)
                 (#%function-ptr-table-get func))])
    (when doc
      ;; Prints the string as it is (the name is from when Rust rendered it)
      (%string->render-markdown (render doc)))))

(define (#%private-module-help module name render)
  (let ([doc (%doc-string module name)])
    (when doc
      (%string->render-markdown (render doc)))))

(define-syntax dbg!
  (syntax-rules ()
    [(dbg! expr)
     (let ([result expr])
       (simple-display (quote expr))
       (simple-display " = ")
       (simple-displayln result)
       result)]))

(define-syntax contract/out
  (syntax-rules ()
    [(contract/out name contract)
     (%require-ident-spec name (bind/c contract name 'name (#%contract-location contract)))]))

;; What `delay` makes: a box with the function that computes the value, then
;; with a list of the value once it has.
(define promise-type (make-struct-type 'promise 1))
(define make-delayed (list-ref promise-type 1))
(define delayed? (list-ref promise-type 2))
(define delayed-box (car (list-ref promise-type 4)))

;;@doc
;; The value of a promise made with `delay`, computed the first time it is
;; forced. Anything else is returned as it is.
;;
;; (force any/c) -> any/c
;;
;; # Examples
;; ```scheme
;; (define p (delay (begin (displayln "computing") 3)))
;; (force p) ;; prints computing => 3
;; (force p) ;; => 3
;; ```
(define (force promise)
  (if (delayed? promise)
      (let ([state (delayed-box promise)])
        (if (pair? (unbox state))
            (car (unbox state))
            (let ([value ((unbox state))])
              ;; Computing it can force the promise too, and the first value stays
              (unless (pair? (unbox state))
                (set-box! state (list value)))
              (car (unbox state)))))
      promise))

;; syntax
(define-syntax delay
  (syntax-rules ()
    [(delay expr) (make-delayed (box (lambda () expr)))]))

(define values list)

(define (call-with-values producer consumer)
  (define result (producer))
  (cond
    [(not (list? result)) (consumer result)]
    ;; Does this work?
    [else
     (define res (apply consumer result))
     (if (and (list? res) (= (length res) 1)) (car res) res)]))

(define-syntax @doc
  (syntax-rules (#%macro struct define define/contract)

    [(_ documentation #%macro name)
     (define (#%join-identifiers name __doc__)
       documentation)]

    [(_ documentation
        (define (name . args)
          body ...))

     (begin
       (define (#%join-identifiers name __doc__)
         documentation)
       (define (name . args)
         body ...)
       (#%function-ptr-table-add name (#%join-identifiers name __doc__)))]

    [(_ documentation
        (define (name args ...)
          body ...))

     (begin
       ; (stdout-simple-displayln "Expanding doc top case: " (quote (define name body)))
       (define (#%join-identifiers name __doc__)
         documentation)
       (define (name args ...)
         body ...)
       (#%function-ptr-table-add name (#%join-identifiers name __doc__)))]

    [(_ documentation
        (define (name args ... . rest)
          body ...))

     (begin
       (define (#%join-identifiers name __doc__)
         documentation)
       (define (name args ... . rest)
         body ...)
       (#%function-ptr-table-add name (#%join-identifiers name __doc__)))]

    [(_ documentation (define name body))

     (begin
       (define (#%join-identifiers name __doc__)
         documentation)
       (define name body)
       (#%function-ptr-table-add name (#%join-identifiers name __doc__)))]

    [(_ documentation (struct name (args ...) options ...))

     (begin

       (define (#%join-identifiers name __doc__)
         documentation)

       (struct name (args ...) options ...)

       (#%function-ptr-table-add name (#%join-identifiers name __doc__)))]

    [(_ documentation
        (define/contract (name args ...)
          body ...))

     (begin
       (define (#%join-identifiers name __doc__)
         documentation)

       (define/contract (name args ...)
         body ...)

       (#%function-ptr-table-add name (#%join-identifiers name __doc__)))]

    ; [(_ documentation
    ;     (begin
    ;       ; (#%black-box "STRUCT" (quote struct-name))
    ;       exprs ...))

    ;  (begin
    ;    (stdout-simple-displayln "Matching on begin")
    ;    exprs ...)]

    ;  (begin
    ;    (begin
    ;      (define (#%join-identifiers struct-name __doc__)
    ;        documentation)
    ;      exprs ...)
    ;    (#%function-ptr-table-add struct-name (#%join-identifiers name __doc__)))]

    [(_ documentation expr)

     (begin
       expr)]))

(define-syntax #%require-dylib
  (syntax-rules (prefix-in only-in)
    [(_ dylib-name (prefix-in prefix (only-in name ...)))
     (begin
       (define (#%join-identifiers prefix name)
         (%module-get% (#%get-dylib dylib-name) (quote name))) ...)]

    [(_ dylib-name (only-in name ...))
     (begin
       (define name (%module-get% (#%get-dylib dylib-name) (quote name))) ...)]))

;; The syntax functions transformer code has, for code that makes syntax at run time
(define datum->syntax
  (lambda (context datum) (#%datum->syntax context datum)))

;; Syntax for a symbol, as in Racket: not a keyword, whose datum is a symbol here too
(define (identifier? x)
  (and (syntax? x)
       (let ([e (syntax-e x)])
         (and (symbol? e) (not (#%keyword-marker? e))))))

;; The elements of syntax for a list, or #f
(define (syntax->list x)
  (let ([e (if (syntax? x) (syntax-e x) x)])
    (if (list? e) e #f)))

;; As in Racket, comparing anything but identifiers is an error
(define (#%expect-identifier who x)
  (unless (identifier? x)
    (error who "contract violation, expected: identifier?, given:" x)))

(define (bound-identifier=? a b)
  (#%expect-identifier 'bound-identifier=? a)
  (#%expect-identifier 'bound-identifier=? b)
  (and (eq? (syntax-e a) (syntax-e b)) (#%syntax-same-scopes? a b)))

(define (free-identifier=? a b)
  (#%expect-identifier 'free-identifier=? a)
  (#%expect-identifier 'free-identifier=? b)
  (#%syntax-same-binding? a b))
