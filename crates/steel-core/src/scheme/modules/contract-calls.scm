(require-builtin #%private/steel/pass-support)
(require "#%private/steel/match")
(require "#%private/steel/passes")
(require "#%private/steel/contract-passes")

(provide check-contract-calls)

;; The most steps of a module's own functions that checking one call runs.
;; A test that needs more is left to the program.
(define most-steps-for-a-call 2000)

;; The most tests a call has written out where it is. A call with more left
;; goes to the function that makes them all.
(define most-tests-at-a-call 3)

;; What the pass knows as it goes. These are hashes by name:
;; - `written`: the record of each contract written out, by the function
;;   that makes its checks
;; - `general`: where each other contract was written, by the name bound
;; - `made`: every function `bind/c` made that a copy can be made of
;; - `pure`: the functions a test can run
;; - `structs`: the predicates of structs
;; - `aliases`: the program's names outside modules for contracted imports,
;;   each with the function that makes the checks
;; - `assigned`: how many times each name is assigned
;; These are boxes:
;; - `unbound`: the ones of `made` that code still to run binds
;; - `copies`: the definitions to put before the form being checked
;; - `copied`: the names those have defined so far
;; - `scope`: what the definitions outside functions hold
;; - `fuel`: how many more steps of pure functions this call's check can run
;; - `unconfirmed`: whether the test being decided used a length or ran one
;; `type-of` gives the type of a form. `type-given-contracts` does the same
;; with what contracts say taken as known, or is #f when `type-of` does.
(struct Checker
        (written general made pure structs aliases assigned unbound copies copied scope fuel unconfirmed
                 type-of
                 type-given-contracts))

;; What is known of a value where a contract tests it: `(known-constant value)`,
;; `(type type)`, `(sized shape type)` for a value of a known length with
;; its type or #f, `unsupplied` for an optional argument the call left out,
;; or `nothing`.

(define nothing 'nothing)
(define unsupplied 'unsupplied)

(define (known-constant value)
  (list 'constant value))

(define (known-as? known kind)
  (and (pair? known) (equal? (car known) kind)))

(define (known-constant? known)
  (known-as? known 'constant))

(define (nothing-known? known)
  (equal? known nothing))

;; How long a value is, from the call that made it: the kind of value, its
;; length, and whether something can make it longer or shorter later
(struct Shape (sequence length resizable))
(define can-be-resized #t)
(define keeps-its-length #f)

(define (shape-shown shape)
  (string-append "a " (symbol->string (Shape-sequence shape)) " of length " (to-string (Shape-length shape))))

;; The builtins that return the length of each kind
(define (length-builtins sequence)
  (cond
    [(equal? sequence 'vector) '("#%prim.vector-length" "#%prim.mut-vec-len")]
    [(equal? sequence 'list) '("#%prim.length")]
    [else '("#%prim.string-length")]))

;; For `stx` when it is a call that makes a value of a length that can be
;; read off it
(define (shape-of stx)
  (match-syntax stx
    [(list head arguments ...)
     #:when (identifier? head)
     (let ([name (name-string head)]
           [given (and (pair? arguments)
                       (let ([first (syntax-e (car arguments))]) (and (int? first) (>= first 0) first)))])
       (cond
         [(equal? name "#%prim.vector") (Shape 'vector (length arguments) can-be-resized)]
         [(equal? name "#%prim.immutable-vector") (Shape 'vector (length arguments) keeps-its-length)]
         [(equal? name "#%prim.list") (Shape 'list (length arguments) keeps-its-length)]
         [(and given (equal? name "#%prim.make-vector")) (Shape 'vector given can-be-resized)]
         [(and given (equal? name "#%prim.make-string")) (Shape 'string given keeps-its-length)]
         [else #f]))]
    [_ #f]))

;; Builtins that take a vector and leave it the length it was
(define length-keeping
  '("#%prim.vector-ref" "#%prim.mut-vector-ref"
                        "#%prim.vector-set!"
                        "#%prim.vector-length"
                        "#%prim.mut-vec-len"
                        "#%prim.vector-fill!"
                        "#%prim.vector-swap!"))

;; The one place in `body` where the variable `name` is handed to something
;; that could change the length of the vector it holds, when there is
;; exactly one and it runs at most once each time `body` does. The vector is
;; as long there as when it was made. #f otherwise.
(define (only-escape name body)
  (define found (box 0))
  (define last (box #f))
  (define repeated (box #f))
  (define (walk-form stx in-function)
    (match-syntax stx
      [(list 'quote _) void]
      [(list 'lambda _ inner) (walk-form inner 'in-function)]
      [(list 'let (list pairs ...) inner)
       (begin
         (for-each (lambda (pair) (walk-form (binding-value pair) in-function)) pairs)
         (walk-form inner in-function))]
      [(list (or 'define 'set!) _ value) (walk-form value in-function)]
      [(list parts ...)
       ;; The vector such a builtin works on is its first argument. As any
       ;; other argument it is a value being stored, which can be reached
       ;; from there.
       (let ([keeps-length (and (pair? parts)
                                (identifier? (car parts))
                                (member (name-string (car parts)) length-keeping))])
         (let loop ([parts parts]
                    [position 0])
           (unless (null? parts)
             (unless (and keeps-length (= position 1) (equal? (identifier-name (car parts)) name))
               (walk-form (car parts) in-function))
             (loop (cdr parts) (+ position 1)))))]
      [_
       (when (equal? (identifier-name stx) name)
         (set-box! found (+ 1 (unbox found)))
         (set-box! last (syntax-id stx))
         (when (equal? in-function 'in-function)
           (set-box! repeated #t)))]))
  (walk-form body 'in-body)
  (and (= (unbox found) 1) (not (unbox repeated)) (unbox last)))

;; A variable in scope that holds a value of a known length: its shape, its
;; type or #f, and for a value that can be resized, the one reference it is
;; known at
(struct Held (shape type only-at))

;; The variable `name` bound to `value`, as an entry of the scope: the name
;; with what it holds, or #f. `body` is the code the variable is in scope
;; for, when that is known.
(define (bound-variable checker name value body)
  (define own (identifier-name name))
  (define shape (and (not (hash-try-get (Checker-assigned checker) own)) (shape-of value)))
  (define only-at (and shape (Shape-resizable shape) body (only-escape own body)))
  (cons own
        (and shape
             (or (not (Shape-resizable shape)) only-at)
             (Held shape ((Checker-type-of checker) value) only-at))))

;; What the variable `reference` reads holds, when its length is known there
(define (held-at checker reference scope)
  (define name (identifier-name reference))
  (define entry (or (assoc name scope) (assoc name (unbox (Checker-scope checker)))))
  (define held (and entry (cdr entry)))
  (and held
       (or (not (Shape-resizable (Held-shape held))) (equal? (Held-only-at held) (syntax-id reference)))
       held))

;; Running a test. A test is data, as a record has it. `variables` is a list
;; of pairs of a name and what is known of it, innermost first.

;; Whether running `expr` is known to change nothing and not to raise, given
;; that it came to `known` here. A test can be taken as decided only when
;; each expression it runs on the way is like that: a variable or a
;; constant, or anything that came to a value, since only builtins and pure
;; functions do.
(define (runs-to-nothing-seen? expr known)
  (or (not (nothing-known? known)) (not (pair? expr)) (equal? (car expr) 'quote)))

;; Takes one step of running a pure function. #f once the check of a call
;; has run as much as it is allowed.
(define (spend-step! checker)
  (define left (unbox (Checker-fuel checker)))
  (and (> left 0)
       (begin
         (set-box! (Checker-fuel checker) (- left 1))
         #t)))

;; What `expr`, part of a test, comes to
(define (value-of checker expr variables)
  (cond
    [(symbol? expr)
     (let ([found (assoc expr variables)])
       (if found
           (cdr found)
           nothing))]
    [(or (boolean? expr) (number? expr) (string? expr) (char? expr) (vector? expr)) (known-constant expr)]
    [(not (pair? expr)) nothing]
    [(equal? (car expr) 'quote) (known-constant (cadr expr))]
    [(equal? (car expr) 'if)
     (let ([test (truth-of checker (list-ref expr 1) variables)])
       (cond
         [(equal? test #t) (value-of checker (list-ref expr 2) variables)]
         [(equal? test #f) (value-of checker (list-ref expr 3) variables)]
         [else nothing]))]
    [(equal? (car expr) 'let)
     (let ([bound (values-bound checker (map car (cadr expr)) (map cadr (cadr expr)) variables)])
       (if bound
           (value-of checker (caddr expr) (append bound variables))
           nothing))]
    [(equal? (car expr) 'begin)
     (let loop ([parts (cdr expr)])
       (cond
         [(null? parts) nothing]
         [(null? (cdr parts)) (value-of checker (car parts) variables)]
         [(runs-to-nothing-seen? (car parts) (value-of checker (car parts) variables)) (loop (cdr parts))]
         [else nothing]))]
    [(member (car expr) '(lambda define set! return!)) nothing]
    [else (call-value checker expr variables)]))

;; `names` bound to what `exprs` come to, as variables, or #f when one of
;; them ran something not seen
(define (values-bound checker names exprs variables)
  (bound-to-values names exprs (map (lambda (expr) (value-of checker expr variables)) exprs)))

;; The same, given what each of `exprs` came to
(define (bound-to-values names exprs values)
  (let loop ([names names]
             [exprs exprs]
             [values values]
             [bound '()])
    (cond
      [(null? names) bound]
      [(runs-to-nothing-seen? (car exprs) (car values))
       (loop (cdr names) (cdr exprs) (cdr values) (cons (cons (car names) (car values)) bound))]
      [else #f])))

;; What `function`, a lambda as data, returns given `arguments`
(define (applied-function checker function arguments)
  (define parameters (cadr function))
  (cond
    [(not (spend-step! checker)) nothing]
    [(not (= (length parameters) (length arguments))) nothing]
    [else
     (set-box! (Checker-unconfirmed checker) #t)
     (value-of checker (caddr function) (map cons parameters arguments))]))

(define undecided 'undecided)

;; What `(#%list-of? passes? value)` returns: whether `value` is a list
;; whose elements all pass. `undecided` when that is not known. The same for
;; `#%vector-of?` and a vector, where `sequence` is 'vector.
(define (all-inside-pass checker sequence passes known variables)
  (define each (and (pair? passes) (equal? (car passes) 'lambda) (= (length (cadr passes)) 1) (car (cadr passes))))
  (define elements
    (and (known-constant? known)
         (cond
           [(and (equal? sequence 'list) (list? (cadr known))) (cadr known)]
           ;; A vector written in the program can't be changed
           [(and (equal? sequence 'vector) (vector? (cadr known))) (vector->list (cadr known))]
           [else #f])))
  (cond
    [(not each) undecided]
    [elements
     (let loop ([elements elements]
                [all #t])
       (cond
         [(null? elements) all]
         [(not (spend-step! checker)) undecided]
         [else
          (let ([passed (truth-of checker
                                  (caddr passes)
                                  (cons (cons each (known-constant (car elements))) variables))])
            (cond
              [(equal? passed #f) #f]
              [(equal? passed #t) (loop (cdr elements) all)]
              [else (loop (cdr elements) undecided)]))]))]
    [(or (known-constant? known) (never-accepted? (if (equal? sequence 'list) '#%prim.list? '#%prim.vector?) known)) #f]
    [else undecided]))

;; Whether the builtin predicate `name` refuses every value `known` could be,
;; going by its type
(define (never-accepted? name known)
  (and (or (known-as? known 'type) (known-as? known 'sized))
       (last known)
       (equal? (type-decides name (last known)) #f)))

;; What the predicate of a struct returns: #f for a constant, since none is
;; a struct, and for a type no struct has. A struct can be made to be
;; called, so it is among what `procedure?` could accept.
(define (struct-predicate-value known)
  (if (or (known-constant? known) (never-accepted? '#%prim.procedure? known))
      (known-constant #f)
      nothing))

;; A builtin called with constants, when it can be run here. A call that
;; raises is left to raise when the program runs.
(define (builtin-value name arguments)
  (define primitive (and (runs-when-compiling? name) (constant-primitive name)))
  (if primitive
      (with-handler (lambda (_) nothing) (known-constant (apply primitive (map cadr arguments))))
      nothing))

(define (decided-by-type name type)
  (define decided (and type (type-decides name type)))
  (if (boolean? decided)
      (known-constant decided)
      nothing))

;; What a call in a test returns
(define (call-value checker call variables)
  (define function (car call))
  (define arguments (map (lambda (expr) (value-of checker expr variables)) (cdr call)))
  (cond
    [(equal? function (library-name "unsupplied-arg?"))
     (cond
       [(not (= (length arguments) 1)) nothing]
       [(equal? (car arguments) unsupplied) (known-constant #t)]
       [(or (known-constant? (car arguments)) (known-as? (car arguments) 'sized)) (known-constant #f)]
       [else nothing])]
    [(member function (list (library-name "#%list-of?") (library-name "#%vector-of?")))
     (if (= (length arguments) 2)
         (let ([passes (all-inside-pass checker
                                        (if (equal? function (library-name "#%list-of?")) 'list 'vector)
                                        (cadr call)
                                        (cadr arguments)
                                        variables)])
           (if (boolean? passes)
               (known-constant passes)
               nothing))
         nothing)]
    ;; All that is known of a hash is whether the value is one
    [(equal? function (library-name "#%hash-of?"))
     (if (and (= (length arguments) 3)
              (let ([known (caddr arguments)])
                (or (and (known-constant? known) (not (hash? (cadr known))))
                    (never-accepted? '#%prim.hash? known))))
         (known-constant #f)
         nothing)]
    ;; A function called where it is written is a `let`
    [(and (pair? function) (equal? (car function) 'lambda))
     (let ([bound (and (list? (cadr function))
                       (= (length (cadr function)) (length arguments))
                       (bound-to-values (cadr function) (cdr call) arguments))])
       (if bound
           (value-of checker (caddr function) (append bound variables))
           nothing))]
    [(not (symbol? function)) nothing]
    [(and (= (length arguments) 1) (hash-try-get (Checker-structs checker) function))
     (struct-predicate-value (car arguments))]
    [(hash-try-get (Checker-pure checker) function)
     (applied-function checker (hash-ref (Checker-pure checker) function) arguments)]
    [(and (= (length arguments) 1) (known-as? (car arguments) 'sized))
     (let ([shape (cadr (car arguments))])
       (if (member (symbol->string function) (length-builtins (Shape-sequence shape)))
           (begin
             (set-box! (Checker-unconfirmed checker) #t)
             (known-constant (Shape-length shape)))
           (decided-by-type function (caddr (car arguments)))))]
    [(and (= (length arguments) 1) (known-as? (car arguments) 'type))
     (decided-by-type function (cadr (car arguments)))]
    [(all? known-constant? arguments) (builtin-value function arguments)]
    [else nothing]))

(define (unsupplied-test? test)
  (and (pair? test) (equal? (car test) (library-name "unsupplied-arg?"))))

;; Whether `test` passes: #t, #f, or `undecided`
(define (truth-of checker test variables)
  (cond
    [(and (pair? test) (equal? (car test) 'if))
     (let ([first (truth-of checker (list-ref test 1) variables)])
       (cond
         [(equal? first #t) (truth-of checker (list-ref test 2) variables)]
         [(equal? first #f) (truth-of checker (list-ref test 3) variables)]
         ;; Whether an argument was left out is not known for one that was
         ;; given: it could be the value that stands for that
         [(unsupplied-test? (list-ref test 1))
          (let ([then (truth-of checker (list-ref test 2) variables)])
            (if (and (boolean? then) (equal? then (truth-of checker (list-ref test 3) variables)))
                then
                undecided))]
         [else undecided]))]
    [else
     (let ([known (value-of checker test variables)])
       (if (known-constant? known)
           (and (cadr known) #t)
           undecided))]))

;; What each argument of a call is, when the call gives `parameters` what
;; they need: `keyword` for the keyword that says which parameter the next
;; one is for, or the position of the parameter it is the value of. #f when
;; the call does not fit.
(define (arguments-given parameters arguments)
  (define (keyword-of stx)
    (let ([e (syntax-e stx)]) (and (keyword? e) e)))
  (define (place-for keyword given)
    (let loop ([parameters parameters]
               [position 0])
      (cond
        [(null? parameters) #f]
        [(and (not (member position given)) (equal? (car (car parameters)) keyword)) position]
        [else (loop (cdr parameters) (+ position 1))])))
  (let loop ([arguments arguments]
             [given '()]
             [found '()]
             [awaited #f])
    (cond
      [(null? arguments)
       (and (not awaited)
            (let all-given? ([parameters parameters]
                           [position 0])
              (or (null? parameters)
                  (and (or (member position given) (cadr (car parameters)))
                       (all-given? (cdr parameters) (+ position 1)))))
            (reverse found))]
      [awaited (loop (cdr arguments) given (cons awaited found) #f)]
      [else
       (let* ([keyword (keyword-of (car arguments))]
              [position (place-for keyword given)])
         (and position
              (if keyword
                  (loop (cdr arguments) (cons position given) (cons 'keyword found) position)
                  (loop (cdr arguments) (cons position given) (cons position found) #f))))])))

;; What is known of an argument where the call is, with the types `type-of` gives
(define (known-argument checker argument scope type-of)
  (define (known-type type)
    (if type
        (list 'type type)
        nothing))
  (match-syntax argument
    [(list 'quote _) (value-of checker (program-datum argument) '())]
    [(list (or 'lambda 'if 'let 'begin 'define 'set! 'return!) _ ...) nothing]
    [(list head elements ...)
     ;; A list of constants is one itself
     (let* ([listed (and (identifier? head) (equal? (name-string head) "#%prim.list"))]
            [elements (if listed
                          (map (lambda (element) (value-of checker (program-datum element) '())) elements)
                          '())])
       (cond
         [(and listed (all? known-constant? elements)) (known-constant (map cadr elements))]
         [(shape-of argument) (list 'sized (shape-of argument) (type-of argument))]
         [else (known-type (type-of argument))]))]
    [_
     (cond
       [(not (identifier? argument)) (value-of checker (program-datum argument) '())]
       [(held-at checker argument scope)
        (let ([held (held-at checker argument scope)])
          (list 'sized (Held-shape held) (or (type-of argument) (Held-type held))))]
       [else (known-type (type-of argument))])]))

;; What is known of each parameter of the function `call` calls
(define (known-arguments checker record given arguments scope type-of)
  (define known
    (map (lambda (which argument)
           (if (equal? which 'keyword)
               #f
               (cons which (known-argument checker argument scope type-of))))
         given
         arguments))
  (map (lambda (position)
         (cons (argument-name position)
               (let ([found (assoc position (filter (lambda (x) x) known))])
                 (if found
                     (cdr found)
                     unsupplied))))
       (range 0 (length (record-ref record 'parameters)))))

;; A name without the prefix of the module that defines it
(define (name-in-module name)
  (last (split-many (if (symbol? name) (symbol->string name) name) prefix-end)))

(define (contracted-name slow)
  (trim-end-matches (if (symbol? slow) (symbol->string slow) slow) slow-suffix))

;; What a message calls the argument at `position`
(define (argument-called record position)
  (define parameters (record-ref record 'parameters))
  (define keyword (car (list-ref parameters position)))
  (if keyword
      (to-string keyword)
      (to-string (+ 1 (length (filter (lambda (parameter) (not (car parameter))) (take parameters position)))))))

;; What to say of a call that `failed`, one of the record's tests of the
;; arguments, always refuses
(define (violation-message record failed variables)
  (define subject (car failed))
  (define written (caddr failed))
  (define (known-at position)
    (cdr (list-ref variables position)))
  (define reason
    (if (int? subject)
        (let ([known (known-at subject)])
          (string-append "argument "
                         (argument-called record subject)
                         " is "
                         (cond
                           [(known-constant? known) (value-shown (cadr known))]
                           [(known-as? known 'type) (string-append "of type " (type-shown (cadr known)))]
                           [(known-as? known 'sized) (shape-shown (cadr known))]
                           [else "what it is"])
                         ", which "
                         written
                         " refuses"))
        (string-append "its #:pre condition " written " is false")))
  ;; The lengths the contract could have compared with
  (define lengths
    (map (lambda (position)
           (let ([known (known-at position)])
             (if (and (known-as? known 'sized) (not (equal? position subject)))
                 (string-append ", and argument " (argument-called record position) " is " (shape-shown (cadr known)))
                 "")))
         (range 0 (length variables))))
  (string-append "this call always breaks the contract of "
                 (contracted-name (name-in-module (record-ref record 'slow)))
                 ": "
                 reason
                 (apply string-append lengths)))

;; A value as a message shows it: as it is written in a program
(define (value-shown value)
  (let ([port (open-output-string)])
    (write value port)
    (get-output-string port)))

;; Where `call` is in the source, when it names the function it calls
(define (named-call-place call)
  (and (identifier? (car (syntax-e call))) (place-of-call call)))

;; A place in the source as part of a name, for a definition made for it
(define (place-in-a-name place)
  (string-append (to-string (or (list-ref place 2) 0))
                 ":"
                 (to-string (list-ref place 0))
                 ":"
                 (to-string (list-ref place 1))))

;; What a call is reported with when it breaks the contract: where to report
;; it, and the module that made the call when that is known
(define (quoted-site place module)
  (list 'quote (list place module)))

;; The site of a call at `place`, made by the module `place` is in
(define (site-at place)
  (quoted-site place (and (list-ref place 2) (source-path (list-ref place 2)))))

;; `function`, a name, as what `call` calls: where the function it called was
(define (as-operator call function)
  (named-at (car (syntax-e call)) function))

;; `parts`, a call as data whose head is a name, at the place of `call`. A
;; report found to be certain once the call is inlined is placed by these.
(define (placed-at call parts)
  (listed-at call (cons (as-operator call (car parts)) (map unplaced-code (cdr parts)))))

(define (copy-made? checker name)
  (hash-contains? (unbox (Checker-copied checker)) name))

;; Has `definitions` put before the form being checked, as what defines `name`
(define (make-copy! checker name definitions)
  (set-box! (Checker-copied checker) (hash-insert (unbox (Checker-copied checker)) name #t))
  (set-box! (Checker-copies checker) (append (unbox (Checker-copies checker)) (map unplaced-code definitions))))

(define (still-unbound? checker name)
  (hash-contains? (unbox (Checker-unbound checker)) name))

(define (times-assigned checker name)
  (or (hash-try-get (Checker-assigned checker) name) 0))

;; `call` as a call of the function that makes the checks and takes the
;; place of the call to report at. A call with no place in the source is
;; left as it is, and is reported where the contract is.
(define (call-at-site call record)
  (define place (named-call-place call))
  (define parts (syntax-e call))
  (if place
      (rebuild call
               (cons (as-operator call (record-ref record 'sited)) (cons (unplaced-code (site-at place)) (cdr parts))))
      call))

;; Points `call` at a copy of the function it calls that reports where the
;; call is, when the function is one `bind/c` made for a contract that is
;; not written out. The copy is made once, before the form the call is in
;; runs, so the function has to be bound by then.
(define (call-copy-at-site checker call)
  (define parts (syntax-e call))
  (define name (and (pair? parts) (identifier-name (car parts))))
  (define place (and name
                     (hash-contains? (Checker-general checker) name)
                     (not (still-unbound? checker name))
                     (<= (times-assigned checker name) 1)
                     (named-call-place call)))
  (if place
      (let ([copy (name-with-suffix name (string-append sited-suffix "##" (place-in-a-name place)))])
        (unless (copy-made? checker copy)
          (make-copy! checker
                      copy
                      (list (list 'define copy (list (library-name "#%contract-at-site") name (site-at place))))))
        (rebuild call (cons (as-operator call copy) (cdr parts))))
      call))

;; Points `reference`, a contracted function used as a value, at a copy of
;; the function for the module the reference is in. Whatever calls it, a
;; violation blames that module, and is reported where the contract is. A
;; module has one copy of a function.
(define (use-copy-for-module checker reference)
  (define name (identifier-name reference))
  (define record (and (= (times-assigned checker name) 0) (hash-try-get (Checker-written checker) name)))
  (define location
    (if record
        (record-ref record 'location)
        (and (<= (times-assigned checker name) 1) (hash-try-get (Checker-general checker) name))))
  (define made (if record (record-ref record 'slow) name))
  (define source (list-ref (syntax-span reference) 2))
  (define module (and location (not (still-unbound? checker made)) (int? source) (source-path source)))
  (if module
      (let ([copy (name-with-suffix name (string-append "##contract-in##" (to-string source)))]
            [site (quoted-site location module)])
        (unless (copy-made? checker copy)
          (make-copy! checker
                      copy
                      (if record
                          (list (checking-definition record copy site '())
                                (list (library-name "#%contract-attach") copy made))
                          (list (list 'define copy (list (library-name "#%contract-at-site") name site))))))
        (named-at reference copy))
      reference))

;; For each function argument of `call` that is a name of a module or a
;; builtin, never assigned: a definition of the function passed on in its
;; place, made once with its contract attached, before the form the call is
;; in runs. Returns each one's position and name. Any other argument gets
;; its function made where the call is, each time it runs.
(define (wrappers-made-once checker record call given)
  (define slow (record-ref record 'slow))
  ;; The contract of the argument has to be bound by then
  (define place (and (not (still-unbound? checker slow)) (named-call-place call)))
  (define (global? value)
    (let ([name (name-string value)])
      (and name
           (or (not (null? (cdr (split-many name prefix-end)))) (starts-with? name "#%prim."))
           (= (times-assigned checker (identifier-name value)) 0))))
  (define (made-for which value)
    (let ([wrapped (and place (int? which) (assoc which (record-ref record 'wrapped)))])
      (and wrapped
           (global? value)
           ;; Two calls a macro wrote have the same place, so the function
           ;; wrapped is part of the name
           (let ([name (name-with-suffix (contracted-name slow)
                                 (string-append "##contract-wrapper"
                                                (to-string which)
                                                "##"
                                                (name-string value)
                                                "##"
                                                (place-in-a-name place)))])
             (unless (copy-made? checker name)
               (make-copy! checker
                           name
                           (list (list 'define
                                       name
                                       (argument-wrapper record
                                                         wrapped
                                                         value
                                                         (site-at place)
                                                         (lambda (reporter arguments)
                                                           (placed-at call (cons reporter arguments)))))
                                 (contract-attached record which name))))
             (cons which name)))))
  (filter (lambda (x) x) (map made-for given (cdr (syntax-e call)))))

;; `call` with the checks of its contract written out where it is: the tests
;; in `left`, then the function without its contract, then the checks of the
;; result. Each test comes with why it is left: `undecided`, or
;; `being-verified` for one the compiler decided passes and that is there to
;; confirm it. One the compiler could not decide is reported when it fails,
;; with the site of the call.
(define (checked-at-call record call given left wrappers)
  (define arguments (cdr (syntax-e call)))
  (define positions (filter int? given))
  (define slow (record-ref record 'slow))
  (define forwarded
    (map (lambda (which value) (if (int? which) (argument-name which) value)) given arguments))
  (define bindings
    (append
     (filter (lambda (x) x)
             (map (lambda (which value)
                    (and (int? which)
                         ;; A function argument whose wrapper is made already goes in as that
                         (list (argument-name which)
                               (let ([made (assoc which wrappers)])
                                 (if made
                                     (cdr made)
                                     value)))))
                  given
                  arguments))
     ;; The tests and the report of a result read every parameter
     (map (lambda (position) (list (argument-name position) (library-name "the-unsupplied-arg")))
          (filter (lambda (position) (not (member position positions)))
                  (range 0 (length (record-ref record 'parameters)))))))
  ;; A call with no place in the source is reported where the contract is
  (define place (named-call-place call))
  (define at (if place (site-at place) (quoted-site (record-ref record 'location) #f)))
  (define (call-of function leading)
    (listed-at call (cons (as-operator call function) (map unplaced-code (append leading forwarded)))))
  (define (report-call reporter arguments)
    (placed-at call (cons reporter arguments)))
  (define body
    (with-wrapped-arguments record
                            (checked-call output-name
                                          (call-of (record-ref record 'raw) '())
                                          (record-ref record 'results)
                                          (placed-at call (result-violation record at)))
                            at
                            (map car wrappers)
                            report-call))
  (define (failed-check why)
    (if (equal? why 'being-verified)
        (list (library-name "#%contract-proof-failed") (contracted-name (name-in-module slow)))
        (call-of (library-name "#%contract-violation") (list slow at))))
  (unplaced-code (list 'let
              bindings
              (let loop ([left left])
                (if (null? left)
                    body
                    (list 'if (cadr (car (car left))) (loop (cdr left)) (failed-check (cdr (car left)))))))))

;; Reports `call` as one that always breaks its contract
(define (report-violation! call message)
  (define place (named-call-place call))
  (when place
    (report-contract-violation! place message)))

;; What to say of `call` when `test`, which the types alone leave undecided,
;; always fails given what contracts say of the arguments. #f when it
;; doesn't.
(define (refused-given-contracts checker record test given call scope)
  (define type-of (Checker-type-given-contracts checker))
  (and type-of
       (let ([variables (known-arguments checker record given (cdr (syntax-e call)) scope type-of)])
         (and (equal? (truth-of checker (cadr test) variables) #f) (violation-message record test variables)))))

;; Whether `test` of `record` passes at `call`, as `truth-of` gives it, and
;; what to say of the call when it always fails, or #f, as a pair
(define (test-decided checker record test variables given call scope)
  (set-box! (Checker-unconfirmed checker) #f)
  (let ([passes (truth-of checker (cadr test) variables)])
    (cons passes
          (cond
            [(equal? passes #t) #f]
            [(equal? passes #f) (violation-message record test variables)]
            [else (refused-given-contracts checker record test given call scope)]))))

;; `call`, a call of the function `record` is of, checked: `given` says what
;; each of its arguments is
(define (check-contracted-call checker record call given scope)
  (define variables (known-arguments checker record given (cdr (syntax-e call)) scope (Checker-type-of checker)))
  (define verified (contract-checks-setting 'verify))
  (define kept (contract-checks-setting 'keep-proven-checks))
  (set-box! (Checker-fuel checker) most-steps-for-a-call)
  ;; The tests the call still has to make, each with why, and how many were decided
  (let loop ([tests (record-ref record 'arguments)]
             [left '()]
             [decided 0])
    (if (pair? tests)
        (let* ([test (car tests)]
               [outcome (test-decided checker record test variables given call scope)]
               [passes (car outcome)]
               [refused (cdr outcome)]
               [confirmed (not (unbox (Checker-unconfirmed checker)))])
          (cond
            [refused
             (report-violation! call refused)
             (call-at-site call record)]
            [(not (equal? passes #t)) (loop (cdr tests) (cons (cons test 'undecided) left) decided)]
            [(or verified kept) (loop (cdr tests) (cons (cons test 'being-verified) left) (+ decided 1))]
            ;; A proof that used a length or ran a function of the program
            ;; is not relied on yet, only verified
            [confirmed (loop (cdr tests) left (+ decided 1))]
            [else (loop (cdr tests) (cons (cons test 'undecided) left) decided)]))
        (let* ([left (reverse left)]
               [undecided (length (filter (lambda (test) (equal? (cdr test) 'undecided)) left))]
               ;; The function that makes the checks reads its keyword and
               ;; optional arguments out of a list, which the call can do
               ;; without. One that wraps a function argument does that
               ;; around the call of the function itself, which is only
               ;; inlined when written here.
               [listed (not (all? (lambda (parameter) (not (or (car parameter) (cadr parameter))))
                                  (record-ref record 'parameters)))]
               [wraps (pair? (record-ref record 'wrapped))])
          (cond
            [(or kept
                 (> undecided most-tests-at-a-call)
                 (and (> undecided 0) (= decided 0) (not listed) (not wraps)))
             (call-at-site call record)]
            [(and (null? left) (null? (record-ref record 'results)) (not wraps))
             (rebuild call (cons (as-operator call (record-ref record 'raw)) (cdr (syntax-e call))))]
            [else
             (checked-at-call record call given left (wrappers-made-once checker record call given))])))))

;; Reports `call`, a call of the function `record` is of, when one of its
;; tests always fails. The call is left as it is.
(define (report-refused-call! checker record call given scope)
  (define variables (known-arguments checker record given (cdr (syntax-e call)) scope (Checker-type-of checker)))
  (set-box! (Checker-fuel checker) most-steps-for-a-call)
  (let loop ([tests (record-ref record 'arguments)])
    (when (pair? tests)
      (let ([refused (cdr (test-decided checker record (car tests) variables given call scope))])
        (if refused
            (report-violation! call refused)
            (loop (cdr tests)))))))

;; The forms of the program outside its modules, with the ones inside a
;; `begin` in place of it
(define (forms-outside-modules forms)
  (apply append
         (map (lambda (form)
                (match-syntax form
                  [(list 'begin inner ...)
                   (if (module-forms form)
                       '()
                       (forms-outside-modules inner))]
                  [_ (list form)]))
              forms)))

;; The names earlier programs had outside their modules for what modules
;; provide under a contract, as `module-imports` gives them
(define (imports-remembered)
  (hash-keyed-by car (lambda (import) (cons (cadr import) (caddr import))) (program-imports-remembered)))

;; Has later programs told the names this one leaves for what modules
;; provide under a contract: each of `imports` that nothing assigns, and
;; that is among `contracted` or is as it was `before`. A module's records
;; are only read for a program that uses it, so a name left alone is kept.
(define (remember-imports! imports before contracted assigned)
  (define kept
    (filter (lambda (name)
              (and (not (hash-try-get assigned name))
                   (or (hash-contains? contracted name)
                       (equal? (hash-try-get before name) (hash-ref imports name)))))
            (hash-keys->list imports)))
  (unless (and (hash-empty? before) (null? kept))
    (remember-program-imports!
     (map (lambda (name) (list name (car (hash-ref imports name)) (cdr (hash-ref imports name)))) kept))))

;; The names the program has outside its modules for the contracted
;; functions modules provide, as a hash from each to the name of the
;; function that makes the checks. `before` has the ones earlier programs
;; left. Such a name can be defined again by a later program, so a call by
;; it is only reported, never changed.
(define (program-aliases exprs before provided assigned)
  (define imports (imports-after before (forms-outside-modules exprs)))
  (let ([contracted (imports-provided imports 'contracted provided assigned)])
    (remember-imports! imports before contracted assigned)
    (hash-keyed-by (lambda (name) name) (lambda (name) (car (hash-ref contracted name))) (hash-keys->list contracted))))

;; `written`, the records by the names of the functions that make the
;; checks, and also by each name a module has for one that another module
;; provides under a different name. A module's name can't be defined again,
;; so a call by it is checked like any other.
(define (with-module-imports written exprs provided assigned)
  (define (with-imports forms written)
    (let ([contracted (imports-provided (module-imports forms) 'contracted provided assigned)])
      (let loop ([names (hash-keys->list contracted)]
                 [written written])
        (if (null? names)
            written
            (let ([record (hash-try-get written (car (hash-ref contracted (car names))))])
              (loop (cdr names)
                    (if record
                        (hash-insert written (car names) record)
                        written)))))))
  (let loop ([forms exprs]
             [written written])
    (if (null? forms)
        written
        (let ([inner (module-forms (car forms))])
          (loop (cdr forms)
                (if inner
                    (with-imports inner written)
                    written))))))

;; The record of the function `call` calls by one of the program's own
;; names for it, when no variable around the call has that name
(define (record-by-alias checker name scope)
  (define checked (and name (not (assoc name scope)) (hash-try-get (Checker-aliases checker) name)))
  (and checked (hash-try-get (Checker-written checker) checked)))

;; `call` checked, when it calls a contracted function by name
(define (check-call checker call scope)
  (define parts (syntax-e call))
  (define name (identifier-name (car parts)))
  (define record (and name (= (times-assigned checker name) 0) (hash-try-get (Checker-written checker) name)))
  (define given (and record (arguments-given (record-ref record 'parameters) (cdr parts))))
  (define aliased (and (not record) (record-by-alias checker name scope)))
  (define given-by-alias (and aliased (arguments-given (record-ref aliased 'parameters) (cdr parts))))
  (when given-by-alias
    (report-refused-call! checker aliased call given-by-alias scope))
  (if given
      (check-contracted-call checker record call given scope)
      (call-copy-at-site checker call)))

;; `stx` with its calls checked. `scope` has the variables around it,
;; innermost first, each with what is known of the length of the value it
;; holds. `depth` is 'outside-functions or 'in-function.
(define (checked-form checker stx scope depth)
  (define (checked-inside form)
    (checked-form checker form scope depth))
  (match-syntax stx
    [(list 'quote _) stx]
    [(list (and keyword 'define) name body)
     ;; What a module provides is the function itself, for each module that
     ;; requires it to make its own copy of
     (if (starts-with? (name-string name) "__module-")
         stx
         (let ([body (checked-inside body)])
           ;; A definition at the top of a module holds what it was given from then on
           (when (equal? depth 'outside-functions)
             (let ([bound (bound-variable checker name body #f)])
               (when (cdr bound)
                 (set-box! (Checker-scope checker) (cons bound (unbox (Checker-scope checker)))))))
           (rebuild stx (list keyword name body))))]
    [(list (and keyword 'set!) name value) (rebuild stx (list keyword name (checked-inside value)))]
    [(list (and keyword 'lambda) (and parameters (list names ...)) body)
     (rebuild stx
              (list keyword
                    parameters
                    (checked-form checker
                             body
                             (append (map (lambda (name) (cons (identifier-name name) #f)) names) scope)
                             'in-function)))]
    [(list (and keyword 'let) (and bindings (list pairs ...)) body)
     (let* ([values (map (lambda (pair) (checked-inside (binding-value pair))) pairs)]
            [names (map (lambda (pair) (car (syntax-e pair))) pairs)]
            [bound (map (lambda (name value) (bound-variable checker name value body)) names values)])
       (rebuild stx
                (list keyword
                      (rebuild bindings
                               (map (lambda (pair name value) (rebuild pair (list name value))) pairs names values))
                      (checked-form checker body (append bound scope) depth))))]
    [(list (and keyword (or 'if 'begin 'return!)) parts ...) (rebuild stx (cons keyword (map checked-inside parts)))]
    ;; A function called where it is written is a `let`
    [(list (and function (list (and keyword 'lambda) (and parameters (list names ...)) body)) arguments ...)
     #:when (and (not (lambda-rest? function)) (= (length names) (length arguments)))
     (let* ([values (map checked-inside arguments)]
            [bound (map (lambda (name value) (bound-variable checker name value body)) names values)])
       (rebuild stx
                (cons (rebuild function
                               (list keyword parameters (checked-form checker body (append bound scope) depth)))
                      values)))]
    [(list head arguments ...)
     ;; The function a call names is called, and not used as a value
     (check-call checker
                 (rebuild stx (cons (if (identifier? head) head (checked-inside head)) (map checked-inside arguments)))
                 scope)]
    [_
     (if (identifier? stx)
         (use-copy-for-module checker stx)
         stx)]))

;; The function `bind/c` made that `form` binds, when it is one of `made`
(define (bound-here form made)
  (define (one-of name)
    (and (hash-contains? made (identifier-name name)) (identifier-name name)))
  (match-syntax form
    [(list 'define _ (list 'lambda _ _)) #f]
    [(list 'define name (list _ ...)) (one-of name)]
    [(list 'set! name _) (one-of name)]
    [_ #f]))

;; Each of `forms` checked in the order they run, with the definitions made
;; while checking one put before it
;; `where` is 'module for the forms of a module, and 'program for the rest.
(define (checked-in-order checker forms where)
  (let loop ([forms forms]
             [done '()])
    (if (null? forms)
        (reverse done)
        (let* ([form (car forms)]
               [inner (and (equal? where 'program) (module-forms form))]
               [form (if inner
                         (rebuild form (cons (car (syntax-e form)) (checked-in-order checker inner 'module)))
                         (checked-form checker form '() 'outside-functions))]
               [copies (unbox (Checker-copies checker))]
               [bound (bound-here form (Checker-made checker))])
          (set-box! (Checker-copies checker) '())
          (when bound
            (set-box! (Checker-unbound checker) (hash-remove (unbox (Checker-unbound checker)) bound)))
          (loop (cdr forms) (cons form (append (reverse copies) done)))))))

;; Whether `exprs` use one of `names`, a hash, outside quoted data
(define (uses-one? exprs names)
  (define (uses? stx)
    (match-syntax stx
      [(list 'quote _) #f]
      [(list parts ...) (not (all? (lambda (part) (not (uses? part))) parts))]
      [_ (and (identifier? stx) (hash-contains? names (identifier-name stx)))]))
  (not (all? (lambda (form) (not (uses? form))) exprs)))

;; What `test` passing says the value named `subject` is. `test` is a
;; predicate call, or `and/c` and `or/c` of them as `if`s.
(define (accepted-by test subject)
  (cond
    [(not (pair? test)) 'top]
    [(and (= (length test) 2) (symbol? (car test)) (equal? (cadr test) subject)) (list 'predicate (car test))]
    [(and (equal? (car test) 'if) (= (length test) 4) (equal? (list-ref test 3) #f))
     (both-accepted (accepted-by (list-ref test 1) subject) (accepted-by (list-ref test 2) subject))]
    [(and (equal? (car test) 'if) (= (length test) 4) (equal? (list-ref test 2) #t))
     (let ([first (accepted-by (list-ref test 1) subject)]
           [second (accepted-by (list-ref test 3) subject)])
       (if (or (equal? first 'top) (equal? second 'top))
           'top
           (list 'either first second)))]
    [else 'top]))

(define (both-accepted first second)
  (cond
    [(equal? first 'top) second]
    [(equal? second 'top) first]
    [else (list 'both first second)]))

(define (all-accepted tests subject)
  (if (null? tests)
      'top
      (both-accepted (accepted-by (car tests) subject) (all-accepted (cdr tests) subject))))

;; What the contract of `record` says of the values in the program, for the
;; type inference to take as known
(define (types-said record)
  (define parameters (record-ref record 'parameters))
  (define by-position (all? (lambda (parameter) (not (or (car parameter) (cadr parameter)))) parameters))
  (define arguments
    (if by-position
        (map (lambda (position)
               (all-accepted (map cadr
                                  (filter (lambda (test) (equal? (car test) position)) (record-ref record 'arguments)))
                             (argument-name position)))
             (range 0 (length parameters)))
        '()))
  (define result (all-accepted (record-ref record 'results) output-name))
  (define raw (record-ref record 'raw))
  (if (and (equal? result 'top) (all? (lambda (type) (equal? type 'top)) arguments))
      '()
      (append
       ;; The function without its contract is called once the checks have
       ;; passed. A function that calls itself does so without them.
       (if (and by-position (ends-with? (symbol->string raw) "##contract-raw") (not (record-ref record 'recursive)))
           (list (list 'entered raw arguments))
           '())
       (list (list 'reported (record-ref record 'slow) result)
             (list 'checked (record-ref record 'checked) 0 arguments result)
             (list 'checked (record-ref record 'sited) 1 arguments result)))))

(define (declare-types-said! written assigned)
  (define said
    (apply append
           (map types-said
                (filter (lambda (record) (not (hash-try-get assigned (record-ref record 'checked)))) written))))
  (declare-contract-types!
   (if (null? said)
       '()
       (append said
               (map (lambda (report) (list 'reports (library-name report)))
                    '("#%contract-violation" "#%contract-result-violation" "#%dependent-result-violation"))))))

;; A hash with, for each of `items`, what `value-of-item` gives under what
;; `key-of` gives
(define (hash-keyed-by key-of value-of-item items)
  (let loop ([items items]
             [found (hash)])
    (if (null? items)
        found
        (loop (cdr items) (hash-insert found (key-of (car items)) (value-of-item (car items)))))))

(define (check-contract-calls exprs)
  (define records (if (contract-library-prefix) (records-known exprs) '()))
  (define written (records-of 'written records))
  (define general (records-of 'general records))
  (define imports-before (imports-remembered))
  (cond
    [(and (null? written) (null? general))
     ;; A name defined again or assigned is not an import after this
     (unless (hash-empty? imports-before)
       (remember-imports! (imports-after imports-before (forms-outside-modules exprs))
                          imports-before
                          (hash)
                          (assignment-counts exprs)))
     exprs]
    [else
     (let* ([assigned (assignment-counts exprs)]
            [provided (records-of 'provided records)]
            [written-by-name (with-module-imports
                              (hash-keyed-by (lambda (record) (record-ref record 'checked))
                                             (lambda (record) record)
                                             written)
                              exprs
                              provided
                              assigned)]
            [general-by-name (hash-keyed-by (lambda (record) (record-ref record 'bound))
                                    (lambda (record) (record-ref record 'location))
                                    general)]
            ;; Every function `bind/c` made that a copy can be made of
            [made (hash-keyed-by (lambda (name) name)
                         (lambda (_) #t)
                         (append (map (lambda (record) (record-ref record 'slow)) written)
                                 (map (lambda (record) (record-ref record 'bound)) general)))]
            [pure (hash-keyed-by car
                         cadr
                         (apply append
                                (map (lambda (record) (record-ref record 'functions))
                                     (records-of 'pure records))))]
            [structs (hash-keyed-by (lambda (name) name)
                                    (lambda (_) #t)
                                    (apply append
                                           (map (lambda (record) (or (record-ref record 'structs) '()))
                                                (records-of 'pure records))))]
            [aliases (program-aliases exprs imports-before provided assigned)]
            [unbound (box (hash))]
            [trusted (contract-checks-setting 'trust-contract-facts)])
       (declare-types-said! written assigned)
       (cond
         [(not (or (uses-one? exprs written-by-name) (uses-one? exprs general-by-name) (uses-one? exprs aliases)))
          exprs]
         [else
          (contracts-rewritten!)
          ;; The ones this program binds, which a copy can't be made of before then
          (each-form (lambda (form)
                       (let ([bound (bound-here form made)])
                         (when bound
                           (set-box! unbound (hash-insert (unbox unbound) bound #t)))))
                     exprs)
          ;; When what the contracts say only finds violations, the types
          ;; without it decide which checks pass
          (checked-in-order (Checker written-by-name
                                     general-by-name
                                     made
                                     pure
                                     structs
                                     aliases
                                     assigned
                                     unbound
                                     (box '())
                                     (box (hash))
                                     (box '())
                                     (box 0)
                                     (box #f)
                                     (if trusted form-type-given-contracts form-type)
                                     (if trusted #f form-type-given-contracts))
                            exprs
                            'program)]))]))

(register-pass! 'check-contract-calls
                'check-contract-calls
                'steel
                (lambda (exprs context) (check-contract-calls exprs)))
