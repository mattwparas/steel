;; The compiler passes for contracts (STEEL_CONTRACT_CHECKING_PLAN.md).
;;
;; `write-contracts` gives a function under a contract a function that makes
;; the contract's checks as plain tests, and keeps a record of what the
;; contract asks of a call. `check-contract-calls` compares each call with
;; that record where the call is written.

(require-builtin #%private/steel/pass-support)
(require "#%private/steel/match")
(require "#%private/steel/passes")

;; What the pass that checks calls shares with the one that writes contracts
;; out (scheme/modules/contract-calls.scm)
(provide write-contracts
         prefix-end
         slow-suffix
         sited-suffix
         record-suffix
         name-string
         name-with-suffix
         library-name
         argument-name
         argument-names
         output-name
         unplaced-code
         named-at
         listed-at
         guarded-by-tests
         checked-call
         program-datum
         module-forms
         assignment-counts
         runs-when-compiling?
         record-ref
         record-held
         record-kept
         forwarded-call
         result-violation
         argument-wrapper
         contract-attached
         with-wrapped-arguments
         checking-definition)

;; ---------------------------------------------------------------------------
;; Names

;; What separates a module's prefix from a name in it
(define prefix-end "__%#__")

(define slow-suffix "##contract-slow")
(define raw-suffix "##contract-raw")
(define sited-suffix "##contract-at")
(define record-suffix "##contract-record")

(define (name-string stx)
  (define name (identifier-name stx))
  (and name (symbol->string name)))

(define (name-with-suffix name suffix)
  (string->symbol (string-append (if (symbol? name) (symbol->string name) name) suffix)))

;; The contract module's own name for `export`
(define (library-name export)
  (string->symbol (string-append (contract-library-prefix) export)))

;; The names the arguments and the result go by in the tests of a record
(define (argument-name position)
  (string->symbol (string-append "##contract-arg" (to-string position))))
(define output-name (string->symbol "##contract-output"))
(define (inner-argument-name position)
  (string->symbol (string-append "##contract-inner" (to-string position))))
(define inner-output-name (string->symbol "##contract-inner-output"))
(define site-name (string->symbol "##contract-site"))

;; ---------------------------------------------------------------------------
;; Code a pass writes

;; Syntax with no place in the source, to make code with
(define unplaced (#%syntax/raw 'unplaced 'unplaced (list 0 0 #f)))

;; `datum` as code with no place in the source. Syntax in it is kept.
(define (unplaced-code datum)
  (datum->syntax unplaced datum))

;; `name` as an identifier at the place of `stx`, in no scope: a name a pass
;; writes is the program's own name for something already, and not one to
;; look up where `stx` is
(define (named-at stx name)
  (#%syntax/raw name name (syntax-span stx)))

;; `parts` as a form at the place of `stx`
(define (listed-at stx parts)
  (#%syntax/raw parts parts (syntax-span stx)))

;; `body` when each of `tests` passes, and `failed` otherwise
(define (guarded-by-tests tests body failed)
  (if (null? tests)
      body
      (list 'if (car tests) (guarded-by-tests (cdr tests) body failed) failed)))

;; `call` with its result bound to `result` and put through `tests`. Without
;; any, it is left a tail call.
(define (checked-call result call tests violation)
  (if (null? tests)
      call
      (list 'let (list (list result call)) (guarded-by-tests tests result violation))))

;; ---------------------------------------------------------------------------
;; The program as data: an identifier is its name in the program

(define (program-datum stx)
  (define e (if (syntax? stx) (syntax-e stx) stx))
  (cond
    [(and (syntax? stx) (identifier-name stx)) (identifier-name stx)]
    [(list? e)
     (if (and (pair? e) (equal? (program-datum (car e)) 'quote))
         (list 'quote (syntax->datum (cadr e)))
         (map program-datum e))]
    [else e]))

;; ---------------------------------------------------------------------------
;; A module's names for what the contract module provides

(define (module-forms form)
  (match-syntax form
    [(list 'begin forms ...) forms]
    [_ #f]))

;; `(define x (%proto-hash-get% <the contract module> 'name))` makes `x` the
;; module's name for `name`. A module that defines the name itself means its
;; own by it.
(define (library-aliases forms)
  (define module-name (string-append "__module-" (contract-library-prefix)))
  (define (alias form aliases)
    (match-syntax form
      [(list 'define name (list get from (list 'quote export)))
       #:when (and (equal? (name-string get) "%proto-hash-get%") (equal? (name-string from) module-name))
       (hash-insert aliases (identifier-name name) (symbol->string (syntax-e export)))]
      [(list 'define name _) (hash-remove aliases (identifier-name name))]
      [_ aliases]))
  (let loop ([forms forms]
             [aliases (hash)])
    (if (null? forms)
        aliases
        (loop (cdr forms) (alias (car forms) aliases)))))

;; Whether `stx` names the contract module's `export`. A name that starts
;; with `#%` is the implementation's own, so outside a module, where a name
;; is only known by how it is spelled, it is taken as what it says.
(define (names-library-export? stx export aliases)
  (define name (identifier-name stx))
  (and name
       (or (equal? name (library-name export))
           (equal? (hash-try-get aliases name) export)
           (and (starts-with? export "#%") (equal? (symbol->string name) export)))))

;; ---------------------------------------------------------------------------
;; Assignments

;; How many times each name is assigned, by name
(define (assignment-counts forms)
  (define counts (box (hash)))
  (define (count! form)
    (match-syntax form
      [(list 'quote _) void]
      [(list 'set! name value)
       (begin
         (set-box! counts
                   (hash-insert (unbox counts)
                                (identifier-name name)
                                (+ 1 (or (hash-try-get (unbox counts) (identifier-name name)) 0))))
         (count! value))]
      [(list parts ...) (for-each count! parts)]
      [_ void]))
  (for-each count! forms)
  (unbox counts))

;; ---------------------------------------------------------------------------
;; Purity

;; The functions `forms` define at their top that are pure, as a hash from
;; name to the lambda: calling one with the same arguments gives the same
;; result and changes nothing, though it can raise. Such a function has no
;; `set!`, makes no closure, and calls only builtins that can be run when
;; compiling and other pure functions. It refers to nothing else outside
;; itself.
(define (pure-functions forms assigned)
  (define (candidate form)
    (match-syntax form
      [(list 'define name (and function (list 'lambda (list params ...) _)))
       #:when (not (lambda-rest? function))
       (cons (identifier-name name) function)]
      [_ #f]))
  (define defined (filter (lambda (x) x) (map candidate forms)))
  (define (defined-once? name)
    (= 1 (length (filter (lambda (entry) (equal? (car entry) name)) defined))))
  (let loop ([pure (filter (lambda (entry)
                             (and (defined-once? (car entry)) (not (hash-try-get assigned (car entry)))))
                           defined)])
    (let* ([names (map car pure)]
           [kept (filter (lambda (entry) (pure-function? (cdr entry) names)) pure)])
      (if (= (length kept) (length pure))
          (transduce pure (into-hashmap))
          (loop kept)))))

(define (pure-function? function names)
  (match-syntax function
    [(list 'lambda (list params ...) body) (pure-body? body (map identifier-name params) names)]))

;; Whether a call of the builtin `name` can be run when compiling in place
;; of running it in the program. Some builtins that can change one of their
;; arguments, like `vector-push!`; those have to run where they are.
(define (runs-when-compiling? name)
  (and (constant-primitive name) (not (ends-with? (symbol->string name) "!"))))

(define (pure-body? body locals names)
  (define (pure? form)
    (pure-body? form locals names))
  (match-syntax body
    [(list 'quote _) #t]
    [(list 'if test then otherwise) (and (pure? test) (pure? then) (pure? otherwise))]
    [(list 'begin parts ...) (all? pure? parts)]
    [(list 'let (list pairs ...) inner)
     (and (all? (lambda (pair) (pure? (binding-value pair))) pairs)
          (pure-body? inner (append (map (lambda (pair) (identifier-name (car (syntax-e pair)))) pairs) locals) names))]
    [(list (or 'lambda 'define 'set! 'return!) _ ...) #f]
    ;; A function called where it is written is a `let`
    [(list (and function (list 'lambda (list params ...) inner)) values ...)
     (and (not (lambda-rest? function))
          (= (length params) (length values))
          (all? pure? values)
          (pure-body? inner (append (map identifier-name params) locals) names))]
    [(list head arguments ...)
     (and (identifier? head)
          (all? pure? arguments)
          ;; A local could hold any function
          (let ([name (identifier-name head)])
            (and (not (member name locals)) (or (member name names) (runs-when-compiling? name)) #t)))]
    [_
     ;; A variable of its own, or a constant. Any other name is something outside.
     (or (not (identifier? body)) (and (member (identifier-name body) locals) #t))]))

;; ---------------------------------------------------------------------------
;; What a contract asks of a call
;;
;; `->/c` and `->i` write it beside the contract they make:
;; `(#%with-summary contract summary)`, where `summary` is a function that
;; is never called, `(lambda (argument ... result) (#%summary-part 'kind
;; piece ...))`, or #f (scheme/modules/contract-summary.scm).

;; The builtin predicates a check can call: they take one argument, never
;; change anything, and the type ones never raise
(define builtin-predicates
  '("boolean?" "bool?" "bytes?" "bytevector?" "char?" "complex?" "empty?" "exact-integer?" "fixnum?"
               "flat-vector?" "float?" "function?" "hash?" "immutable-vector?" "improper-pair?" "int?"
               "integer?" "list?" "mutable-vector?" "null?" "number?" "pair?" "procedure?" "rational?"
               "real?" "set?" "string?" "symbol?" "vector?" "void?" "even?" "negative?" "odd?"
               "positive?" "zero?"))

;; What reading a summary goes by: the module's names for the contract
;; module's, and its pure functions of one argument
(struct Reading (aliases predicates))

;; The pieces of `(#%summary-part 'kind piece ...)` with the kind first, or #f
(define (summary-part stx reading)
  (match-syntax stx
    [(list head (list 'quote kind) pieces ...)
     #:when (names-library-export? head "#%summary-part" (Reading-aliases reading))
     (cons (syntax-e kind) pieces)]
    [_ #f]))

(define refused (list 'refused))

;; `test` as the passes use it, as data: over `renamed`, a hash from the
;; summary's own names for the arguments and the result to the ones tests go
;; by, with each `#%passes?` a call of its predicate, each `#%means` the test
;; in it, and each `every` piece a call of the function that tests a list.
;; `refused` when a predicate is not one a check can call, or a combinator
;; is not the contract module's.
(define (written-test test renamed reading)
  (define aliases (Reading-aliases reading))
  (define (write form)
    (written-test form renamed reading))
  (define (write-all forms)
    (let ([written (map write forms)]) (if (member refused written) refused written)))
  (define part (summary-part test reading))
  (cond
    [(and part (equal? (car part) 'every))
     ;; `(#%summary-part 'every list (let ([element list]) test))`
     (match-syntax (caddr part)
       [(list (list 'lambda (list element) each) _) (write-every (cadr part) element each write)]
       [(list 'let (list (list element _)) each) (write-every (cadr part) element each write)]
       [_ refused])]
    [else
     (match-syntax test
       [(list 'quote _) (program-datum test)]
       [(list head combinator (list 'quote name) inner)
        #:when (names-library-export? head "#%means" aliases)
        (if (names-library-export? combinator (symbol->string (syntax-e name)) aliases)
            (write inner)
            refused)]
       [(list head predicate value)
        #:when (names-library-export? head "#%passes?" aliases)
        (if (allowed-predicate? predicate reading)
            (write-all (list predicate value))
            refused)]
       ;; A `let` a macro wrote reaches a pass as a function called where it
       ;; is written
       [(list (and function (list 'lambda (list params ...) body)) values ...)
        #:when (and (not (lambda-rest? function)) (= (length params) (length values)))
        (let ([values (write-all values)]
              [body (write body)])
          (if (or (equal? values refused) (equal? body refused))
              refused
              (list 'let (map list (map identifier-name params) values) body)))]
       [(list 'let (list pairs ...) body)
        (let ([values (write-all (map binding-value pairs))]
              [body (write body)])
          (if (or (equal? values refused) (equal? body refused))
              refused
              (list 'let
                    (map list (map (lambda (pair) (identifier-name (car (syntax-e pair)))) pairs) values)
                    body)))]
       [(list (and keyword (or 'if 'begin)) parts ...)
        (let ([parts (write-all parts)])
          (if (equal? parts refused)
              refused
              (cons (syntax-e keyword) parts)))]
       [(list (or 'lambda 'define 'set! 'return!) _ ...) refused]
       [(list parts ...) (write-all parts)]
       [_
        (let ([name (identifier-name test)])
          (cond
            [(not name) (program-datum test)]
            [(hash-try-get renamed name) (hash-try-get renamed name)]
            ;; A test is read in the module the contract is written in and
            ;; used in others, which have other names for the contract
            ;; module's
            [(hash-try-get aliases name) (library-name (hash-try-get aliases name))]
            [else name]))])]))

(define (write-every lst element each write)
  (let ([lst (write lst)]
        [each (write each)])
    (if (or (equal? lst refused) (equal? each refused))
        refused
        (list (library-name "#%list-of?") (list 'lambda (list (identifier-name element)) each) lst))))

(define (allowed-predicate? predicate reading)
  (define name (name-string predicate))
  (and name
       (if (starts-with? name "#%prim.")
           (and (member (substring name 7 (string-length name)) builtin-predicates) #t)
           (and (member (identifier-name predicate) (Reading-predicates reading)) #t))))

;; The contract and the summary in `(#%with-summary contract summary)`, or #f
(define (summary-beside contract reading)
  (match-syntax contract
    [(list head made (and summary (list 'lambda (list params ...) body)))
     #:when (and (names-library-export? head "#%with-summary" (Reading-aliases reading)) (not (lambda-rest? summary)) (pair? params))
     (list made params body)]
    [_ #f]))

;; The contract of the argument at `position`, in the
;; `(make-function/c (make/c part 'text) ...)` that `->/c` makes
(define (argument-contract made position reading)
  (define aliases (Reading-aliases reading))
  (match-syntax made
    [(list make-function parts ...)
     #:when (and (names-library-export? make-function "make-function/c" aliases) (< position (length parts)))
     (match-syntax (list-ref parts position)
       [(list make part (list 'quote _)) #:when (names-library-export? make "make/c" aliases) part]
       [_ #f])]
    [_ #f]))

;; What a contract asks of a call
(struct Asked (dependent parameters arguments results wrapped) #:transparent)

;; What `contract` asks, with its tests over the names `argument` gives the
;; positions and `result`. #f for a contract with no summary beside it, or
;; one a check can't be written for.
(define (contract-asked contract argument result reading)
  (define beside (summary-beside contract reading))
  (and beside
       (let* ([made (car beside)]
              [params (map identifier-name (cadr beside))]
              [arity (- (length params) 1)]
              [renamed (hash-insert (transduce (map (lambda (name position) (cons name (argument position)))
                                                    (take params arity)
                                                    (range 0 arity))
                                               (into-hashmap))
                                    (last params)
                                    result)]
              [part (summary-part (caddr beside) reading)])
         (and part
              (pieces-asked (cdr part)
                            (Asked (equal? (car part) 'dependent)
                                   (map (lambda (_) (list #f #f)) (range 0 arity))
                                   '()
                                   '()
                                   '())
                            made
                            arity
                            renamed
                            reading)))))

(define (always-true? datum)
  (equal? datum #t))

;; `asked` with what each of `pieces` adds, or #f when one can't be used
(define (pieces-asked pieces asked made arity renamed reading)
  (define (test-of stx)
    (written-test stx renamed reading))
  (define (position-of stx)
    (let ([position (syntax-e stx)]) (and (int? position) (< -1 position arity) position)))
  (define (next asked)
    (pieces-asked (cdr pieces) asked made arity renamed reading))
  (define (with-argument subject test written)
    (cond
      [(or (equal? test refused) (not subject)) #f]
      ;; A contract every value passes asks nothing
      [(always-true? test) (next asked)]
      [else
       (next (Asked (Asked-dependent asked)
                    (Asked-parameters asked)
                    (append (Asked-arguments asked)
                            (list (list subject test (to-string (syntax->datum written)))))
                    (Asked-results asked)
                    (Asked-wrapped asked)))]))
  (cond
    [(null? pieces) asked]
    [else
     (let ([part (summary-part (car pieces) reading)])
       (match (and part (cons (car part) (length (cdr part))))
         [(cons 'parameters _)
          (let ([parameters (map (lambda (stx) (parameter-written stx reading)) (cdr part))])
            (and (not (member #f parameters))
                 (= (length parameters) arity)
                 (next (Asked (Asked-dependent asked)
                              parameters
                              (Asked-arguments asked)
                              (Asked-results asked)
                              (Asked-wrapped asked)))))]
         [(cons 'argument 3)
          (match-syntax (list-ref part 3)
            [(list 'quote written) (with-argument (position-of (list-ref part 1)) (test-of (list-ref part 2)) written)]
            [_ #f])]
         [(cons 'precondition 2)
          (match-syntax (list-ref part 2)
            [(list 'quote written) (with-argument 'pre (test-of (list-ref part 1)) written)]
            [_ #f])]
         [(cons 'result 1)
          (let ([test (test-of (list-ref part 1))])
            (cond
              [(equal? test refused) #f]
              [(always-true? test) (next asked)]
              [else
               (next (Asked (Asked-dependent asked)
                            (Asked-parameters asked)
                            (Asked-arguments asked)
                            (append (Asked-results asked) (list test))
                            (Asked-wrapped asked)))]))]
         [(cons 'wrapped 2)
          (match-syntax (list-ref part 2)
            [(list 'quote written)
             (let* ([position (position-of (list-ref part 1))]
                    [contract (and position (argument-contract made position reading))]
                    [inner (and contract (contract-asked contract inner-argument-name inner-output-name reading))])
               (and inner
                    (not (Asked-dependent inner))
                    (null? (Asked-wrapped inner))
                    (all? (lambda (argument) (int? (car argument))) (Asked-arguments inner))
                    (next (Asked (Asked-dependent asked)
                                 (Asked-parameters asked)
                                 ;; What gets wrapped has to be something that can be called
                                 (append (Asked-arguments asked)
                                         (list (list position
                                                     (list '#%prim.procedure? (argument-name position))
                                                     (to-string (syntax->datum written)))))
                                 (Asked-results asked)
                                 (append (Asked-wrapped asked)
                                         (list (list position
                                                     (length (Asked-parameters inner))
                                                     (map cadr (Asked-arguments inner))
                                                     (Asked-results inner))))))))]
            [_ #f])]
         [_ #f]))]))

;; One parameter, from `(#%summary-part 'parameter keyword optional?)`, as a
;; list of the keyword it is given by, or #f, and whether it can be left out
(define (parameter-written stx reading)
  (define part (summary-part stx reading))
  (and part
       (equal? (car part) 'parameter)
       (= (length part) 3)
       (let ([keyword (keyword-written (list-ref part 1) reading)]
             [optional (syntax-e (list-ref part 2))])
         (and (not (equal? keyword refused)) (boolean? optional) (list keyword optional)))))

;; The keyword in `(#%keyword-argument 'keyword keyword)`, or #f for #f
(define (keyword-written stx reading)
  (match-syntax stx
    [(list head (list 'quote _) keyword)
     #:when (and (names-library-export? head "#%keyword-argument" (Reading-aliases reading)) (keyword? (syntax-e keyword)))
     (syntax-e keyword)]
    [_ (if (equal? (syntax-e stx) #f) #f refused)]))

;; The most ways a call can leave out optional arguments, for a contract
;; that is written out
(define most-ways-to-call 8)

(define (ways-to-call parameters)
  (define optional (filter cadr parameters))
  (define by-keyword (length (filter car optional)))
  (* (+ 1 (- (length optional) by-keyword)) (expt 2 by-keyword)))

;; ---------------------------------------------------------------------------
;; The record of a contracted function: what the passes know of it, kept in
;; the module as `(define name##contract-record 'record)` so a later compile
;; has it. A record is a list of a key and what it holds, for each key.
;;
;; A contract written out as tests:
;;   kind 'written, checked, sited, slow: the names of the function that makes
;;   the checks, the one that also takes where the call is, and the one
;;   `bind/c` made; raw: the function without its contract; location;
;;   dependent, parameters, arguments, results, wrapped: as in `Asked`;
;;   recursive: whether the function without its contract refers to itself.
;; Any other contract `bind/c` attached:
;;   kind 'general, bound: the name the function is bound to; location.
;; The pure functions of a module, for running a test on a constant:
;;   kind 'pure, functions: a list of a name and its lambda, for each.

;; `pairs` is a key and then what it holds, for each
(define (make-record . pairs)
  (if (null? pairs)
      '()
      (cons (list (car pairs) (cadr pairs)) (apply make-record (cddr pairs)))))

(define (record-ref record key)
  (define found (assoc key record))
  (and found (cadr found)))

;; A record as it is kept in the program. Quoted names lose the prefix of
;; their module on the way to running, so each name is kept as a string, and
;; each string as `(text string)`.
(define (kept-record datum)
  (cond
    [(symbol? datum) (symbol->string datum)]
    [(string? datum) (list 'text datum)]
    [(list? datum) (map kept-record datum)]
    [else datum]))

;; The record `kept` was made from
(define (record-kept kept)
  (cond
    [(string? kept) (string->symbol kept)]
    [(and (pair? kept) (equal? (car kept) 'text)) (cadr kept)]
    [(list? kept) (map record-kept kept)]
    [else kept]))

(define (record-definition name record)
  (unplaced-code (list 'define (name-with-suffix name record-suffix) (list 'quote (kept-record record)))))

;; The record `form` holds, when it is the definition of one
(define (record-held form)
  (match-syntax form
    [(list 'define name (list 'quote record))
     #:when (ends-with? (name-string name) record-suffix)
     (record-kept (syntax->datum record))]
    [_ #f]))

;; ---------------------------------------------------------------------------
;; Writing the checks out

(define (keyword-or-optional-parameters? parameters)
  (and (pair? parameters) (or (car (car parameters)) (cadr (car parameters)) (keyword-or-optional-parameters? (cdr parameters)))))

(define (argument-names parameters)
  (map argument-name (range 0 (length parameters))))

;; A call of `callee`, after `given`, with the arguments that were given.
;; `position` is the next argument to decide on.
(define (forwarded-call callee parameters position given)
  (cond
    [(>= position (length parameters)) (cons callee given)]
    [else
     (let* ([parameter (list-ref parameters position)]
            [with (append given
                          (if (car parameter)
                              (list (car parameter))
                              '())
                          (list (argument-name position)))])
       (if (not (cadr parameter))
           (forwarded-call callee parameters (+ position 1) with)
           (list 'if
                 (list (library-name "unsupplied-arg?") (argument-name position))
                 ;; After an optional argument by position that was left out, so were the rest
                 (if (car parameter)
                     (forwarded-call callee parameters (+ position 1) given)
                     (forwarded-keywords callee parameters (+ position 1) given))
                 (forwarded-call callee parameters (+ position 1) with))))]))

;; `forwarded`, skipping the arguments given by position
(define (forwarded-keywords callee parameters position given)
  (if (and (< position (length parameters)) (not (car (list-ref parameters position))))
      (forwarded-keywords callee parameters (+ position 1) given)
      (forwarded-call callee parameters position given)))

;; The call that reports a result the tests refuse, for a call at `site`
(define (result-violation record site)
  (if (record-ref record 'dependent)
      (append (list (library-name "#%dependent-result-violation") (record-ref record 'slow) site output-name)
              (argument-names (record-ref record 'parameters)))
      (list (library-name "#%contract-result-violation") (record-ref record 'slow) site output-name)))

;; What the contract of the function argument at `position` is bound to
(define (argument-contract-name record position)
  (name-with-suffix (trim-end-matches (symbol->string (record-ref record 'slow)) slow-suffix)
            (string-append "##contract-of-argument" (to-string position))))

;; The function passed on in place of `function`, an argument that is a
;; function with a contract of its own, for a call at `site`. `wrapped` is
;; the position, how many arguments it takes, and the tests of its arguments
;; and of its result. A test that fails goes to the contract module, which
;; reports it as it would have. `report` makes a call that reports.
(define (argument-wrapper record wrapped function site report)
  (define position (car wrapped))
  (define given (map inner-argument-name (range 0 (cadr wrapped))))
  (list 'lambda
        given
        (guarded-by-tests (caddr wrapped)
                 (checked-call inner-output-name
                               (cons function given)
                               (list-ref wrapped 3)
                               (report (library-name "#%function-argument-result-violation")
                                       (list (record-ref record 'slow) site position inner-output-name)))
                 (report (library-name "#%function-argument-violation")
                         (append (list (record-ref record 'slow) site position function) given)))))

;; The call that gives `wrapper` the contract of the argument at `position`
(define (contract-attached record position wrapper)
  (list '#%prim.attach-contract-struct! wrapper (argument-contract-name record position)))

(define (plain-report reporter arguments)
  (cons reporter arguments))

;; `body`, the call of the function, with each argument that is a function
;; put inside its own checks, under the name the argument had. The ones at
;; `wrapped-already` are passed in that way.
(define (with-wrapped-arguments record body site wrapped-already report)
  (define wrapped
    (filter (lambda (wrapped) (not (member (car wrapped) wrapped-already))) (record-ref record 'wrapped)))
  (if (null? wrapped)
      body
      (list 'let
            (map (lambda (wrapped)
                   (list (argument-name (car wrapped))
                         (argument-wrapper record wrapped (argument-name (car wrapped)) site report)))
                 wrapped)
            ;; Each carries its contract, for whoever asks what it is
            (cons 'begin
                  (append (map (lambda (wrapped)
                                 (contract-attached record (car wrapped) (argument-name (car wrapped))))
                               wrapped)
                          (list body))))))

;; The body of a function that makes the checks, for calls at `site`
(define (checking-body record site)
  (define parameters (record-ref record 'parameters))
  (guarded-by-tests (map cadr (record-ref record 'arguments))
           (with-wrapped-arguments
            record
            (checked-call output-name
                          (forwarded-call (record-ref record 'raw) parameters 0 '())
                          (record-ref record 'results)
                          (result-violation record site))
            site
            '()
            plain-report)
           ;; A failed argument check has the function `bind/c` made check again and report it
           (forwarded-call (library-name "#%contract-violation") parameters 0 (list (record-ref record 'slow) site))))

;; The definition of `name` as a function that makes the checks for calls at
;; `site`. It takes `leading` before the function's own parameters.
(define (checking-definition record name site leading)
  (define parameters (record-ref record 'parameters))
  (define body (checking-body record site))
  (if (keyword-or-optional-parameters? parameters)
      (keyword-function-definition
       name
       leading
       (map (lambda (parameter position)
              (list (and (car parameter) (unplaced-code (car parameter)))
                    (argument-name position)
                    (and (cadr parameter) (unplaced-code (library-name "the-unsupplied-arg")))))
            parameters
            (range 0 (length parameters)))
       (unplaced-code body))
      (unplaced-code (list 'define name (list 'lambda (append leading (argument-names parameters)) body)))))

;; Where the contract is, with nobody named as the caller: what a call the
;; compiler does not know of is reported with
(define (site-at-the-contract record)
  (list 'quote (list (record-ref record 'location) #f)))

;; For `bind`, a `(bind/c contract f 'f location)`, the definitions that go
;; with `record`: the function `bind/c` makes for `function`, one that
;; checks the contract itself and calls it, and one that also takes where
;; the call is.
(define (checked-definitions bind function record)
  (define parts (syntax-e bind))
  (define slow (record-ref record 'slow))
  (append
   (list (unplaced-code (list 'define
                     slow
                     (list (list-ref parts 0) (list-ref parts 1) function (list-ref parts 3) (list-ref parts 4))))
         (checking-definition record (record-ref record 'checked) (site-at-the-contract record) '())
         (checking-definition record (record-ref record 'sited) site-name (list site-name)))
   ;; The contract of each function argument, for the function passed on in
   ;; its place to carry
   (map (lambda (wrapped)
          (unplaced-code (list 'define
                      (argument-contract-name record (car wrapped))
                      (list (library-name "#%argument-contract") slow (car wrapped)))))
        (record-ref record 'wrapped))
   ;; Values the contract module looks up a function's contract on
   (list (unplaced-code (list (library-name "#%contract-attach") (record-ref record 'checked) slow))
         (record-definition (record-ref record 'checked) record))))

;; `bind` as `(bind/c contract function 'name 'location)`: its parts as a
;; list after the head, or #f
(define (located-bind bind reading)
  (match-syntax bind
    [(list head contract function (list 'quote name) (list 'quote location))
     #:when (names-library-export? head "bind/c" (Reading-aliases reading))
     (list contract function name (syntax->datum location))]
    [_ #f]))

;; The record of a contract written out, for `bind` and the names given, or
;; #f when the contract is not one that can be
(define (written-record bind checked slow raw recursive reading)
  (define located (located-bind bind reading))
  (define asked (and located (contract-asked (car located) argument-name output-name reading)))
  (and asked
       (<= (ways-to-call (Asked-parameters asked)) most-ways-to-call)
       (make-record 'kind 'written
               'checked checked
               'sited (name-with-suffix (trim-end-matches (symbol->string slow) slow-suffix) sited-suffix)
               'slow slow
               'raw raw
               'location (list-ref located 3)
               'dependent (Asked-dependent asked)
               'parameters (Asked-parameters asked)
               'arguments (Asked-arguments asked)
               'results (Asked-results asked)
               'wrapped (Asked-wrapped asked)
               'recursive recursive)))

(define (general-record bound location)
  (make-record 'kind 'general 'bound bound 'location location))

;; `forms` with a record after each form that binds a name, once, to what
;; `bind/c` made for a contract that is not written out. It says where the
;; contract is, for a call of the function to be given its own place.
(define (with-general-records forms assigned reading)
  (define (recorded name bind bound-once)
    (let ([located (located-bind bind reading)]
          [own (identifier-name name)])
      (and located
           bound-once
           (not (ends-with? (symbol->string own) slow-suffix))
           (record-definition own (general-record own (list-ref located 3))))))
  (define (record-for form)
    (match-syntax form
      [(list 'define name bind) (recorded name bind (not (hash-try-get assigned (identifier-name name))))]
      [(list 'set! name bind) (recorded name bind (equal? (hash-try-get assigned (identifier-name name)) 1))]
      [_ #f]))
  (apply append
         (map (lambda (form)
                (let ([record (record-for form)])
                  (if record
                      (list form record)
                      (list form))))
              forms)))

;; `stx` with each `(bind/c contract function 'name)` given where the
;; contract was written, as `(bind/c contract function 'name 'location)`,
;; when either the contract or the function has a place in the source
(define (locate-contracts stx aliases)
  (define inner (map-subforms (lambda (form) (locate-contracts form aliases)) stx))
  (define (sourced form)
    (let ([span (syntax-span form)]) (and (int? (list-ref span 2)) span)))
  (match-syntax inner
    [(list head contract function (list 'quote _))
     #:when (names-library-export? head "bind/c" aliases)
     (let ([location (or (sourced contract) (sourced function))])
       (if location
           (rebuild inner (append (syntax-e inner) (list (unplaced-code (list 'quote location)))))
           inner))]
    [_ inner]))

;; `stx` with each reference to the binding `defined` names made `to`
(define (rename-references stx defined to)
  (cond
    [(and (identifier? stx) (same-binding? stx defined)) (named-at stx to)]
    [else (map-subforms (lambda (form) (rename-references form defined to)) stx)]))

(define (refers-to? stx defined)
  (match-syntax stx
    [(list 'quote _) #f]
    [(list parts ...) (and (not (all? (lambda (part) (not (refers-to? part defined))) parts)) #t)]
    [_ (and (identifier? stx) (same-binding? stx defined) #t)]))

;; `forms` with what `replace` makes of it in place of the last form that
;; `found?` holds for and that comes before `position`, or #f without one
(define (replace-last-before forms position found? replace)
  (let loop ([index (- position 1)])
    (cond
      [(< index 0) #f]
      [(found? (list-ref forms index))
       (append (take forms index) (list (replace (list-ref forms index))) (drop forms (+ index 1)))]
      [else (loop (- index 1))])))

;; `define/contract` leaves `(define f (lambda ...))` and, after it,
;; `(set! f (bind/c contract f 'f location))`. When nothing else assigns
;; `f`, this defines the function under another name and `f` as the function
;; that checks the contract, so `f` is never assigned. The function's calls
;; of itself go to that other name: the contract is checked when something
;; else calls it, and a call of itself in tail position stays a jump.
(define (write-defined-contracts forms assigned reading)
  (let loop ([forms forms]
             [position 0])
    (if (>= position (length forms))
        forms
        (let ([written (defined-contract forms position assigned reading)])
          (if written
              (loop (car written) (+ position (cdr written)))
              (loop forms (+ position 1)))))))

;; The forms with the `set!` at `position` written out, and how many forms
;; took its place. #f when it is not one to write out.
(define (defined-contract forms position assigned reading)
  (match-syntax (list-ref forms position)
    [(list 'set! name bind)
     #:when (equal? (hash-try-get assigned (identifier-name name)) 1)
     (let* ([located (located-bind bind reading)]
            [own (identifier-name name)]
            [defines? (lambda (form)
                        (match-syntax form
                          [(list 'define defined (list 'lambda _ _)) (equal? (identifier-name defined) own)]
                          [_ #f]))]
            [definition (and located
                             (equal? (identifier-name (cadr located)) own)
                             (let find ([index (- position 1)])
                               (cond
                                 [(< index 0) #f]
                                 [(defines? (list-ref forms index)) (list-ref forms index)]
                                 [else (find (- index 1))])))])
       (and definition
            (let* ([raw (name-with-suffix own raw-suffix)]
                   [defined (cadr (syntax-e definition))]
                   [function (caddr (syntax-e definition))]
                   [record (written-record bind
                                           own
                                           (name-with-suffix own slow-suffix)
                                           raw
                                           (refers-to? function defined)
                                           reading)])
              (if record
                  (let* ([definitions (checked-definitions bind raw record)]
                         [renamed (replace-last-before
                                   forms
                                   position
                                   defines?
                                   (lambda (form)
                                     (rebuild form
                                              (list (car (syntax-e form))
                                                    (named-at defined raw)
                                                    (rename-references function defined raw)))))])
                    (cons (append (take renamed position) definitions (drop renamed (+ position 1)))
                          (length definitions)))
                  #f))))]
    [_ #f]))

;; A function a module provides with `(contract/out name contract)` is bound
;; in what the module provides to the result of `bind/c`. This binds it to a
;; function defined in the module, so that a call from another module can
;; be found: one that makes the checks itself when the contract can be
;; written out, and the one `bind/c` made otherwise.
(define (write-provided-contracts forms assigned reading)
  (define (provides? form)
    (match-syntax form
      [(list 'define name (list head _ ...))
       (and (starts-with? (name-string name) "__module-") (equal? (name-string head) "%proto-hash%"))]
      [_ #f]))
  (let loop ([before '()]
             [rest forms])
    (cond
      [(null? rest) forms]
      [(provides? (car rest))
       (let* ([definition (syntax-e (car rest))]
              [table (caddr definition)]
              [entries (syntax-e table)]
              [written (provided-values (cdr entries) assigned reading)])
         (append (reverse before)
                 (car written)
                 (list (rebuild (car rest)
                                (list (car definition)
                                      (cadr definition)
                                      (rebuild table (cons (car entries) (cdr written))))))
                 (cdr rest)))]
      [else (loop (cons (car rest) before) (cdr rest))])))

;; The definitions to put before what a module provides, and the keys and
;; values it provides with each contracted function a name
(define (provided-values entries assigned reading)
  (cond
    [(or (null? entries) (null? (cdr entries))) (cons '() entries)]
    [else
     (let* ([key (car entries)]
            [value (cadr entries)]
            [rest (provided-values (cddr entries) assigned reading)]
            [located (located-bind value reading)]
            [function (and located (identifier-name (cadr located)))])
       (if (and function (not (hash-try-get assigned function)))
           (let* ([checked (name-with-suffix function "##contracted")]
                  [record (written-record value
                                          checked
                                          (name-with-suffix function slow-suffix)
                                          function
                                          #f
                                          reading)]
                  [definitions
                   (if record
                       (checked-definitions value (cadr located) record)
                       ;; Defined by name all the same, so that a call of it can be found
                       (list (unplaced-code (list 'define checked value))))])
             (cons (append definitions (car rest)) (cons key (cons (unplaced-code checked) (cdr rest)))))
           (cons (car rest) (cons key (cons value (cdr rest))))))]))

;; Whether `forms` give a function a contract
(define (binds-a-contract? forms reading)
  (define (binds? form)
    (match-syntax form
      [(list 'quote _) #f]
      [(list head _ ...) #:when (names-library-export? head "bind/c" (Reading-aliases reading)) #t]
      [(list parts ...) (not (all? (lambda (part) (not (binds? part))) parts))]
      [_ #f]))
  (not (all? (lambda (form) (not (binds? form))) forms)))

;; Whether `datum`, tests as data, calls a function that is neither a
;; builtin nor the contract module's
(define (calls-a-function? datum)
  (cond
    [(not (pair? datum)) #f]
    [(equal? (car datum) 'quote) #f]
    [else
     (or (and (symbol? (car datum))
              (let ([name (symbol->string (car datum))])
                (not (or (member (car datum) '(if let lambda begin))
                         (starts-with? name "#%prim.")
                         (starts-with? name (contract-library-prefix))))))
         (not (all? (lambda (part) (not (calls-a-function? part))) datum)))]))

(define (write-contracts-in unlocated assigned module?)
  (define aliases (if module? (library-aliases unlocated) (hash)))
  ;; The modules in a program have been through this already
  (define own (if module? unlocated (filter (lambda (form) (not (module-forms form))) unlocated)))
  (cond
    [(not (binds-a-contract? own (Reading aliases '()))) unlocated]
    [else
     (contracts-rewritten!)
     ;; A predicate of a module's own is only one to call there: a name at
     ;; the top level can be defined again
     (let* ([forms (map (lambda (form) (if (module-forms form) form (locate-contracts form aliases))) unlocated)]
            [pure (if module? (pure-functions forms assigned) (hash))]
            [unary (filter (lambda (name)
                             (match-syntax (hash-ref pure name)
                               [(list 'lambda (list _) _) #t]
                               [_ #f]))
                           (hash-keys->list pure))]
            [reading (Reading aliases unary)]
            [provided (if module? (write-provided-contracts forms assigned reading) forms)]
            [written (with-general-records (write-defined-contracts provided assigned reading) assigned reading)])
       (if (and module? (not (null? (hash-keys->list pure))))
           (append written (pure-record written pure))
           written))]))

;; The record of a module's pure functions, when a test of one of the
;; records in `forms` calls a function of the program
(define (pure-record forms pure)
  (define (test-calls? form)
    (let ([record (record-held form)])
      (and record
           (equal? (record-ref record 'kind) 'written)
           (calls-a-function? (append (map cadr (record-ref record 'arguments)) (record-ref record 'results))))))
  (if (all? (lambda (form) (not (test-calls? form))) forms)
      '()
      (let ([names (hash-keys->list pure)])
        (list (record-definition
               (string-append (symbol->string (car names)) "##pure")
               (make-record 'kind 'pure
                       'functions (map (lambda (name) (list name (program-datum (hash-ref pure name)))) names)))))))

(define (write-contracts exprs)
  (cond
    [(not (contract-library-prefix)) exprs]
    [else
     (let ([assigned (assignment-counts exprs)])
       (write-contracts-in (map (lambda (form)
                                  (let ([forms (module-forms form)])
                                    (if forms
                                        (rebuild form
                                                 (cons (car (syntax-e form))
                                                       (write-contracts-in forms assigned #t)))
                                        form)))
                                exprs)
                           assigned
                           #f))]))

(register-pass! 'write-contracts 'write-contracts 'steel (lambda (exprs context) (write-contracts exprs)))
