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
         each-form
         records-known
         records-of
         module-imports
         imports-provided
         imports-after
         record-held
         record-kept
         forwarded-call
         result-violation
         argument-wrapper
         contract-attached
         with-wrapped-arguments
         checking-definition)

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

;; The program as data: an identifier is its name in the program

(define (program-datum stx)
  (define e (if (syntax? stx) (syntax-e stx) stx))
  (cond
    [(and (syntax? stx) (identifier-name stx)) (identifier-name stx)]
    [(list? e)
     (if (and (pair? e) (equal? (program-datum (car e)) 'quote))
         (list 'quote (written-constant (cadr e)))
         (map program-datum e))]
    ;; A vector written in the program is a constant
    [(vector? e) (list->vector (map written-constant (vector->list e)))]
    [else e]))

;; Quoted data as the value it is. `'(1 . 2)` is a list of two to
;; `syntax->datum`, so a dotted list is rebuilt as the pairs it is.
(define (written-constant stx)
  (define e (if (syntax? stx) (syntax-e stx) stx))
  (cond
    [(vector? e) (list->vector (map written-constant (vector->list e)))]
    [(pair? e)
     (let ([items (map written-constant e)])
       (if (and (syntax? stx) (improper-list-form? stx))
           (dotted-list items)
           items))]
    [(syntax? stx) (syntax->datum stx)]
    [else e]))

(define (dotted-list items)
  (if (null? (cdr items))
      (car items)
      (cons (car items) (dotted-list (cdr items)))))

;; A module's names for what the contract module provides

;; The forms of a module, or #f. A module is a `begin` that defines what it
;; provides; any other `begin` is part of the program around it.
(define (module-forms form)
  (match-syntax form
    [(list 'begin forms ...) (and (module-provides forms) forms)]
    [_ #f]))

;; `(define x (%proto-hash-get% module 'name))` makes `x` the module's name
;; for what another module provides as `name`. A module that defines the
;; name itself means its own by it. A hash from each such name to the
;; providing module's name and the export, as a pair.
(define (module-imports forms)
  (imports-after (hash) forms))

;; `imports` as `forms` leave them
(define (imports-after imports forms)
  (define (with-import form imports)
    (match-syntax form
      [(list 'define name (list get from (list 'quote export)))
       #:when (and (equal? (name-string get) "%proto-hash-get%") (identifier? from))
       (hash-insert imports (identifier-name name) (cons (name-string from) (symbol->string (syntax-e export))))]
      [(list 'define name _) (hash-remove imports (identifier-name name))]
      [_ imports]))
  (let loop ([forms forms]
             [imports imports])
    (if (null? forms)
        imports
        (loop (cdr forms) (with-import (car forms) imports)))))

;; The names among `imports` for what the contract module provides, each
;; with the export
(define (library-aliases imports)
  (define module-name (string-append "__module-" (contract-library-prefix)))
  (let loop ([names (hash-keys->list imports)]
             [aliases (hash)])
    (cond
      [(null? names) aliases]
      [(equal? (car (hash-ref imports (car names))) module-name)
       (loop (cdr names) (hash-insert aliases (car names) (cdr (hash-ref imports (car names)))))]
      [else (loop (cdr names) aliases)])))

;; Whether `stx` names the contract module's `export`. A name that starts
;; with `#%` is the implementation's own, so outside a module, where a name
;; is only known by how it is spelled, it is taken as what it says.
(define (names-library-export? stx export aliases)
  (define name (identifier-name stx))
  (and name
       (or (equal? name (library-name export))
           (equal? (hash-try-get aliases name) export)
           (and (starts-with? export "#%") (equal? (symbol->string name) export)))))

;; How many times each name is assigned, by name
(define (assignment-counts forms)
  (define counts (box (hash)))
  (define (count-assignments! form)
    (match-syntax form
      [(list 'quote _) void]
      [(list 'set! name value)
       (begin
         (set-box! counts
                   (hash-insert (unbox counts)
                                (identifier-name name)
                                (+ 1 (or (hash-try-get (unbox counts) (identifier-name name)) 0))))
         (count-assignments! value))]
      [(list parts ...) (for-each count-assignments! parts)]
      [_ void]))
  (for-each count-assignments! forms)
  (unbox counts))

;; The functions `forms` define at their top that are pure, as a hash from
;; name to the lambda: calling one with the same arguments gives the same
;; result and changes nothing, though it can raise. Such a function has no
;; `set!`, makes no closure, and calls only builtins that can be run when
;; compiling and other pure functions. It refers to nothing else outside
;; itself.
(define (pure-functions forms assigned)
  (define (pure-candidate form)
    (match-syntax form
      [(list 'define name (and function (list 'lambda (list params ...) _)))
       #:when (not (lambda-rest? function))
       (cons (identifier-name name) function)]
      [_ #f]))
  (define defined (filter (lambda (x) x) (map pure-candidate forms)))
  (define counts (definition-counts defined))
  (let loop ([pure (filter (lambda (entry)
                             (and (= 1 (hash-ref counts (car entry))) (not (hash-try-get assigned (car entry)))))
                           defined)])
    (let* ([names (transduce pure (into-hashmap))]
           [kept (filter (lambda (entry) (pure-function? (cdr entry) names)) pure)])
      (if (= (length kept) (length pure))
          (transduce pure (into-hashmap))
          (loop kept)))))

;; How many of `definitions`, pairs of a name and a value, define each name
(define (definition-counts definitions)
  (let loop ([definitions definitions]
             [counts (hash)])
    (if (null? definitions)
        counts
        (loop (cdr definitions)
              (hash-insert counts
                           (car (car definitions))
                           (+ 1 (or (hash-try-get counts (car (car definitions))) 0)))))))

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
            (and (not (member name locals)) (or (hash-contains? names name) (runs-when-compiling? name)) #t)))]
    [_
     ;; A variable of its own, or a constant. Any other name is something outside.
     (or (not (identifier? body)) (and (member (identifier-name body) locals) #t))]))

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
;; module's, its own predicates (pure functions of one argument and the
;; predicates of its structs), and a hash from each of its names for a
;; predicate of another module to that module's name for it
(struct Reading (aliases predicates imported))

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
;; in it, and each piece that tests what is inside a value a call of the
;; contract module's function for it.
;; `refused` when a predicate is not one a check can call, or a combinator
;; is not the contract module's.
(define (written-test test renamed reading)
  (define aliases (Reading-aliases reading))
  (define (written-part form)
    (written-test form renamed reading))
  (define (write-all forms)
    (let ([written (map written-part forms)]) (if (member refused written) refused written)))
  (define part (summary-part test reading))
  (cond
    [(and part (member (car part) '(every every-element every-entry)))
     (write-test-of-each (car part) (cadr part) (map test-of-inside (cddr part)) written-part)]
    ;; `(#%summary-part 'fields struct 'predicate (let ([field struct]) test) ...)`
    [(and part (equal? (car part) 'fields) (>= (length part) 3))
     (write-test-of-fields (cadr part) (caddr part) (map test-of-inside (cdddr part)) written-part)]
    [else
     (match-syntax test
       [(list 'quote _) (program-datum test)]
       [(list head combinator (list 'quote name) inner)
        #:when (names-library-export? head "#%means" aliases)
        (if (names-library-export? combinator (symbol->string (syntax-e name)) aliases)
            (written-part inner)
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
              [body (written-part body)])
          (if (or (equal? values refused) (equal? body refused))
              refused
              (list 'let (map list (map identifier-name params) values) body)))]
       [(list 'let (list pairs ...) body)
        (let ([values (write-all (map binding-value pairs))]
              [body (written-part body)])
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
            [(hash-try-get (Reading-imported reading) name) (hash-try-get (Reading-imported reading) name)]
            [else name]))])]))

;; The name and the test in `(let ([inside value]) test)`, the test of
;; something inside a value, as a pair. #f for anything else.
(define (test-of-inside stx)
  (match-syntax stx
    [(list (list 'lambda (list inside) test) _) (cons (identifier-name inside) test)]
    [(list 'let (list (list inside _)) test) (cons (identifier-name inside) test)]
    [_ #f]))

;; The function of the contract module that makes a test of everything
;; inside a value, for each kind of piece
(define (tester-of-each kind)
  (library-name (cond
                  [(equal? kind 'every) "#%list-of?"]
                  [(equal? kind 'every-element) "#%vector-of?"]
                  [else "#%hash-of?"])))

;; The call that tests everything inside `value`: a function for each of
;; `insides`, which a hash has two of
(define (write-test-of-each kind value insides written-part)
  (let ([value (written-part value)]
        [tests (written-inside-tests insides written-part)])
    (if (or (equal? value refused) (equal? tests refused))
        refused
        (append (list (tester-of-each kind))
                (map (lambda (inside test) (list 'lambda (list (car inside)) test)) insides tests)
                (list value)))))

;; The call that tests the fields of the struct `value`, with one of
;; `insides` for each
(define (write-test-of-fields value predicate insides written-part)
  (let ([value (written-part value)]
        [tests (written-inside-tests insides written-part)])
    (if (or (equal? value refused) (equal? tests refused))
        refused
        (list (library-name "#%struct-fields-pass?")
              (list 'lambda (map car insides) (all-of-tests tests))
              value
              (length insides)
              (program-datum predicate)))))

(define (written-inside-tests insides written-part)
  (if (all? (lambda (inside) inside) insides)
      (let ([tests (map (lambda (inside) (written-part (cdr inside))) insides)])
        (if (member refused tests) refused tests))
      refused))

;; The test that each of `tests` passes
(define (all-of-tests tests)
  (cond
    [(null? tests) #t]
    [(null? (cdr tests)) (car tests)]
    [else (list 'if (car tests) (all-of-tests (cdr tests)) #f)]))

(define (allowed-predicate? predicate reading)
  (define name (name-string predicate))
  (and name
       (if (starts-with? name "#%prim.")
           (and (member (substring name 7 (string-length name)) builtin-predicates) #t)
           (let ([own (identifier-name predicate)])
             (and (or (member own (Reading-predicates reading)) (hash-try-get (Reading-imported reading) own)) #t)))))

;; The predicates of the structs `forms` define, by name. `struct` leaves
;; `(define made (#%prim.make-struct-type ...))`, the predicate as
;; `(define taken (#%prim.list-ref made 2))`, and `(define name taken)`.
;; Such a predicate takes one argument, changes nothing and never raises.
(define (struct-predicates forms assigned)
  (define definitions (definitions-in forms))
  (define counts (definition-counts definitions))
  (define values (transduce definitions (into-hashmap)))
  (define (defined-once name)
    (and (equal? (hash-try-get counts name) 1) (not (hash-try-get assigned name)) (hash-ref values name)))
  (define (makes-struct-type? name)
    (match-syntax (defined-once name)
      [(list head _ ...) (equal? (name-string head) "#%prim.make-struct-type")]
      [_ #f]))
  (define (taken-predicate? name)
    (match-syntax (defined-once name)
      [(list head made position)
       (and (equal? (name-string head) "#%prim.list-ref")
            (equal? (syntax-e position) 2)
            (identifier? made)
            (makes-struct-type? (identifier-name made)))]
      [_ #f]))
  (filter (lambda (name)
            (let ([value (defined-once name)])
              (and value (identifier? value) (taken-predicate? (identifier-name value)))))
          (map car definitions)))

;; Each name `forms` define at their top, with its value, looking inside `begin`
(define (definitions-in forms)
  (apply append
         (map (lambda (form)
                (match-syntax form
                  [(list 'begin inner ...) (definitions-in inner)]
                  [(list 'define name value) (list (cons (identifier-name name) value))]
                  [_ '()]))
              forms)))

;; The contract and the summary in `(#%with-summary contract summary)`, or #f
(define (summary-beside contract reading)
  (match-syntax contract
    [(list head made (and summary (list 'lambda (list params ...) body)))
     #:when (and (names-library-export? head "#%with-summary" (Reading-aliases reading))
                 (not (lambda-rest? summary))
                 (pair? params))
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
  (define (asked-next asked)
    (pieces-asked (cdr pieces) asked made arity renamed reading))
  (define (with-argument subject test written)
    (cond
      [(or (equal? test refused) (not subject)) #f]
      ;; A contract every value passes asks nothing
      [(always-true? test) (asked-next asked)]
      [else
       (asked-next (Asked (Asked-dependent asked)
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
                 (asked-next (Asked (Asked-dependent asked)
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
              [(always-true? test) (asked-next asked)]
              [else
               (asked-next (Asked (Asked-dependent asked)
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
                    ;; An `->i` one, when every argument is given by position
                    (all? (lambda (parameter) (not (or (car parameter) (cadr parameter)))) (Asked-parameters inner))
                    (null? (Asked-wrapped inner))
                    (all? (lambda (argument) (int? (car argument))) (Asked-arguments inner))
                    (asked-next (Asked (Asked-dependent asked)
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
                                                     (Asked-results inner)
                                                     (Asked-dependent inner))))))))]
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
     #:when (and (names-library-export? head "#%keyword-argument" (Reading-aliases reading))
                 (keyword? (syntax-e keyword)))
     (syntax-e keyword)]
    [_ (if (equal? (syntax-e stx) #f) #f refused)]))

;; The most ways a call can leave out optional arguments, for a contract
;; that is written out
(define most-ways-to-call 8)

(define (ways-to-call parameters)
  (define optional (filter cadr parameters))
  (define by-keyword (length (filter car optional)))
  (* (+ 1 (- (length optional) by-keyword)) (expt 2 by-keyword)))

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

;; The records among `forms`
(define (records-in forms)
  (filter (lambda (x) x) (map record-held forms)))

;; Calls `f` with each of `exprs`, and with the forms inside a `begin` in
;; place of it
(define (each-form f exprs)
  (for-each (lambda (form)
              (match-syntax form
                [(list 'begin inner ...) (each-form f inner)]
                [_ (f form)]))
            exprs))

;; The records in `exprs` and in the modules compiled before
(define (records-known exprs)
  (define found (box (map record-kept (contract-records))))
  (each-form (lambda (form)
               (let ([record (record-held form)])
                 (when record
                   (set-box! found (cons record (unbox found))))))
             exprs)
  (unbox found))

(define (records-of kind records)
  (filter (lambda (record) (equal? (record-ref record 'kind) kind)) records))

(define (keyword-or-optional-parameters? parameters)
  (and (pair? parameters)
       (or (car (car parameters))
           (cadr (car parameters))
           (keyword-or-optional-parameters? (cdr parameters)))))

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
;; the position, how many arguments it takes, the tests of its arguments and
;; of its result, and whether its contract is an `->i` one, whose report of
;; a result needs the arguments. A test that fails goes to the contract
;; module, which reports it as it would have. `report` makes a call that
;; reports.
(define (argument-wrapper record wrapped function site report)
  (define position (car wrapped))
  (define given (map inner-argument-name (range 0 (cadr wrapped))))
  (define result-report
    (if (list-ref wrapped 4)
        (report (library-name "#%function-argument-dependent-result-violation")
                (append (list (record-ref record 'slow) site position inner-output-name) given))
        (report (library-name "#%function-argument-result-violation")
                (list (record-ref record 'slow) site position inner-output-name))))
  (list 'lambda
        given
        (guarded-by-tests (caddr wrapped)
                 (checked-call inner-output-name
                               (cons function given)
                               (list-ref wrapped 3)
                               result-report)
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
            ;; A function that carries this contract was put inside these
            ;; checks by an earlier call, and goes in as it is: one handed
            ;; back and forth would get a layer each time. What it breaks
            ;; is reported where that call was.
            (map (lambda (wrapped)
                   (let ([given (argument-name (car wrapped))])
                     (list given
                           (list 'if
                                 (list '#%prim.eq?
                                       (list '#%prim.get-contract-struct given)
                                       (argument-contract-name record (car wrapped)))
                                 given
                                 (argument-wrapper record wrapped given site report)))))
                 wrapped)
            ;; Each carries its contract, for whoever asks what it is
            (cons 'begin
                  (append (map (lambda (wrapped)
                                 (contract-attached record (car wrapped) (argument-name (car wrapped))))
                               wrapped)
                          (list body))))))

;; The body of a function that makes the checks, for calls at `site`
;; The tests that each argument that has to be given by keyword was given.
;; The function that makes the checks lets them be left out, so that a call
;; that leaves one out is reported as breaking the contract.
(define (required-keywords-given parameters)
  (define (given-test parameter position)
    (and (car parameter)
         (not (cadr parameter))
         (list 'if (list (library-name "unsupplied-arg?") (argument-name position)) #f #t)))
  (filter (lambda (x) x) (map given-test parameters (range 0 (length parameters)))))

(define (checking-body record site)
  (define parameters (record-ref record 'parameters))
  (guarded-by-tests (append (required-keywords-given parameters) (map cadr (record-ref record 'arguments)))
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
                    (and (or (car parameter) (cadr parameter))
                         (unplaced-code (library-name "the-unsupplied-arg")))))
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
  (define (record-for-binding name bind bound-once)
    (let ([located (located-bind bind reading)]
          [own (identifier-name name)])
      (and located
           bound-once
           (not (ends-with? (symbol->string own) slow-suffix))
           (record-definition own (general-record own (list-ref located 3))))))
  (define (record-for form)
    (match-syntax form
      [(list 'define name bind) (record-for-binding name bind (not (hash-try-get assigned (identifier-name name))))]
      [(list 'set! name bind) (record-for-binding name bind (equal? (hash-try-get assigned (identifier-name name)) 1))]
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
  (define (place-of-form form)
    (let ([span (syntax-span form)]) (and (int? (list-ref span 2)) span)))
  (match-syntax inner
    [(list head contract function (list 'quote _))
     #:when (names-library-export? head "bind/c" aliases)
     (let ([location (or (place-of-form contract) (place-of-form function))])
       (if location
           (rebuild inner (append (syntax-e inner) (list (unplaced-code (list 'quote location)))))
           inner))]
    [_ inner]))

;; Whether `stx` refers to the binding one of `defined` names. A name can be
;; defined more than once: a module that defines a name of the prelude has
;; the definition that imports it too, and a reference can be to either.
(define (refers-to-one-of? stx defined)
  (and (pair? defined) (or (same-binding? stx (car defined)) (refers-to-one-of? stx (cdr defined)))))

;; `stx` with each reference to a binding `defined` names made `to`
(define (rename-references stx defined to)
  (cond
    [(and (identifier? stx) (refers-to-one-of? stx defined)) (named-at stx to)]
    [else (map-subforms (lambda (form) (rename-references form defined to)) stx)]))

(define (refers-to? stx defined)
  (match-syntax stx
    [(list 'quote _) #f]
    [(list parts ...) (and (not (all? (lambda (part) (not (refers-to? part defined))) parts)) #t)]
    [_ (and (identifier? stx) (refers-to-one-of? stx defined) #t)]))

;; The name in each of `forms` that defines `name`
(define (definitions-naming name forms)
  (filter (lambda (x) x)
          (map (lambda (form)
                 (match-syntax form
                   [(list 'define defined _) (and (equal? (identifier-name defined) name) defined)]
                   [_ #f]))
               forms)))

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
;; Each function so defined is added to the box `renamed`, as a list of its
;; name, its other name and the function.
(define (write-defined-contracts forms assigned reading renamed)
  (let loop ([forms forms]
             [position 0])
    (if (>= position (length forms))
        forms
        (let ([written (defined-contract forms position assigned reading renamed)])
          (if written
              (loop (car written) (+ position (cdr written)))
              (loop forms (+ position 1)))))))

;; The forms with the `set!` at `position` written out, and how many forms
;; took its place. #f when it is not one to write out.
(define (defined-contract forms position assigned reading renamed)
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
                   [defined-here (cadr (syntax-e definition))]
                   [defined (definitions-naming own forms)]
                   [function (caddr (syntax-e definition))]
                   [record (written-record bind
                                           own
                                           (name-with-suffix own slow-suffix)
                                           raw
                                           (refers-to? function defined)
                                           reading)])
              (let* ([definitions
                      (if record
                          (checked-definitions bind raw record)
                          ;; Not written out: what `bind/c` makes of the same function
                          (list (unplaced-code (list 'define own (rename-references bind defined raw)))))]
                     [with-raw (replace-last-before
                               forms
                               position
                               defines?
                               (lambda (form)
                                 (rebuild form
                                          (list (car (syntax-e form))
                                                (named-at defined-here raw)
                                                (rename-references function defined raw)))))])
                (set-box! renamed (cons (list defined raw function) (unbox renamed)))
                (cons (append (take with-raw position) definitions (drop with-raw (+ position 1)))
                      (length definitions))))))]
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

;; What a module provides, from `(define __module-... (%proto-hash% 'export
;; name ...))`: the module's name, then each export paired with the name it
;; has in the program. #f when `forms` have no such definition.
(define (module-provides forms)
  (define (provided-names pairs)
    (cond
      [(or (null? pairs) (null? (cdr pairs))) '()]
      [else
       (let ([export (match-syntax (car pairs)
                       [(list 'quote export) (and (identifier? (cadr pairs)) (syntax-e export))]
                       [_ #f])]
             [rest (provided-names (cddr pairs))])
         (if export
             (cons (cons export (identifier-name (cadr pairs))) rest)
             rest))]))
  (define (provided-by form)
    (match-syntax form
      [(list 'define name (list make pairs ...))
       #:when (and (starts-with? (name-string name) "__module-") (equal? (name-string make) "%proto-hash%"))
       (cons (name-string name) (provided-names pairs))]
      [_ #f]))
  (let ([found (filter (lambda (x) x) (map provided-by forms))])
    (and (pair? found) (car found))))

;; The record of what a module provides that the modules and programs that
;; require it go by, or '() when there is nothing: its `predicates`, each
;; `(export name kind)` with whether it is the predicate of a `struct` or a
;; `pure` function, and its `contracted` functions, each `(export name)`
;; with the name the function that makes the checks has.
(define (provided-record forms unary structs imported)
  (define provides (module-provides forms))
  (define checked
    (map (lambda (record) (record-ref record 'checked)) (records-of 'written (records-in forms))))
  (define (predicate-kind name)
    (cond
      [(member name structs) (list name 'struct)]
      [(member name unary) (list name 'pure)]
      [else (hash-try-get imported name)]))
  (define (entries-with f)
    (filter (lambda (x) x) (map f (if provides (cdr provides) '()))))
  (define predicates
    (entries-with (lambda (entry)
                    (let ([kind (predicate-kind (cdr entry))]) (and kind (cons (car entry) kind))))))
  (define contracted
    (entries-with (lambda (entry) (and (member (cdr entry) checked) (list (car entry) (cdr entry))))))
  (if (and (null? predicates) (null? contracted))
      '()
      (list (record-definition (car provides)
                               (make-record 'kind 'provided
                                            'module (car provides)
                                            'predicates predicates
                                            'contracted contracted)))))

;; What the module `import` names provides under the export it names, in
;; the list its record has under `key`: the rest of the entry, or #f
(define (provided-as import key known)
  (let ([record (find-record (lambda (record) (equal? (record-ref record 'module) (car import))) known)])
    (and record
         (let ([entry (assoc (string->symbol (cdr import)) (record-ref record key))])
           (and entry (cdr entry))))))

;; Each of `imports` that nothing assigns and that is among what the `known`
;; records have under `key`, as a hash from the name to the rest of the entry
(define (imports-provided imports key known assigned)
  (let loop ([names (hash-keys->list imports)]
             [found (hash)])
    (if (null? names)
        found
        (let ([provided (and (not (hash-try-get assigned (car names)))
                             (provided-as (hash-ref imports (car names)) key known))])
          (loop (cdr names)
                (if provided
                    (hash-insert found (car names) provided)
                    found))))))

(define (find-record matches? records)
  (cond
    [(null? records) #f]
    [(matches? (car records)) (car records)]
    [else (find-record matches? (cdr records))]))

(define (unary-functions pure)
  (filter (lambda (name)
            (match-syntax (hash-ref pure name)
              [(list 'lambda (list _) _) #t]
              [_ #f]))
          (hash-keys->list pure)))

;; `unlocated` with its contracts written out. `known` has the records of
;; what other modules provide.
;; `where` is 'module for the forms of a module, and 'program for forms
;; outside every module.
(define (write-contracts-in unlocated assigned where known renamed)
  (define module? (equal? where 'module))
  (define imports (if module? (module-imports unlocated) (hash)))
  (define aliases (library-aliases imports))
  ;; The modules in a program have been through this already
  (define own (if module? unlocated (filter (lambda (form) (not (module-forms form))) unlocated)))
  (define binds (binds-a-contract? own (Reading aliases '() (hash))))
  (define forms
    (if binds
        (map (lambda (form) (if (module-forms form) form (locate-contracts form aliases))) unlocated)
        unlocated))
  ;; A predicate of a module's own is only one to call there: a name at the
  ;; top level can be defined again
  (define pure (if module? (pure-functions forms assigned) (hash)))
  (define unary (unary-functions pure))
  (define structs (if module? (struct-predicates forms assigned) '()))
  ;; The module's names for predicates other modules provide, each with
  ;; `(name kind)`
  (define imported (imports-provided imports 'predicates known assigned))
  (define written
    (if binds
        (let* ([reading (Reading aliases (append unary structs) (hash-map-values car imported))]
               [provided (if module? (write-provided-contracts forms assigned reading) forms)]
               [defined (write-defined-contracts provided assigned reading renamed)]
               ;; A `define/contract` written out no longer assigns its name
               [written (with-general-records defined (assignment-counts defined) reading)])
          (append written
                  (pure-record written
                               pure
                               (append structs
                                       (map car
                                            (filter (lambda (predicate) (equal? (cadr predicate) 'struct))
                                                    (hash-values->list imported)))))))
        forms))
  (define provided (if module? (provided-record written unary structs imported) '()))
  (when (or binds (pair? provided))
    (contracts-rewritten!))
  (append written provided))

;; `forms`, which are outside every module, with their contracts written
;; out. A `begin` there holds more of the same.
(define (write-contracts-outside-modules forms assigned known renamed)
  (write-contracts-in
   (map (lambda (form)
          (match-syntax form
            [(list (and keyword 'begin) inner ...)
             #:when (not (module-forms form))
             (rebuild form (cons keyword (write-contracts-outside-modules inner assigned known renamed)))]
            [_ form]))
        forms)
   assigned
   'program
   known
   renamed))

;; What starts the name of a function the compiler moved out of the one it
;; was written in, since it uses none of that function's variables
(define lifted-prefix "##__lifted_pure_function")

(define (lifted-names-in stx)
  (match-syntax stx
    [(list 'quote _) '()]
    [(list parts ...) (apply append (map lifted-names-in parts))]
    [_
     (if (and (identifier? stx) (starts-with? (name-string stx) lifted-prefix))
         (list (identifier-name stx))
         '())]))

;; `forms`, the whole program, with the functions that were moved out of a
;; `define/contract` function referring to it as the function itself does:
;; by its name without the checks. `renamed` is what
;; `write-defined-contracts` left.
(define (with-moved-functions-renamed forms renamed)
  (define lifted
    (let loop ([forms forms]
               [found (hash)])
      (if (null? forms)
          found
          (loop (cdr forms)
                (match-syntax (car forms)
                  [(list 'define name (and function (list 'lambda _ _)))
                   #:when (starts-with? (name-string name) lifted-prefix)
                   (hash-insert found (identifier-name name) function)]
                  [_ found])))))
  ;; For each moved function `names` lead to, the function it was moved out of
  (define (moved-out-of names from found)
    (cond
      [(null? names) found]
      [(or (hash-contains? found (car names)) (not (hash-contains? lifted (car names))))
       (moved-out-of (cdr names) from found)]
      [else
       (moved-out-of (append (lifted-names-in (hash-ref lifted (car names))) (cdr names))
                     from
                     (hash-insert found (car names) from))]))
  (define origins
    (let loop ([renamed renamed]
               [found (hash)])
      (if (null? renamed)
          found
          (loop (cdr renamed) (moved-out-of (lifted-names-in (caddr (car renamed))) (car renamed) found)))))
  (if (hash-empty? origins)
      forms
      (map (lambda (form)
             (match-syntax form
               [(list (and keyword 'define) name function)
                #:when (hash-contains? origins (identifier-name name))
                (let ([from (hash-ref origins (identifier-name name))])
                  (rebuild form (list keyword name (rename-references function (car from) (cadr from)))))]
               [_ form]))
           forms)))

(define (hash-map-values f table)
  (let loop ([keys (hash-keys->list table)]
             [mapped (hash)])
    (if (null? keys)
        mapped
        (loop (cdr keys) (hash-insert mapped (car keys) (f (hash-ref table (car keys))))))))

;; The record of a module's pure functions and the predicates of its
;; structs, when a test of one of the records in `forms` calls a function of
;; the program
(define (pure-record forms pure structs)
  (define (test-calls? form)
    (let ([record (record-held form)])
      (and record
           (equal? (record-ref record 'kind) 'written)
           (calls-a-function? (append (map cadr (record-ref record 'arguments)) (record-ref record 'results))))))
  (define names (hash-keys->list pure))
  (if (or (and (null? names) (null? structs)) (all? (lambda (form) (not (test-calls? form))) forms))
      '()
      (list (record-definition
             (string-append (symbol->string (car (append names structs))) "##pure")
             (make-record 'kind 'pure
                          'functions (map (lambda (name) (list name (program-datum (hash-ref pure name)))) names)
                          'structs structs)))))

(define (write-contracts exprs)
  (cond
    [(not (contract-library-prefix)) exprs]
    [else
     (let ([assigned (assignment-counts exprs)]
           [known (box (records-of 'provided (records-known exprs)))]
           [renamed (box '())])
       ;; In order: a module can use the predicates of one before it
       (let loop ([exprs exprs]
                  [written '()])
         (cond
           [(null? exprs)
            (let ([forms (write-contracts-outside-modules (reverse written) assigned (unbox known) renamed)])
              (with-moved-functions-renamed forms (unbox renamed)))]
           [(module-forms (car exprs))
            (let ([forms (write-contracts-in (module-forms (car exprs)) assigned 'module (unbox known) renamed)])
              (set-box! known (append (records-of 'provided (records-in forms)) (unbox known)))
              (loop (cdr exprs) (cons (rebuild (car exprs) (cons (car (syntax-e (car exprs))) forms)) written)))]
           [else (loop (cdr exprs) (cons (car exprs) written))])))]))

(register-pass! 'write-contracts 'write-contracts 'steel (lambda (exprs context) (write-contracts exprs)))
