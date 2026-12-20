(provide make-function/c
         make-rest-function/c
         make/c
         bind/c
         FlatContract
         FlatContract?
         FlatContract-predicate
         FlatContract-name
         FunctionContract
         FunctionContract?
         FunctionContract-pre-conditions
         FunctionContract-post-condition
         FunctionContract-rest
         CombinedPredicate?
         CombinedPredicate-kind
         CombinedPredicate-parts
         contract->string
         #%contract-result-violation
         #%dependent-result-violation
         #%contract-attach
         (for-syntax ->/c)
         (for-syntax ->*/c)
         (for-syntax ->i)
         make-dependent-function/c
         DependentContract?
         the-unsupplied-arg
         unsupplied-arg?
         (for-syntax define/contract))

(require-builtin steel/base)

;; struct definitions
(struct FlatContract (predicate name)
  #:prop:procedure 0
  #:printer (lambda (obj printer-function) (printer-function (contract->string obj))))
;; Who is blamed when a contract is broken: `server` for a bad result and
;; `client` for a bad argument. `contract` is blamed when an `->i` contract
;; itself misuses an argument it was given.
(struct Blame (server client contract))

;; Function Contract - keep track of preconditions and post conditions, who
;; is blamed for breaking it, and a pointer to the parent contract. Can probably
;; replace parent with just a list of the parents since it can be shared
;; directly. `rest` is the contract on the list of the arguments past the
;; pre-conditions, or #f when the function takes no others.
(struct FunctionContract (pre-conditions post-condition blame parents rest)
  #:printer (lambda (obj printer-function) (printer-function (contract->string obj))))

;; A named piece of an `->i` contract, with `text` being the contract as
;; written. When `dependencies` is #f, `contract` is the contract. Otherwise
;; it is a function from the values named in `dependencies` to the contract,
;; and `positions` says where those values are among the checked ones.
;; `keyword` is #f, or the keyword paired with what a call passes to give it.
(struct DependentPart (name dependencies contract text positions keyword optional?))

;; Where the arguments of an `->i` contract are among the checked values:
;; the positions of the required and the optional arguments given by
;; position, and of the ones given by keyword. `declared` is the keywords
;; and `labels` is what each argument is called in an error.
(struct ArgumentSlots (required optional keywords declared labels))

;; A function contract made with `->i`. `arguments` is the list of parts for
;; the arguments, `rest` the part for the list of extra arguments, and `range`
;; the part for the result. `pre` and `post` are parts whose function says
;; whether the call is allowed. Any of the last four can be #f. `order` lists
;; the positions of the arguments in the order to check them.
(struct DependentContract (arguments rest pre range post order slots blame)
  #:printer (lambda (obj printer-function) (printer-function (contract->string obj))))

;; What an optional argument that was not given is to a contract that depends on it
(struct UnsuppliedArgument ())
(define the-unsupplied-arg (UnsuppliedArgument))
(define unsupplied-arg? UnsuppliedArgument?)

;; TODO: Raise error with contract violation directly attached, if possible
;;
(struct ContractViolation (error-message))

(struct ContractedFunction (contract function blame))

;; Alias the name for clarity
(define make-flat-contract FlatContract)

;; Formats a contract nicely as a string
(define (contract->string contract)
  (cond
    [(FlatContract? contract) (symbol->string (FlatContract-name contract))]
    [(and (FunctionContract? contract) (FunctionContract-rest contract))
     (to-string "(->* ("
                (apply to-string
                       (transduce (FunctionContract-pre-conditions contract)
                                  (mapping contract->string)
                                  (into-list)))
                ") #:rest"
                (contract->string (FunctionContract-rest contract))
                (contract->string (FunctionContract-post-condition contract))
                ")")]
    [(FunctionContract? contract)
     (to-string "(->"
                (apply to-string
                       (transduce (FunctionContract-pre-conditions contract)
                                  (mapping contract->string)
                                  (into-list)))
                (contract->string (FunctionContract-post-condition contract))
                ")")]
    [(DependentContract? contract) (to-string (dependent-contract->datum contract))]
    [else (error! "Unexpected value found in contract:" contract)]))

(define (dependent-part->datum part)
  (if (DependentPart-dependencies part)
      (list (DependentPart-name part) (DependentPart-dependencies part) (DependentPart-text part))
      (list (DependentPart-name part) (DependentPart-text part))))

;; The parts as written, with a keyword before each part given by one
(define (dependent-parts->datum parts)
  (cond
    [(null? parts) '()]
    [(DependentPart-keyword (car parts))
     (cons (car (DependentPart-keyword (car parts)))
           (cons (dependent-part->datum (car parts)) (dependent-parts->datum (cdr parts))))]
    [else (cons (dependent-part->datum (car parts)) (dependent-parts->datum (cdr parts)))]))

(define (dependent-condition->datum keyword part)
  (if part
      (list keyword (DependentPart-dependencies part) (DependentPart-text part))
      '()))

;; The contract as it was written
(define (dependent-contract->datum contract)
  (define arguments (DependentContract-arguments contract))
  (define optional (filter DependentPart-optional? arguments))
  (append (list '->i
                (dependent-parts->datum (filter (lambda (part) (not (DependentPart-optional? part)))
                                                arguments)))
          (if (null? optional)
              '()
              (list (dependent-parts->datum optional)))
          (if (DependentContract-rest contract)
              (list '#:rest (dependent-part->datum (DependentContract-rest contract)))
              '())
          (dependent-condition->datum '#:pre (DependentContract-pre contract))
          (list (if (DependentContract-range contract)
                    (dependent-part->datum (DependentContract-range contract))
                    'any))
          (dependent-condition->datum '#:post (DependentContract-post contract))))

;; The blame for a function called `name` with a contract attached
(define (blame-for-function name)
  (Blame name (to-string name "(callsite)") (to-string "the contract on" name)))

;; The blame for a function passed as an argument: the client gave it and the
;; server calls it
(define (blame-for-argument blame)
  (Blame (Blame-client blame) (Blame-server blame) (Blame-contract blame)))

;; The blame for an argument as the contract itself uses it
(define (blame-for-dependency blame)
  (Blame (Blame-client blame) (Blame-contract blame) (Blame-contract blame)))

;; The blame for a result as the contract itself uses it
(define (blame-for-dependent-result blame)
  (Blame (Blame-server blame) (Blame-contract blame) (Blame-contract blame)))

;; Given a list, splits off the last argument, returns as a pair
(define (split-last lst)
  (define (loop accum lst)
    (if (empty? (cdr lst))
        (list (reverse accum) (car lst))
        (loop (cons (car lst) accum) (cdr lst))))
  (loop '() lst))

;;@doc
;; Creates a `FunctionContract` from the list of conditions, splitting out the
;; preconditions and the postconditions
(define make-function/c
  (lambda conditions
    (let ([split (split-last conditions)])
      (FunctionContract (first split) (second split) void '() #f))))

;;@doc
;; Creates a `FunctionContract` for a function that takes the arguments in
;; `pre-conditions`, and any number after them. `rest` is checked against the
;; list of those extra arguments.
(define (make-rest-function/c pre-conditions rest post-condition)
  (FunctionContract pre-conditions post-condition void '() rest))

;; Applies a flat contract to the given argument
(define (apply-flat-contract flat-contract arg)
  (if (flat-contract arg)
      #true
      (ContractViolation
       (to-string "Contract violation: found in the application of a flat contract for"
                  (FlatContract-name flat-contract)
                  ": the given input:"
                  arg
                  "resulted in a contract violation"))))

;; Call a contracted function
(define (apply-contracted-function contracted-function arguments span)
  (define span*
    (if span
        span
        '(0 0 0)))
  (apply-function-contract (ContractedFunction-contract contracted-function)
                           (ContractedFunction-blame contracted-function)
                           (ContractedFunction-function contracted-function)
                           arguments
                           span*))

(define (apply-contracted-function-one-arg contracted-function arg span)
  (define span*
    (if span
        span
        '(0 0 0)))
  (apply-function-contract-one-arg (ContractedFunction-contract contracted-function)
                                   (ContractedFunction-blame contracted-function)
                                   (ContractedFunction-function contracted-function)
                                   arg
                                   span*))

(define (apply-contracted-function-two-arg contracted-function arg arg2 span)
  (define span*
    (if span
        span
        '(0 0 0)))
  (apply-function-contract-two-arg (ContractedFunction-contract contracted-function)
                                   (ContractedFunction-blame contracted-function)
                                   (ContractedFunction-function contracted-function)
                                   arg
                                   arg2
                                   span*))

(define (apply-contracted-function-three-arg contracted-function arg arg2 arg3 span)
  (define span*
    (if span
        span
        '(0 0 0)))
  (apply-function-contract-three-arg (ContractedFunction-contract contracted-function)
                                     (ContractedFunction-blame contracted-function)
                                     (ContractedFunction-function contracted-function)
                                     arg
                                     arg2
                                     arg3
                                     span*))

;; Checks `arg`, the argument at `position`, against `contract`. A function is
;; returned wrapped in its contract.
(define (test-arg contract arg span blame position)
  (cond
    [(FlatContract? contract)
     (let ([result (apply-flat-contract contract arg)])
       (if (ContractViolation? result)
           (error-with-span span
                            "This function call caused an error"
                            "- it occured in the domain position:"
                            position
                            ", with the contract: "
                            (contract->string contract)
                            (ContractViolation-error-message result)
                            ", blaming "
                            (Blame-client blame))
           arg))]
    [(or (FunctionContract? contract) (DependentContract? contract))
     (bind-blamed contract arg (blame-for-argument blame) (list span))]
    [else (error! "Unexpected value in pre conditions: " contract)]))

(define (map2 func lst1 lst2 accum i)
  (if (empty? lst1)
      ;; Reverse the accum, if it exists
      (reverse accum)

      (let ([evaluated (func (car lst1) (car lst2) i)])
        (map2 func (cdr lst1) (cdr lst2) (cons evaluated accum) (+ i 1)))))

(define (verify-preconditions-test self-contract arguments blame span)
  (define pre-conditions (FunctionContract-pre-conditions self-contract))
  (define rest (FunctionContract-rest self-contract))
  (define fixed (length pre-conditions))

  (unless (if rest
              (>= (length arguments) fixed)
              (equal? (length arguments) fixed))
    (error-with-span span
                     "Arity mismatch, function expected "
                     (if rest
                         (to-string "at least" fixed)
                         fixed)
                     "Found: "
                     (length arguments)))

  (if rest
      (append (map2 (lambda (arg contract i) (test-arg contract arg span blame i))
                    (take arguments fixed)
                    pre-conditions
                    '()
                    0)
              (test-arg rest (drop arguments fixed) span blame fixed))
      (map2 (lambda (arg contract i) (test-arg contract arg span blame i))
            arguments
            pre-conditions
            '()
            0)))

(define (check-output output contract blame span)
  (check-result output (FunctionContract-post-condition contract) contract blame span))

;; Checks `output`, the result of a function under `self-contract`, against
;; `contract`. A function is returned wrapped in its contract.
(define (check-result output contract self-contract blame span)
  (cond
    [(FlatContract? contract)
     (let ([result (apply-flat-contract contract output)])
       (if (ContractViolation? result)
           (error-with-span
            span
            "this function call resulted in an error - occurred in the range position of this contract: "
            (contract->string self-contract)
            (ContractViolation-error-message result)
            "blaming: "
            (Blame-server blame))
           output))]
    [(or (FunctionContract? contract) (DependentContract? contract))
     (bind-blamed contract output blame (list span))]
    [else (error! "Unhandled value in post condition: " contract)]))

(define (apply-function-contract contract blame function arguments span)
  (define validated-arguments (verify-preconditions-test contract arguments blame span))
  (define output (apply function validated-arguments))
  (check-output output contract blame span))

;; TODO: Make macros for the below so we can just auto generate
;; all of the various handlers for args from 0..8 before bailing
;; to heap allocated arguments
(define (apply-function-contract-one-arg contract blame function arg span)
  (define preconditions (FunctionContract-pre-conditions contract))

  ;; Apply this for one function
  (let ([output (function (test-arg (car preconditions) arg span blame 0))])
    (check-output output contract blame span)))

(define (apply-function-contract-two-arg contract blame function arg arg2 span)

  (define preconditions (FunctionContract-pre-conditions contract))

  ;; Apply this for one function
  (let ([output (function (test-arg (list-ref preconditions 0) arg span blame 0)
                          (test-arg (list-ref preconditions 1) arg2 span blame 1))])
    (check-output output contract blame span)))

(define (apply-function-contract-three-arg contract blame function arg arg2 arg3 span)
  (define preconditions (FunctionContract-pre-conditions contract))

  ;; Apply this for one function
  (let ([output (function (test-arg (list-ref preconditions 0) arg span blame 0)
                          (test-arg (list-ref preconditions 1) arg2 span blame 1)
                          (test-arg (list-ref preconditions 2) arg3 span blame 2))])
    (check-output output contract blame span)))

;; Whether every argument and the result of a function contract are checked by
;; a flat contract, for up to three arguments
(define (flat-function-contract? contract)
  (and (not (FunctionContract-rest contract))
       (<= (length (FunctionContract-pre-conditions contract)) 3)
       (FlatContract? (FunctionContract-post-condition contract))
       (all-flat? (FunctionContract-pre-conditions contract))))

(define (all-flat? contracts)
  (or (null? contracts) (and (FlatContract? (car contracts)) (all-flat? (cdr contracts)))))

;; Calls the predicates of a function contract's flat contracts directly. When
;; one fails, the general path checks again to report it.
;; The span of the call to the function `bind/c` made. It has to be looked up
;; in the body of that function, since a helper would find the call to itself.
(define-syntax call-span
  (syntax-rules ()
    [(_ span)
     (if (empty? span)
         (current-function-span)
         (car span))]))

;; `call`, the call of the contracted function, with its result checked.
(define-syntax checked-output
  (syntax-rules ()
    [(_ post contract blame span call)
     (let ([output call])
       (if (post output)
           output
           (check-output output contract blame (call-span span))))]))

(define (flat-checked-function contracted-function arity span)
  (define contract (ContractedFunction-contract contracted-function))
  (define function (ContractedFunction-function contracted-function))
  (define blame (ContractedFunction-blame contracted-function))
  (define pre (map FlatContract-predicate (FunctionContract-pre-conditions contract)))
  (define post (FlatContract-predicate (FunctionContract-post-condition contract)))
  (cond
    [(= arity 0) (lambda () (checked-output post contract blame span (function)))]
    [(= arity 1)
     (let ([p0 (car pre)])
       (lambda (arg)
         (if (p0 arg)
             (checked-output post contract blame span (function arg))
             (apply-contracted-function-one-arg contracted-function arg (call-span span)))))]
    [(= arity 2)
     (let ([p0 (car pre)]
           [p1 (cadr pre)])
       (lambda (arg arg2)
         (if (and (p0 arg) (p1 arg2))
             (checked-output post contract blame span (function arg arg2))
             (apply-contracted-function-two-arg contracted-function arg arg2 (call-span span)))))]
    [else
     (let ([p0 (car pre)]
           [p1 (cadr pre)]
           [p2 (caddr pre)])
       (lambda (arg arg2 arg3)
         (if (and (p0 arg) (p1 arg2) (p2 arg3))
             (checked-output post contract blame span (function arg arg2 arg3))
             (apply-contracted-function-three-arg contracted-function
                                                  arg
                                                  arg2
                                                  arg3
                                                  (call-span span)))))]))

;; Reports that `output`, the result of calling the function `bind/c` made as
;; `contracted`, breaks its contract. Calls to it are inlined with the checks
;; of a contract, so it is kept out of line to keep that code small.
(define #%contract-result-violation
  (#%black-box
   (lambda (contracted output)
     (let ([contract (get-contract-struct contracted)])
       (check-output output contract (FunctionContract-blame contract) (current-function-span))))))

;; Gives `function` the contract of `contracted`, a function `bind/c` made.
(define (#%contract-attach function contracted)
  (attach-contract-struct! function (get-contract-struct contracted)))

(define (bind/c contract function name . span)
  (bind-blamed contract function (blame-for-function name) span))

;; `function` checked against `contract`. `span` is a list holding the span to
;; report violations at, or is empty to report them at each call.
(define (bind-blamed contract function blame span)
  (if (DependentContract? contract)
      (dependent-checked-function contract function blame span)
      (function-checked-function contract function blame span)))

(define (contract-part part)
  (if (or (FlatContract? part) (FunctionContract? part) (DependentContract? part))
      part
      (error "Unexpected value found in a function contract: " part)))

(define (function-checked-function contract function blame span)
  (define arity (length (FunctionContract-pre-conditions contract)))

  (let ([pre-conditions (map contract-part (FunctionContract-pre-conditions contract))])

    (let ([contracted-function
           (ContractedFunction (FunctionContract pre-conditions
                                                 (contract-part (FunctionContract-post-condition
                                                                 contract))
                                                 blame
                                                 (if (get-contract-struct function)
                                                     (cons (get-contract-struct function)
                                                           (FunctionContract-parents contract))
                                                     (FunctionContract-parents contract))
                                                 (FunctionContract-rest contract))
                               function
                               blame)])

      (let ([resulting-lambda-function

             (cond

               [(flat-function-contract? (ContractedFunction-contract contracted-function))
                (flat-checked-function contracted-function arity span)]

               ;; Extra arguments go through the general path
               [(FunctionContract-rest contract)
                (lambda args
                  (apply-contracted-function contracted-function
                                             args
                                             (if (empty? span)
                                                 (current-function-span)
                                                 (car span))))]

               ;; Switch on the arity so that we can fast path (and avoid allocating)
               ;; on low enough argument counts
               [(= 0 arity)

                (lambda ()
                  (apply-contracted-function contracted-function
                                             '()
                                             (if (empty? span)
                                                 (current-function-span)
                                                 (car span))))]

               [(= 1 arity)

                (lambda (arg)
                  (apply-contracted-function-one-arg contracted-function
                                                     arg
                                                     (if (empty? span)
                                                         (current-function-span)
                                                         (car span))))]

               [(= 2 arity)

                (lambda (arg arg2)
                  (apply-contracted-function-two-arg contracted-function
                                                     arg
                                                     arg2
                                                     (if (empty? span)
                                                         (current-function-span)
                                                         (car span))))]
               [(= 3 arity)

                (lambda (arg arg2 arg3)
                  (apply-contracted-function-three-arg contracted-function
                                                       arg
                                                       arg2
                                                       arg3
                                                       (if (empty? span)
                                                           (current-function-span)
                                                           (car span))))]
               [else

                (lambda args
                  (apply-contracted-function contracted-function
                                             args
                                             (if (empty? span)
                                                 (current-function-span)
                                                 (car span))))])])
        (attach-contract-struct! resulting-lambda-function
                                 (ContractedFunction-contract contracted-function))
        resulting-lambda-function))))

(define (make/c contract name)
  (cond
    [(FlatContract? contract) contract]
    [(FunctionContract? contract) contract]
    [(DependentContract? contract) contract]
    [else (FlatContract contract name)]))

(define-syntax ->/c
  (syntax-rules ()
    [(->/c r) (make-function/c (make/c r 'r))]
    [(->/c r ...) (make-function/c (make/c r 'r) ...)]))

;;@doc
;; Syntax:
;; A contract for a function that takes the arguments in parentheses, and any
;; number of arguments after them. The `#:rest` contract is checked against
;; the list of those extra arguments.
;;
;; # Examples
;;
;; ```scheme
;; (->*/c (string?) #:rest (listof int?) string?)
;; ```
(define-syntax ->*/c
  (syntax-rules ()
    [(->*/c (pre ...) #:rest rest post)
     (make-rest-function/c (list (make/c pre 'pre) ...) (make/c rest 'rest) (make/c post 'post))]))

;; The position of `name` in `names`, counting from `position`
(define (position-of-name name names position)
  (cond
    [(null? names) #f]
    [(equal? name (car names)) position]
    [else (position-of-name name (cdr names) (+ position 1))]))

;; `part` with the positions of its dependencies in `names` filled in
(define (dependent-part-with-positions part names)
  (if (and part (DependentPart-dependencies part))
      (DependentPart
       (DependentPart-name part)
       (DependentPart-dependencies part)
       (DependentPart-contract part)
       (DependentPart-text part)
       (map (lambda (dependency)
              (or (position-of-name dependency names 0)
                  (error! "->i:" (DependentPart-name part) "depends on" dependency "which it cannot")))
            (DependentPart-dependencies part))
       (DependentPart-keyword part)
       (DependentPart-optional? part))
      part))

(define (all-members? items lst)
  (or (null? items) (and (member (car items) lst) (all-members? (cdr items) lst))))

;; Orders the positions of `parts` so that each comes after the ones it
;; depends on. `waiting` pairs a position with its part.
(define (dependent-checking-order waiting checked)
  (if (null? waiting)
      (reverse checked)
      (let ([ready (filter (lambda (entry)
                             (all-members? (or (DependentPart-positions (cdr entry)) '()) checked))
                           waiting)])
        (when (null? ready)
          (error! "->i: these arguments depend on each other:"
                  (map (lambda (entry) (DependentPart-name (cdr entry))) waiting)))
        (dependent-checking-order
         (filter (lambda (entry) (not (member (car entry) (map car ready)))) waiting)
         (append (reverse (map car ready)) checked)))))

;; The keyword of an argument given by keyword, paired with what a call
;; passes to give it. It is called with both.
(define (keyword-argument . keyword-and-passed)
  (unless (keyword? (car keyword-and-passed))
    (error! "->i: expected an argument like [name contract], found" (car keyword-and-passed)))
  (cons (car keyword-and-passed) (cadr keyword-and-passed)))

(define (required-by-position? part)
  (not (or (DependentPart-keyword part) (DependentPart-optional? part))))

(define (optional-by-position? part)
  (and (DependentPart-optional? part) (not (DependentPart-keyword part))))

;; What each argument is called in an error: its keyword, or its place among
;; the arguments given by position
(define (argument-labels arguments required optional)
  (define by-position (append required optional))
  (map (lambda (part slot)
         (if (DependentPart-keyword part)
             (car (DependentPart-keyword part))
             (position-of-name slot by-position 0)))
       arguments
       (range 0 (length arguments))))

;;@doc
;; Creates the contract `->i` stands for, from its parts.
(define (make-dependent-function/c arguments rest pre result post)
  (define count (length arguments))
  (define with-rest
    (if rest
        (append arguments (list rest))
        arguments))
  (define names (map DependentPart-name with-rest))
  ;; The result is kept after the arguments and the list of extra ones
  (define result-names
    (append (map DependentPart-name arguments)
            (list (and rest (DependentPart-name rest)) (and result (DependentPart-name result)))))
  (define placed (map (lambda (part) (dependent-part-with-positions part names)) with-rest))
  (define (slots-of keep?)
    (filter (lambda (slot) (keep? (list-ref arguments slot))) (range 0 count)))
  (define required (slots-of required-by-position?))
  (define optional (slots-of optional-by-position?))
  (define keywords (slots-of DependentPart-keyword))
  (DependentContract (take placed count)
                     (and rest (list-ref placed count))
                     (dependent-part-with-positions pre names)
                     (dependent-part-with-positions result names)
                     (dependent-part-with-positions post result-names)
                     (dependent-checking-order (map cons (range 0 (length placed)) placed) '())
                     (ArgumentSlots required
                                    optional
                                    keywords
                                    (map (lambda (slot)
                                           (car (DependentPart-keyword (list-ref arguments slot))))
                                         keywords)
                                    (argument-labels arguments required optional))
                     void))

;; The contract or condition of `part`, given the values checked so far
(define (dependent-part-value part seen)
  (if (DependentPart-positions part)
      (apply (DependentPart-contract part)
             (map (lambda (position) (vector-ref seen position)) (DependentPart-positions part)))
      (DependentPart-contract part)))

;; `checked` as the contracts that depend on it get it. A function is wrapped
;; again, so that the contract is blamed for how it calls it.
(define (as-the-contract-sees contract value checked blame span)
  (if (FlatContract? contract)
      checked
      (bind-blamed contract value blame (list span))))

(define (dependent-arity-error contract given span)
  (define slots (DependentContract-slots contract))
  (define required (length (ArgumentSlots-required slots)))
  (error-with-span span
                   "Arity mismatch, function expected "
                   (cond
                     [(DependentContract-rest contract) (to-string "at least" required)]
                     [(null? (ArgumentSlots-optional slots)) required]
                     [else
                      (to-string required "to" (+ required (length (ArgumentSlots-optional slots))))])
                   "Found: "
                   given))

;; Puts the arguments given by position in their places, and returns the ones left over
(define (place-required! values slots given contract count span)
  (cond
    [(null? slots) given]
    [(null? given) (dependent-arity-error contract count span)]
    [else
     (vector-set! values (car slots) (car given))
     (place-required! values (cdr slots) (cdr given) contract count span)]))

(define (place-optional! values slots given)
  (if (or (null? slots) (null? given))
      given
      (begin
        (vector-set! values (car slots) (car given))
        (place-optional! values (cdr slots) (cdr given)))))

(define (supplied-values values slots)
  (cond
    [(null? slots) '()]
    [(unsupplied-arg? (vector-ref values (car slots))) (supplied-values values (cdr slots))]
    [else (cons (vector-ref values (car slots)) (supplied-values values (cdr slots)))]))

;; The arguments given by keyword, as a call passes them
(define (supplied-keywords values parts slots)
  (cond
    [(null? slots) '()]
    [(unsupplied-arg? (vector-ref values (car slots))) (supplied-keywords values parts (cdr slots))]
    [else
     (cons (cdr (DependentPart-keyword (list-ref parts (car slots))))
           (cons (vector-ref values (car slots)) (supplied-keywords values parts (cdr slots))))]))

(define (apply-dependent-contract contract blame function arguments span)
  (define parts (DependentContract-arguments contract))
  (define rest (DependentContract-rest contract))
  (define pre (DependentContract-pre contract))
  (define slots (DependentContract-slots contract))
  (define keywords (ArgumentSlots-keywords slots))
  (define labels (ArgumentSlots-labels slots))
  (define count (length parts))
  (define by-position
    (if (null? keywords)
        arguments
        (plist-get-positional-arg-list arguments 0)))

  ;; The arguments, then the list of extra ones, then the result. `checked`
  ;; is what the function gets and `seen` what the contracts get.
  (define checked (make-vector (+ count 2) the-unsupplied-arg))
  (define seen (make-vector (+ count 2) the-unsupplied-arg))

  (unless (null? keywords)
    (plist-check-keywords arguments (ArgumentSlots-declared slots) (Blame-server blame)))

  (let ([extra (place-optional! checked
                                (ArgumentSlots-optional slots)
                                (place-required! checked
                                                 (ArgumentSlots-required slots)
                                                 by-position
                                                 contract
                                                 (length by-position)
                                                 span))])
    (cond
      [rest (vector-set! checked count extra)]
      [(not (null? extra)) (dependent-arity-error contract (length by-position) span)]))

  (for-each (lambda (slot)
              (let ([part (list-ref parts slot)])
                (vector-set! checked
                             slot
                             (plist-try-get arguments
                                            (cdr (DependentPart-keyword part))
                                            the-unsupplied-arg))
                (when (and (not (DependentPart-optional? part))
                           (unsupplied-arg? (vector-ref checked slot)))
                  (error-with-span span
                                   "This function call is missing the argument"
                                   (car (DependentPart-keyword part))))))
            keywords)

  (for-each (lambda (slot)
              (let ([value (vector-ref checked slot)])
                (unless (unsupplied-arg? value)
                  (let ([contract (dependent-part-value (if (= slot count)
                                                            rest
                                                            (list-ref parts slot))
                                                        seen)])
                    (vector-set! checked
                                 slot
                                 (test-arg contract
                                           value
                                           span
                                           blame
                                           (if (= slot count)
                                               (length (ArgumentSlots-required slots))
                                               (list-ref labels slot))))
                    (vector-set! seen
                                 slot
                                 (as-the-contract-sees contract
                                                       value
                                                       (vector-ref checked slot)
                                                       (blame-for-dependency blame)
                                                       span))))))
            (DependentContract-order contract))

  (when (and pre (not (dependent-part-value pre seen)))
    (error-with-span span
                     "This function call broke the #:pre condition of the contract: "
                     (contract->string contract)
                     ", blaming "
                     (Blame-client blame)))

  (checked-dependent-result
   contract
   blame
   (apply function
          (append (supplied-values checked (ArgumentSlots-required slots))
                  (supplied-values checked (ArgumentSlots-optional slots))
                  (if rest
                      (vector-ref checked count)
                      '())
                  (supplied-keywords checked parts keywords)))
   seen
   span))

;; Checks `output`, the result of a call with the arguments in `seen`
(define (checked-dependent-result contract blame output seen span)
  (define range (DependentContract-range contract))
  (define post (DependentContract-post contract))
  (define result-slot (+ (length (DependentContract-arguments contract)) 1))
  (define result-contract (and range (dependent-part-value range seen)))
  (define result
    (if range
        (check-result output result-contract contract blame span)
        output))
  (when post
    (vector-set! seen
                 result-slot
                 (if range
                     (as-the-contract-sees result-contract
                                           output
                                           result
                                           (blame-for-dependent-result blame)
                                           span)
                     output))
    (unless (dependent-part-value post seen)
      (error-with-span span
                       "This function call broke the #:post condition of the contract: "
                       (contract->string contract)
                       "blaming: "
                       (Blame-server blame))))
  result)

;; Whether calls can be checked without collecting the arguments: up to three
;; of them, all required and given by position, checked in the order written.
(define (direct-dependent-contract? contract)
  (define parts (DependentContract-arguments contract))
  (define slots (DependentContract-slots contract))
  (and (<= (length parts) 3)
       (not (DependentContract-rest contract))
       (null? (ArgumentSlots-optional slots))
       (null? (ArgumentSlots-keywords slots))
       (equal? (DependentContract-order contract) (range 0 (length parts)))
       (all-flat-or-dependent? (if (DependentContract-range contract)
                                   (cons (DependentContract-range contract) parts)
                                   parts))))

(define (all-flat-or-dependent? parts)
  (or (null? parts)
      (and (or (DependentPart-positions (car parts)) (FlatContract? (DependentPart-contract (car parts))))
           (all-flat-or-dependent? (cdr parts)))))

;; A function that picks the value at `position` out of three arguments and
;; the result of a function that takes `count`
(define (direct-value-at position count)
  (cond
    [(> position count) (lambda (a b c result) result)]
    [(= position 0) (lambda (a b c result) a)]
    [(= position 1) (lambda (a b c result) b)]
    [else (lambda (a b c result) c)]))

;; A function from three arguments and the result to the contract or condition of `part`
(define (direct-part-value part count)
  (define positions (DependentPart-positions part))
  (define make (DependentPart-contract part))
  (cond
    [(not positions) (lambda (a b c result) make)]
    [(null? positions) (lambda (a b c result) (make))]
    [(null? (cdr positions))
     (let ([first (direct-value-at (car positions) count)])
       (lambda (a b c result) (make (first a b c result))))]
    [(null? (cddr positions))
     (let ([first (direct-value-at (car positions) count)]
           [second (direct-value-at (cadr positions) count)])
       (lambda (a b c result) (make (first a b c result) (second a b c result))))]
    [else
     (let ([values (map (lambda (position) (direct-value-at position count)) positions)])
       (lambda (a b c result) (apply make (map (lambda (value) (value a b c result)) values))))]))

;; A function saying whether a value passes the contract of `part`. For a
;; part with dependencies it also takes the three arguments, and says no when
;; the contract it gets is not a flat one.
(define (direct-check part count)
  (if (DependentPart-positions part)
      (let ([contract-for (direct-part-value part count)])
        (lambda (value a b c)
          (let ([contract (contract-for a b c void)])
            (and (FlatContract? contract) ((FlatContract-predicate contract) value)))))
      (FlatContract-predicate (DependentPart-contract part))))

(define (part-depends? part)
  (if (DependentPart-positions part) #t #f))

(define-syntax direct-passes?
  (syntax-rules ()
    [(_ depends? check value a b c)
     (if depends?
         (check value a b c)
         (check value))]))

;; The arguments of a direct call, laid out as `checked-dependent-result` reads them
(define (direct-arguments-seen count a b c)
  (define seen (make-vector (+ count 2) the-unsupplied-arg))
  (when (> count 0)
    (vector-set! seen 0 a))
  (when (> count 1)
    (vector-set! seen 1 b))
  (when (> count 2)
    (vector-set! seen 2 c))
  seen)

;; `call`, the call of the function, with its result checked
(define-syntax direct-dependent-result
  (syntax-rules ()
    [(_ contract blame count result-depends? result? post? span call a b c)
     (let ([output call])
       (if (and (or (not result?) (direct-passes? result-depends? result? output a b c))
                (or (not post?) (post? a b c output)))
           output
           (checked-dependent-result contract
                                     blame
                                     output
                                     (direct-arguments-seen count a b c)
                                     (call-span span))))]))

;; Checks calls argument by argument while every contract is a flat one that
;; passes. Otherwise the general path checks the call again, to wrap what
;; needs it or to report what failed.
(define (direct-dependent-function contract function blame span)
  (define parts (DependentContract-arguments contract))
  (define count (length parts))
  (define range (DependentContract-range contract))
  (define pre (DependentContract-pre contract))
  (define post (DependentContract-post contract))
  (direct-function-of-arity contract
                            function
                            blame
                            span
                            count
                            (map (lambda (part) (direct-check part count)) parts)
                            (map part-depends? parts)
                            (and pre (direct-part-value pre count))
                            (and range (direct-check range count))
                            (and range (part-depends? range))
                            (and post (direct-part-value post count))))

(define (direct-function-of-arity contract
                                  function
                                  blame
                                  span
                                  count
                                  checks
                                  depends
                                  pre?
                                  result?
                                  result-depends?
                                  post?)
  (cond
    [(= count 0)
     (lambda ()
       (if (or (not pre?) (pre? void void void void))
           (direct-dependent-result contract
                                    blame
                                    count
                                    result-depends?
                                    result?
                                    post?
                                    span
                                    (function)
                                    void
                                    void
                                    void)
           (apply-dependent-contract contract blame function '() (call-span span))))]
    [(= count 1)
     (let ([first? (car checks)]
           [first-depends? (car depends)])
       (lambda (a)
         (if (and (direct-passes? first-depends? first? a a void void)
                  (or (not pre?) (pre? a void void void)))
             (direct-dependent-result contract
                                      blame
                                      count
                                      result-depends?
                                      result?
                                      post?
                                      span
                                      (function a)
                                      a
                                      void
                                      void)
             (apply-dependent-contract contract blame function (list a) (call-span span)))))]
    [(= count 2)
     (let ([first? (car checks)]
           [first-depends? (car depends)]
           [second? (cadr checks)]
           [second-depends? (cadr depends)])
       (lambda (a b)
         (if (and (direct-passes? first-depends? first? a a b void)
                  (direct-passes? second-depends? second? b a b void)
                  (or (not pre?) (pre? a b void void)))
             (direct-dependent-result contract
                                      blame
                                      count
                                      result-depends?
                                      result?
                                      post?
                                      span
                                      (function a b)
                                      a
                                      b
                                      void)
             (apply-dependent-contract contract blame function (list a b) (call-span span)))))]
    [else
     (let ([first? (car checks)]
           [first-depends? (car depends)]
           [second? (cadr checks)]
           [second-depends? (cadr depends)]
           [third? (caddr checks)]
           [third-depends? (caddr depends)])
       (lambda (a b c)
         (if (and (direct-passes? first-depends? first? a a b c)
                  (direct-passes? second-depends? second? b a b c)
                  (direct-passes? third-depends? third? c a b c)
                  (or (not pre?) (pre? a b c void)))
             (direct-dependent-result contract
                                      blame
                                      count
                                      result-depends?
                                      result?
                                      post?
                                      span
                                      (function a b c)
                                      a
                                      b
                                      c)
             (apply-dependent-contract contract blame function (list a b c) (call-span span)))))]))

;; Reports that `output`, the result of calling the function `bind/c` made as
;; `contracted` with `arguments`, breaks its `->i` contract. Calls to it are
;; inlined with the checks of a contract, so it is kept out of line.
(define #%dependent-result-violation
  (#%black-box
   (lambda (contracted output . arguments)
     (let ([contract (get-contract-struct contracted)])
       (let ([seen (make-vector (+ (length arguments) 2) the-unsupplied-arg)])
         (place-optional! seen (range 0 (length arguments)) arguments)
         (checked-dependent-result contract
                                   (DependentContract-blame contract)
                                   output
                                   seen
                                   (current-function-span)))))))

(define (dependent-checked-function contract function blame span)
  (let ([attached (DependentContract (DependentContract-arguments contract)
                                     (DependentContract-rest contract)
                                     (DependentContract-pre contract)
                                     (DependentContract-range contract)
                                     (DependentContract-post contract)
                                     (DependentContract-order contract)
                                     (DependentContract-slots contract)
                                     blame)])
    (let ([checked-function
           (if (direct-dependent-contract? attached)
               (direct-dependent-function attached function blame span)
               (lambda args (apply-dependent-contract attached blame function args (call-span span))))])
      (attach-contract-struct! checked-function attached)
      checked-function)))

(define-syntax dependent-part
  (syntax-rules ()
    [(_ optional? keyword [name (dependency ...) contract])
     (DependentPart 'name
                    '(dependency ...)
                    (lambda (dependency ...) (make/c contract 'contract))
                    'contract
                    #f
                    keyword
                    optional?)]
    [(_ optional? keyword [name contract])
     (DependentPart 'name #f (make/c contract 'contract) 'contract #f keyword optional?)]))

;; The parts for a list of arguments, where a keyword comes before the
;; argument it gives
(define-syntax dependent-parts
  (syntax-rules ()
    [(_ optional? (part ...) ()) (list part ...)]
    [(_ optional? (part ...) ((name . contract) more ...))
     (dependent-parts optional? (part ... (dependent-part optional? #f (name . contract))) (more ...))]
    [(_ optional? (part ...) (keyword argument more ...))
     (dependent-parts optional?
                      (part ... (dependent-part optional? (keyword-argument 'keyword keyword) argument))
                      (more ...))]))

(define-syntax dependent-range
  (syntax-rules (any)
    [(_ any) #f]
    [(_ range) (dependent-part #f #f range)]))

(define-syntax dependent-condition
  (syntax-rules ()
    [(_ (dependency ...) condition)
     (DependentPart '#%condition
                    '(dependency ...)
                    (lambda (dependency ...) condition)
                    'condition
                    #f
                    #f
                    #f)]))

(define-syntax dependent-contract-after-arguments
  (syntax-rules ()
    [(_ arguments rest #:pre pre-dependencies pre range #:post post-dependencies post)
     (make-dependent-function/c arguments
                                rest
                                (dependent-condition pre-dependencies pre)
                                (dependent-range range)
                                (dependent-condition post-dependencies post))]
    [(_ arguments rest #:pre pre-dependencies pre range)
     (make-dependent-function/c arguments
                                rest
                                (dependent-condition pre-dependencies pre)
                                (dependent-range range)
                                #f)]
    [(_ arguments rest range #:post post-dependencies post)
     (make-dependent-function/c arguments
                                rest
                                #f
                                (dependent-range range)
                                (dependent-condition post-dependencies post))]
    [(_ arguments rest range)
     (make-dependent-function/c arguments rest #f (dependent-range range) #f)]))

;;@doc
;; Syntax:
;; A contract for a function where the contract on an argument or on the
;; result can depend on the other arguments. Each argument is `[name contract]`,
;; or `[name (other ...) contract]` when the contract uses the arguments named
;; `other ...`. An argument given by keyword has the keyword before it. The
;; result is written the same way, or as `any` to leave it unchecked.
;;
;; A second list holds the optional arguments. One that a call leaves out is
;; not checked, and is `the-unsupplied-arg` to the contracts that depend on it.
;;
;; `#:rest` is a contract on the list of extra arguments. `#:pre` and `#:post`
;; are conditions on the call as a whole, and `#:post` can name the result.
;;
;; ```scheme
;; (->i ([name contract] ... #:keyword [name contract] ...)
;;      ([name contract] ... #:keyword [name contract] ...)
;;      #:rest [name contract]
;;      #:pre (name ...) condition
;;      [name contract]
;;      #:post (name ...) condition)
;; ```
;;
;; # Examples
;;
;; ```scheme
;; (define/contract (vector-at v i)
;;   (->i ([v vector?] [i (v) (and/c int? (</c (vector-length v)))]) [result any/c])
;;   (vector-ref v i))
;;
;; (define/contract (clamp x #:low low #:high [high 100])
;;   (->i ([x number?] #:low [low number?])
;;        (#:high [high (low) (>=/c low)])
;;        [result (low) (>=/c low)])
;;   (min high (max low x)))
;; ```
(define-syntax ->i
  (syntax-rules ()
    [(_ (required ...) #:rest rest after ...)
     (dependent-contract-after-arguments (dependent-parts #f () (required ...))
                                         (dependent-part #f #f rest)
                                         after ...)]
    [(_ (required ...) #:pre dependencies pre after ...)
     (dependent-contract-after-arguments (dependent-parts #f () (required ...))
                                         #f
                                         #:pre
                                         dependencies
                                         pre
                                         after ...)]
    [(_ (required ...) range)
     (dependent-contract-after-arguments (dependent-parts #f () (required ...)) #f range)]
    [(_ (required ...) range #:post dependencies post)
     (dependent-contract-after-arguments (dependent-parts #f () (required ...))
                                         #f
                                         range
                                         #:post
                                         dependencies
                                         post)]
    [(_ (required ...) (optional ...) #:rest rest after ...)
     (dependent-contract-after-arguments (append (dependent-parts #f () (required ...))
                                                 (dependent-parts #t () (optional ...)))
                                         (dependent-part #f #f rest)
                                         after ...)]
    [(_ (required ...) (optional ...) after ...)
     (dependent-contract-after-arguments (append (dependent-parts #f () (required ...))
                                                 (dependent-parts #t () (optional ...)))
                                         #f
                                         after ...)]))

;;@doc
;; Syntax:
;; Macro for basic usage of contracts.
;;
;; Matches the typical syntax of define, however the result is wrapped
;; in the provided contract.
;;
;; # Examples
;;
;; ```scheme
;; (define/contract (adding1 x)
;;    (->/c number? number?)
;;    (+ x 1))
;; ```
(define-syntax define/contract
  (syntax-rules ()
    [(define/contract (name args ... . rest)
       contract
       body ...)
     (begin
       (define name
         (lambda (args ... . rest)
           body ...))
       (set! name (bind/c contract name 'name))
       void)]
    [(define/contract (name args ...)
       contract
       body ...)
     (begin
       (define name
         (lambda (args ...)
           body ...))
       (set! name (bind/c contract name 'name))
       void)
     ;  (define name (bind/c contract (lambda (args ...) body ...) 'name))
     ]
    [(define/contract name
       contract
       expr)
     (define name ((bind/c (make-function/c (make/c contract 'contract)) (lambda () expr))))]))

(provide (for-syntax contract/out/test))

(define-syntax contract/out/test
  (syntax-rules ()
    [(contract/out/test name contract) (%require-ident-spec name (bind/c contract name 'name))]))

;;;;;;;;;;;;;;;;;;;;;;;;;; Types ;;;;;;;;;;;;;;;;;;;;;;

;; The parts a combinator made a contract from, kept with the predicate that
;; checks it so the contract can be read back as a type.
(struct CombinedPredicate (kind parts check) #:prop:procedure 2)

(provide contract?
         listof
         cons/c
         hashof
         non-empty-listof
         </c
         >/c
         <=/c
         >=/c
         any/c
         and/c
         or/c
         custom/c)

(define (loop pred lst)
  (cond
    [(null? lst) #t]
    [(pred (car lst)) (loop pred (cdr lst))]
    [else #f]))

;; Contract combinators
(define (listof pred)
  (make/c (CombinedPredicate 'listof
                             (list pred)
                             (lambda (lst)
                               (cond
                                 [(null? lst) #t]
                                 [(list? lst) (loop pred lst)]
                                 [else #f])))
          (list 'listof (contract-or-procedure-name pred))))

(define (cons/c car-pred cdr-pred)
  (make/c (CombinedPredicate 'cons/c
                             (list car-pred cdr-pred)
                             (λ (pair) (and (pair? pair) (car-pred (car pair)) (cdr-pred (cdr pair)))))
          (list 'cons/c (contract-or-procedure-name car-pred) (contract-or-procedure-name cdr-pred))))

(define (hashof key-pred value-pred)
  (make/c
   (CombinedPredicate 'hashof
                      (list key-pred value-pred)
                      (lambda (hashmap)
                        ;; For hashof - we want to assert that both all of the keys and all of the values abide by
                        ;; a specific predicate
                        (and (hash? hashmap)
                             ((listof key-pred) (hash-keys->list hashmap))
                             ((listof value-pred) (hash-values->list hashmap)))))
   (list 'hashof (contract-or-procedure-name key-pred) (contract-or-procedure-name value-pred))))

(define (contract-or-procedure-name x)
  (cond
    [(FlatContract? x) (FlatContract-name x)]
    [(FunctionContract? x) (string->symbol (contract->string x))]
    [else
     (let ([lookup (function-name x)])
       (if (string? lookup)
           (string->symbol lookup)
           '#<function>))]))

;; Like listof, however requires that the list is non empty as well
(define (non-empty-listof pred)
  (make/c (CombinedPredicate 'non-empty-listof
                             (list pred)
                             (lambda (lst)
                               (cond
                                 [(null? lst) #f]
                                 [(list? lst) (loop pred lst)]
                                 [else #f])))
          (list 'non-empty-listof (contract-or-procedure-name pred))))

;; Contracts for <
(define (</c n)
  (make/c (fn (x) (< x n)) (list '</c n)))

;; Contracts for >
(define (>/c n)
  (make/c (fn (x) (> x n)) (list '>/c n)))

;; Contracts for <=
(define (<=/c n)
  (make/c (fn (x) (<= x n)) (list '<=/c n)))

;; Contracts for >=
(define (>=/c n)
  (make/c (fn (x) (>= x n)) (list '>=/c n)))

;; Satisfies any single value
(define any/c (make/c (fn (_) #t) 'any/c))

;; produces a function compatible with contract definitions
(define (and/c x y)
  (make/c (CombinedPredicate 'and/c (list x y) (lambda (z) (and (x z) (y z))))
          (list 'and/c (contract-or-procedure-name x) (contract-or-procedure-name y))))

;; produces a function compatible with contract definitions
(define (or/c x y)
  (make/c (CombinedPredicate 'or/c (list x y) (lambda (z) (or (x z) (y z))))
          (list 'or/c (contract-or-procedure-name x) (contract-or-procedure-name y))))

;;@doc
;; A contract for the values of the host type named `name`, the name its values
;; report, like `"app::Counter"`.
(define (custom/c name)
  (make/c (CombinedPredicate 'custom
                             (list name)
                             (lambda (value) (equal? (#%custom-type-name value) name)))
          (list 'custom/c name)))

(define combinators (hashset listof non-empty-listof </c >/c <=/c >=/c and/c or/c custom/c))

(define (contract? predicate-or-contract)
  (cond
    [(FlatContract? predicate-or-contract) #t]
    [(FunctionContract? predicate-or-contract) #t]
    [(DependentContract? predicate-or-contract) #t]
    [(function? predicate-or-contract)
     (or (equal? (arity? predicate-or-contract) 1)
         (hashset-contains? combinators predicate-or-contract))]
    [else #f]))

;; TODO: Come back to this - I think I need to be very specific about the then-contract and else-contract
;; and how they get applied
; (define (if/c predicate then-contract else-contract)
;     (make/c

;         (lambda (x) (if (predicate x)
;                         (then-contract predicate)
;                         (else-contract predicate)))
;         (list 'if/c then-contract else-contract)))

; (define (type/c type contract)
;     (and/c

; )

; (define (int/c ))
