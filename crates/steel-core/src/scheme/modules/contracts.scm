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
         #%contract-proof-failed
         contract-violation?
         #%contract-violation
         #%contract-at-site
         #%argument-contract
         #%function-argument-violation
         #%function-argument-result-violation
         #%function-argument-dependent-result-violation
         (for-syntax ->/c)
         (for-syntax ->*/c)
         (for-syntax ->i)
         make-dependent-function/c
         #%independent-parts
         #%list-of?
         #%vector-of?
         #%hash-of?
         #%struct-fields-pass?
         #%passes?
         #%means
         #%summary-part
         #%with-summary
         #%keyword-argument
         DependentContract?
         the-unsupplied-arg
         unsupplied-arg?
         (for-syntax define/contract))

(require-builtin steel/base)
(require "#%private/steel/contract-summary")

;; struct definitions
(struct FlatContract (predicate name)
  #:prop:procedure 0
  #:printer (lambda (obj printer-function) (printer-function (contract->string obj))))
;; Who is blamed when a contract is broken: `server` for a bad result and
;; `client` for a bad argument. `contract` is blamed when an `->i` contract
;; itself misuses an argument it was given.
(struct Blame (server client contract))

;; Function Contract - keep track of preconditions and post conditions, who
;; is blamed for breaking it, and the span a violation is reported at. `rest`
;; is the contract on the list of the arguments past the pre-conditions, or
;; #f when the function takes no others. `function` is the function the
;; contract is attached to, or #f before it is attached. `wrap` makes the
;; function that checks the contract, given the contract as it is attached.
(struct FunctionContract (pre-conditions post-condition blame span rest function wrap)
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
;; the positions of the arguments in the order to check them. `function` is
;; the function the contract is attached to, or #f before it is attached,
;; and `span` is where a violation is reported.
(struct DependentContract (arguments rest pre range post order slots blame function span)
  #:printer (lambda (obj printer-function) (printer-function (contract->string obj))))

;; A contract a combinator like `listof` made from the contract of a
;; function. `test` says whether a value could pass. `wrap` takes a value
;; that could, and what checks a function against a contract, and gives the
;; value with the functions in it checked.
(struct WrappingContract (name test wrap)
  #:prop:procedure 1
  #:printer (lambda (obj printer-function) (printer-function (contract->string obj))))

;; What `DependentPart-optional?` and `DependentPart-keyword` are, by name
(define required-part #f)
(define optional-part #t)
(define no-keyword #f)

;; What an optional argument that was not given is to a contract that depends on it
(struct UnsuppliedArgument ())
(define the-unsupplied-arg (UnsuppliedArgument))
(define unsupplied-arg? UnsuppliedArgument?)

;; Alias the name for clarity
(define make-flat-contract FlatContract)

;; `contracts` as they are written, with a space between each
(define (contracts->string contracts)
  (string-join (map contract->string contracts) " "))

;; Formats a contract nicely as a string
(define (contract->string contract)
  (cond
    [(FlatContract? contract) (symbol->string (FlatContract-name contract))]
    [(WrappingContract? contract) (symbol->string (WrappingContract-name contract))]
    [(and (FunctionContract? contract) (FunctionContract-rest contract))
     (string-append "(->* ("
                    (contracts->string (FunctionContract-pre-conditions contract))
                    ") #:rest "
                    (contract->string (FunctionContract-rest contract))
                    " "
                    (contract->string (FunctionContract-post-condition contract))
                    ")")]
    [(FunctionContract? contract)
     (string-append "(-> "
                    (contracts->string (append (FunctionContract-pre-conditions contract)
                                               (list (FunctionContract-post-condition contract))))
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

;; The contract as it is written inside another
(define (function-contract->datum contract)
  (define pre (map contract-or-procedure-name (FunctionContract-pre-conditions contract)))
  (define post (contract-or-procedure-name (FunctionContract-post-condition contract)))
  (if (FunctionContract-rest contract)
      (list '->* pre '#:rest (contract-or-procedure-name (FunctionContract-rest contract)) post)
      (cons '-> (append pre (list post)))))

;; The blame for a function called `name` with a contract attached
(define (blame-for-function name)
  (Blame name (to-string "the caller of" name) (to-string "the contract on" name)))

;; `blame` for a call made in `module`, when it is known
(define (blame-for-client blame module)
  (if module
      (Blame (Blame-server blame) (to-string (Blame-client blame) "in" module) (Blame-contract blame))
      blame))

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
    (let ([split (split-last conditions)]) (function-contract (first split) #f (second split)))))

;;@doc
;; Creates a `FunctionContract` for a function that takes the arguments in
;; `pre-conditions`, and any number after them. `rest` is checked against the
;; list of those extra arguments.
(define (make-rest-function/c pre-conditions rest post-condition)
  (function-contract pre-conditions rest post-condition))

(define (contract-part part)
  (if (or (FlatContract? part)
          (FunctionContract? part)
          (DependentContract? part)
          (WrappingContract? part))
      part
      (error "Unexpected value found in a function contract: " part)))

;; A function contract that is not attached to a function yet. What checking
;; a function takes that does not depend on the function is worked out here,
;; once, so that attaching the contract makes one closure.
(define (function-contract pre-conditions rest post-condition)
  (let ([pre (map contract-part pre-conditions)]
        [post (contract-part post-condition)])
    (FunctionContract pre post void #f (and rest (contract-part rest)) #f (function-wrapper pre rest post))))

;; Raises an error of `kind` at `span`. The message is `message`, and then,
;; when they are given, a value as it is written and what comes after it.
(define (raise-at span kind message . value-and-after)
  (raise-error-with-span (with-handler (lambda (raised) raised)
                                       (apply #%error-of-kind kind message value-and-after))
                         span))

(define (contract-violation span before value after)
  (raise-at span 'contract-violation before value after))

;;@doc
;; Whether `value` is the error raised when a contract is broken.
(define (contract-violation? value)
  (and (error-object? value) (equal? (error-object-kind value) 'contract-violation)))

;; What an error calls the argument at `position`: a keyword, or a place
;; among the arguments given by position, counted from one
(define (argument-label position)
  (if (int? position)
      (to-string (+ position 1))
      (to-string position)))

;; `value`, which could pass `contract`, as the contract hands it on: a
;; function is wrapped in its contract, and so is each one a combinator finds.
(define (checked-against contract value blame span)
  (cond
    [(FlatContract? contract) value]
    [(WrappingContract? contract)
     ((WrappingContract-wrap contract) value
                                       (lambda (part function) (bind-blamed part function blame span)))]
    [else (bind-blamed contract value blame span)]))

;; Whether `value` could pass `contract`: all there is to pass for a test,
;; and for the contract of a function, that the value is one
(define (could-pass? contract value)
  (cond
    ;; Called through its predicate: calling the contract itself goes
    ;; through the struct, which is slower
    [(FlatContract? contract) ((FlatContract-predicate contract) value)]
    [(WrappingContract? contract) ((WrappingContract-test contract) value)]
    [else (procedure? value)]))

;; Why a value did not pass `contract`
(define (why-refused contract)
  (if (or (FunctionContract? contract) (DependentContract? contract))
      (string-append ", which is not a function, as " (contract->string contract) " asks")
      (string-append ", which " (contract->string contract) " refuses")))

(define (unexpected-contract? contract)
  (not (or (FlatContract? contract)
           (WrappingContract? contract)
           (FunctionContract? contract)
           (DependentContract? contract))))

;; Checks `arg`, the argument at `position`, against `contract`. A function is
;; returned wrapped in its contract.
(define (test-arg contract arg span blame position)
  (cond
    [(unexpected-contract? contract) (error! "Unexpected value in pre conditions: " contract)]
    [(could-pass? contract arg) (checked-against contract arg (blame-for-argument blame) span)]
    [else
     (contract-violation span
                         (string-append "contract violation: argument " (argument-label position) " is ")
                         arg
                         (string-append (why-refused contract) ", blaming " (to-string (Blame-client blame))))]))

(define (map-each-with-index func lst1 lst2 accum i)
  (if (empty? lst1)
      ;; Reverse the accum, if it exists
      (reverse accum)

      (let ([evaluated (func (car lst1) (car lst2) i)])
        (map-each-with-index func (cdr lst1) (cdr lst2) (cons evaluated accum) (+ i 1)))))

(define (verify-preconditions-test self-contract arguments blame span)
  (define pre-conditions (FunctionContract-pre-conditions self-contract))
  (define rest (FunctionContract-rest self-contract))
  (define fixed (length pre-conditions))

  (unless (if rest
              (>= (length arguments) fixed)
              (equal? (length arguments) fixed))
    (raise-at span
              'arity-mismatch
              (to-string "function expected"
                         (if rest
                             (to-string "at least" fixed)
                             fixed)
                         "arguments, found"
                         (length arguments))))

  (if rest
      (append (map-each-with-index (lambda (arg contract i) (test-arg contract arg span blame i))
                    (take arguments fixed)
                    pre-conditions
                    '()
                    0)
              (test-arg rest (drop arguments fixed) span blame fixed))
      (map-each-with-index (lambda (arg contract i) (test-arg contract arg span blame i))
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
    [(unexpected-contract? contract) (error! "Unhandled value in post condition: " contract)]
    [(could-pass? contract output) (checked-against contract output blame span)]
    [else
     (contract-violation span
                         "contract violation: the result is "
                         output
                         (string-append (why-refused contract)
                                        ", in the contract "
                                        (contract->string self-contract)
                                        ", blaming "
                                        (to-string (Blame-server blame))))]))

;; Calls the function `contract` is attached to with `arguments`, with every
;; check made.
(define (apply-function-contract contract arguments span)
  (define blame (FunctionContract-blame contract))
  (define validated-arguments (verify-preconditions-test contract arguments blame span))
  (define output (apply (FunctionContract-function contract) validated-arguments))
  (check-output output contract blame span))

;; The same for one, two and three arguments, without a list of them
(define (apply-function-contract-one-arg contract arg span)
  (define preconditions (FunctionContract-pre-conditions contract))
  (define blame (FunctionContract-blame contract))
  (let ([output ((FunctionContract-function contract) (test-arg (car preconditions) arg span blame 0))])
    (check-output output contract blame span)))

(define (apply-function-contract-two-arg contract arg arg2 span)
  (define preconditions (FunctionContract-pre-conditions contract))
  (define blame (FunctionContract-blame contract))
  (let ([output ((FunctionContract-function contract)
                 (test-arg (list-ref preconditions 0) arg span blame 0)
                 (test-arg (list-ref preconditions 1) arg2 span blame 1))])
    (check-output output contract blame span)))

(define (apply-function-contract-three-arg contract arg arg2 arg3 span)
  (define preconditions (FunctionContract-pre-conditions contract))
  (define blame (FunctionContract-blame contract))
  (let ([output ((FunctionContract-function contract)
                 (test-arg (list-ref preconditions 0) arg span blame 0)
                 (test-arg (list-ref preconditions 1) arg2 span blame 1)
                 (test-arg (list-ref preconditions 2) arg3 span blame 2))])
    (check-output output contract blame span)))

;; Whether every element of `lst` passes `pred`
(define (all-pass? pred lst)
  (or (null? lst) (and (pred (car lst)) (all-pass? pred (cdr lst)))))

;; `call`, the call of the function `contract` is attached to, with its
;; result checked.
(define-syntax checked-output
  (syntax-rules ()
    [(_ post contract span call)
     (let ([output call])
       (if (post output)
           output
           (check-output output contract (FunctionContract-blame contract) span)))]))

;; What `FunctionContract-wrap` is for a contract with these parts
(define (function-wrapper pre rest post)
  (define arity (length pre))
  (cond
    [(and (not rest) (<= arity 3) (FlatContract? post) (all-pass? FlatContract? pre))
     (flat-wrapper (map FlatContract-predicate pre) (FlatContract-predicate post) arity)]
    ;; Extra arguments go through the general path
    [rest
     (lambda (contract span) (lambda args (apply-function-contract contract args span)))]
    ;; Switch on the arity so that we can fast path (and avoid allocating)
    ;; on low enough argument counts
    [(= 0 arity) (lambda (contract span) (lambda () (apply-function-contract contract '() span)))]
    [(= 1 arity)
     (lambda (contract span) (lambda (arg) (apply-function-contract-one-arg contract arg span)))]
    [(= 2 arity)
     (lambda (contract span)
       (lambda (arg arg2) (apply-function-contract-two-arg contract arg arg2 span)))]
    [(= 3 arity)
     (lambda (contract span)
       (lambda (arg arg2 arg3) (apply-function-contract-three-arg contract arg arg2 arg3 span)))]
    [else (lambda (contract span) (lambda args (apply-function-contract contract args span)))]))

;; The wrapper for a contract whose arguments and result are all checked by
;; flat contracts, for up to three arguments. It calls their predicates
;; directly. When one fails, the general path checks again to report it.
(define (flat-wrapper pre post arity)
  (cond
    [(= arity 0)
     (lambda (contract span)
       (let ([function (FunctionContract-function contract)])
         (lambda () (checked-output post contract span (function)))))]
    [(= arity 1)
     (let ([p0 (car pre)])
       (lambda (contract span)
         (let ([function (FunctionContract-function contract)])
           (lambda (arg)
             (if (p0 arg)
                 (checked-output post contract span (function arg))
                 (apply-function-contract-one-arg contract arg span))))))]
    [(= arity 2)
     (let ([p0 (car pre)]
           [p1 (cadr pre)])
       (lambda (contract span)
         (let ([function (FunctionContract-function contract)])
           (lambda (arg arg2)
             (if (and (p0 arg) (p1 arg2))
                 (checked-output post contract span (function arg arg2))
                 (apply-function-contract-two-arg contract arg arg2 span))))))]
    [else
     (let ([p0 (car pre)]
           [p1 (cadr pre)]
           [p2 (caddr pre)])
       (lambda (contract span)
         (let ([function (FunctionContract-function contract)])
           (lambda (arg arg2 arg3)
             (if (and (p0 arg) (p1 arg2) (p2 arg3))
                 (checked-output post contract span (function arg arg2 arg3))
                 (apply-function-contract-three-arg contract arg arg2 arg3 span))))))]))

;; A site is what the compiler knows of a call it wrote the checks of a
;; contract for: a list of the span to report a violation at and who made
;; the call, or #f for whoever the contract names.
(define site-span car)
(define site-client cadr)

;; `contracted`, a function `bind/c` made, as it is to a call at `site`
(define (#%contract-at-site contracted site)
  (let ([contract (get-contract-struct contracted)])
    (bind-blamed contract
                 (attached-function contract)
                 (blame-for-client (attached-blame contract) (site-client site))
                 (site-span site))))

;; The function a contract of either kind is attached to, and who is blamed
;; for breaking it
(define (attached-function contract)
  (if (DependentContract? contract)
      (DependentContract-function contract)
      (FunctionContract-function contract)))

(define (attached-blame contract)
  (if (DependentContract? contract)
      (DependentContract-blame contract)
      (FunctionContract-blame contract)))

;; Calls `contracted`, a function `bind/c` made, for a call at `site` that
;; failed a check the compiler wrote out. The checks are made again to
;; report the one that failed.
(define #%contract-violation
  (#%black-box (lambda (contracted site . arguments)
                 (apply (#%contract-at-site contracted site) arguments))))

;; For a call at `site` of `contracted`, a function `bind/c` made: the
;; contract of the function argument at `position`, paired with who is
;; blamed for it. The function is blamed for how it calls its argument, and
;; the caller for what the argument returns.
(define (function-argument-contract contracted site position)
  (cons (#%argument-contract contracted position)
        (blame-for-argument (blame-for-client (FunctionContract-blame (get-contract-struct contracted))
                                              (site-client site)))))

;; The contract of the argument at `position` of `contracted`, a function
;; `bind/c` made.
(define (#%argument-contract contracted position)
  (list-ref (FunctionContract-pre-conditions (get-contract-struct contracted)) position))

;; Calls `function`, the function argument at `position` of a call at `site`
;; of `contracted`, with `arguments` that failed a check the compiler wrote
;; out. The checks are made again to report the one that failed.
(define #%function-argument-violation
  (#%black-box
   (lambda (contracted site position function . arguments)
     (let ([found (function-argument-contract contracted site position)])
       (apply (bind-blamed (car found) function (cdr found) (site-span site)) arguments)))))

;; Reports that `output`, what the function argument at `position` of a call
;; at `site` of `contracted` returned, breaks that argument's contract.
(define #%function-argument-result-violation
  (#%black-box (lambda (contracted site position output)
                 (let ([found (function-argument-contract contracted site position)])
                   (check-output output (car found) (cdr found) (site-span site))))))

;; Reports that `output`, the result of a call at `site` of the function
;; `bind/c` made as `contracted`, breaks its contract. Calls to it are inlined
;; with the checks of a contract, so it is kept out of line to keep that code
;; small.
(define #%contract-result-violation
  (#%black-box
   (lambda (contracted site output)
     (let ([contract (get-contract-struct contracted)])
       (check-output output contract (FunctionContract-blame contract) (site-span site))))))

;; Called in place of a check the compiler took as decided, when
;; STEEL_VERIFY_CONTRACT_PROOFS leaves the check in and it comes out the
;; other way.
(define (#%contract-proof-failed name)
  (error "the compiler was wrong about a contract check of" name))

;; Gives `function` the contract of `contracted`, a function `bind/c` made.
(define (#%contract-attach function contracted)
  (attach-contract-struct! function (get-contract-struct contracted)))

;; What `->/c` and `->i` write beside the contract they make, for the
;; compiler to read: what the contract asks of a call (see
;; `#%private/steel/contract-summary`). `#%with-summary` gives the contract.
;; The rest stand for pieces of the summary, and nothing calls them.
(define #%with-summary (#%black-box (lambda (contract summary) contract)))
(define #%summary-part (#%black-box (lambda pieces pieces)))
(define #%passes? (#%black-box (lambda (predicate value) (predicate value))))
(define #%means (#%black-box (lambda (combinator name test) test)))

;; `function` checked against `contract`. A violation is reported at
;; `location`, where the contract was written. Without one it is where
;; `bind/c` was called.
(define (bind/c contract function name . location)
  (bind-blamed contract
               function
               (blame-for-function name)
               (if (empty? location)
                   (current-function-span)
                   (car location))))

;; `function` checked against `contract`, with violations reported at `span`.
(define (bind-blamed contract function blame span)
  (if (DependentContract? contract)
      (dependent-checked-function contract function blame span)
      (function-checked-function contract function blame span)))

;; `function` checked against `contract`: the contract as it is attached,
;; and the function `FunctionContract-wrap` makes for it.
(define (function-checked-function contract function blame span)
  (let ([own (get-contract-struct function)])
    (if (and (FunctionContract? own)
             (eq? (FunctionContract-wrap own) (FunctionContract-wrap contract))
             (same-report? (FunctionContract-blame own) (FunctionContract-span own) blame span))
        function
        (let* ([attached (FunctionContract (FunctionContract-pre-conditions contract)
                                           (FunctionContract-post-condition contract)
                                           blame
                                           span
                                           (FunctionContract-rest contract)
                                           function
                                           (FunctionContract-wrap contract))]
               [checked ((FunctionContract-wrap contract) attached span)])
          (attach-contract-struct! checked attached)
          checked))))

;; Whether a violation would be reported at the same place, blaming the same
;; parties. A function that already checks a contract that way is not
;; wrapped in it again: a function handed back and forth would get a layer
;; each time.
(define (same-report? own-blame own-span blame span)
  (and (equal? own-span span)
       (equal? (Blame-server own-blame) (Blame-server blame))
       (equal? (Blame-client own-blame) (Blame-client blame))
       (equal? (Blame-contract own-blame) (Blame-contract blame))))

(define (make/c contract name)
  (cond
    [(FlatContract? contract) contract]
    [(WrappingContract? contract) contract]
    [(FunctionContract? contract) contract]
    [(DependentContract? contract) contract]
    [else (FlatContract contract name)]))

(define-syntax ->/c
  (syntax-rules ()
    [(->/c) (syntax-error "->/c: expected the contract of the result")]
    [(->/c r ...)
     (#%with-summary (make-function/c (make/c r 'r) ...)
                     (#%function-contract-summary #%with-summary r ...))]))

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

;; The first of `names` that is there twice, or #f. `_` names nothing.
(define (repeated-name names)
  (cond
    [(null? names) #f]
    [(and (not (equal? (car names) '_)) (member (car names) (cdr names))) (car names)]
    [else (repeated-name (cdr names))]))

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
                  (error! "->i:"
                          (if (equal? (DependentPart-name part) '#%condition)
                              "a condition"
                              (DependentPart-name part))
                          "depends on"
                          dependency
                          "which it cannot")))
            (DependentPart-dependencies part))
       (DependentPart-keyword part)
       (DependentPart-optional? part))
      part))


;; Orders the positions of `parts` so that each comes after the ones it
;; depends on. `waiting` pairs a position with its part.
(define (dependent-checking-order waiting checked)
  (if (null? waiting)
      (reverse checked)
      (let ([ready (filter (lambda (entry)
                             (all-pass? (lambda (position) (member position checked))
                                        (or (DependentPart-positions (cdr entry)) '())))
                           waiting)])
        (when (null? ready)
          (error! "->i: these arguments depend on each other:"
                  (map (lambda (entry) (DependentPart-name (cdr entry))) waiting)))
        (dependent-checking-order
         (filter (lambda (entry) (not (member (car entry) (map car ready)))) waiting)
         (append (reverse (map car ready)) checked)))))

;; The keyword of an argument given by keyword, paired with what a call
;; passes to give it. It is called with both.
(define (#%keyword-argument . keyword-and-passed)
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
  (define repeated
    (repeated-name (append names
                           (if result
                               (list (DependentPart-name result))
                               '()))))
  ;; The result is kept after the arguments and the list of extra ones
  (define result-names
    (append (map DependentPart-name arguments)
            (list (and rest (DependentPart-name rest)) (and result (DependentPart-name result)))))
  (define placed (map (lambda (part) (dependent-part-with-positions part names)) with-rest))
  (when repeated
    (error! "->i: more than one part is named" repeated))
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
                     void
                     #f
                     #f))

;; Whether `part` is a contract for one value given by position, that
;; depends on no other
(define (independent-part? part)
  (not (or (DependentPart-dependencies part) (DependentPart-keyword part) (DependentPart-optional? part))))

;; The contracts of an `->i` contract that says only what each value is: a
;; list of the ones for its arguments, the one for the list of extra
;; arguments or #f, and the one for the result or #f for `any`. The result
;; is #f for a contract that says more: one with a part that depends on
;; another, is given by keyword or can be left out, or with a condition.
(define (#%independent-parts contract)
  (define arguments (DependentContract-arguments contract))
  (define rest (DependentContract-rest contract))
  (define range (DependentContract-range contract))
  (and (not (DependentContract-pre contract))
       (not (DependentContract-post contract))
       (all-pass? independent-part? arguments)
       (or (not rest) (independent-part? rest))
       (or (not range) (independent-part? range))
       (list (map DependentPart-contract arguments)
             (and rest (DependentPart-contract rest))
             (and range (DependentPart-contract range)))))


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
      (checked-against contract value blame span)))

(define (dependent-arity-error contract given span)
  (define slots (DependentContract-slots contract))
  (define required (length (ArgumentSlots-required slots)))
  (raise-at
   span
   'arity-mismatch
   (to-string "function expected"
              (cond
                [(DependentContract-rest contract) (to-string "at least" required)]
                [(null? (ArgumentSlots-optional slots)) required]
                [else (to-string required "to" (+ required (length (ArgumentSlots-optional slots))))])
              "arguments, found"
              given)))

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

  ;; A keyword the function does not take, or one given twice, is refused
  ;; the way the function itself would refuse it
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
                  (raise-at span
                            'contract-violation
                            (to-string "contract violation: the argument"
                                       (car (DependentPart-keyword part))
                                       "is missing, blaming"
                                       (Blame-client blame))))))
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
                                               (+ (length (ArgumentSlots-required slots))
                                                  (length (ArgumentSlots-optional slots)))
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
    (raise-at span
              'contract-violation
              (to-string "contract violation: the #:pre condition of"
                         (contract->string contract)
                         "is false, blaming"
                         (Blame-client blame))))

  (let ([passed (append (supplied-values checked (ArgumentSlots-required slots))
                        (supplied-values checked (ArgumentSlots-optional slots))
                        (if rest
                            (vector-ref checked count)
                            '())
                        (supplied-keywords checked parts keywords))])
    ;; With nothing asked of the result, the function is called in tail position
    (if (or (DependentContract-range contract) (DependentContract-post contract))
        (checked-dependent-result contract blame (apply function passed) seen span)
        (apply function passed))))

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
      (raise-at span
                'contract-violation
                (to-string "contract violation: the #:post condition of"
                           (contract->string contract)
                           "is false, blaming"
                           (Blame-server blame)))))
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
       (all-pass? flat-or-dependent? (if (DependentContract-range contract)
                                   (cons (DependentContract-range contract) parts)
                                   parts))))

;; Whether the contract of `part` is a flat one, or is made from other values
(define (flat-or-dependent? part)
  (or (DependentPart-positions part) (FlatContract? (DependentPart-contract part))))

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

;; `call`, the call of the function, with its result checked. With nothing
;; asked of the result, it is a call in tail position.
(define-syntax direct-dependent-result
  (syntax-rules ()
    [(_ contract blame count result-depends? result? post? span call a b c)
     (if (or result? post?)
         (let ([output call])
           (if (and (or (not result?) (direct-passes? result-depends? result? output a b c))
                    (or (not post?) (post? a b c output)))
               output
               (checked-dependent-result contract
                                         blame
                                         output
                                         (direct-arguments-seen count a b c)
                                         span)))
         call)]))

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
           (apply-dependent-contract contract blame function '() span)))]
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
             (apply-dependent-contract contract blame function (list a) span))))]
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
             (apply-dependent-contract contract blame function (list a b) span))))]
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
             (apply-dependent-contract contract blame function (list a b c) span))))]))

;; Reports that `output`, the result of a call at `site` of the function
;; `bind/c` made as `contracted` with `arguments`, breaks its `->i` contract.
;; Calls to it are inlined with the checks of a contract, so it is kept out
;; of line.
(define #%dependent-result-violation
  (#%black-box (lambda (contracted site output . arguments)
                 (let ([contract (get-contract-struct contracted)])
                   (dependent-result-reported contract (DependentContract-blame contract) output arguments site)))))

;; The same for the function argument at `position` of a call at `site` of
;; `contracted`, when that argument's contract is an `->i` one.
(define #%function-argument-dependent-result-violation
  (#%black-box (lambda (contracted site position output . arguments)
                 (let ([found (function-argument-contract contracted site position)])
                   (dependent-result-reported (car found) (cdr found) output arguments site)))))

(define (dependent-result-reported contract blame output arguments site)
  (let ([seen (make-vector (+ (length arguments) 2) the-unsupplied-arg)])
    (place-optional! seen (range 0 (length arguments)) arguments)
    (checked-dependent-result contract blame output seen (site-span site))))

(define (dependent-checked-function contract function blame span)
  (let ([own (get-contract-struct function)])
    (if (and (DependentContract? own)
             (eq? (DependentContract-slots own) (DependentContract-slots contract))
             (same-report? (DependentContract-blame own) (DependentContract-span own) blame span))
        function
        (let* ([attached (DependentContract (DependentContract-arguments contract)
                                            (DependentContract-rest contract)
                                            (DependentContract-pre contract)
                                            (DependentContract-range contract)
                                            (DependentContract-post contract)
                                            (DependentContract-order contract)
                                            (DependentContract-slots contract)
                                            blame
                                            function
                                            span)]
               [checked-function
                (if (direct-dependent-contract? attached)
                    (direct-dependent-function attached function blame span)
                    (lambda args (apply-dependent-contract attached blame function args span)))])
          (attach-contract-struct! checked-function attached)
          checked-function))))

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
     (dependent-parts optional? (part ... (dependent-part optional? no-keyword (name . contract))) (more ...))]
    [(_ optional? (part ...) (keyword argument more ...))
     (dependent-parts optional?
                      (part ... (dependent-part optional? (#%keyword-argument 'keyword keyword) argument))
                      (more ...))]))

(define-syntax dependent-range
  (syntax-rules (any)
    [(_ any) #f]
    [(_ range) (dependent-part required-part no-keyword range)]))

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
    [(_ part ...)
     (#%with-summary (#%dependent-contract part ...)
                     (#%dependent-contract-summary #%with-summary part ...))]))

(define-syntax #%dependent-contract
  (syntax-rules ()
    [(_ (required ...) #:rest rest after ...)
     (dependent-contract-after-arguments (dependent-parts required-part () (required ...))
                                         (dependent-part required-part no-keyword rest)
                                         after ...)]
    [(_ (required ...) #:pre dependencies pre after ...)
     (dependent-contract-after-arguments (dependent-parts required-part () (required ...))
                                         #f
                                         #:pre
                                         dependencies
                                         pre
                                         after ...)]
    [(_ (required ...) range)
     (dependent-contract-after-arguments (dependent-parts required-part () (required ...)) #f range)]
    [(_ (required ...) range #:post dependencies post)
     (dependent-contract-after-arguments (dependent-parts required-part () (required ...))
                                         #f
                                         range
                                         #:post
                                         dependencies
                                         post)]
    [(_ (required ...) (optional ...) #:rest rest after ...)
     (dependent-contract-after-arguments (append (dependent-parts required-part () (required ...))
                                                 (dependent-parts optional-part () (optional ...)))
                                         (dependent-part required-part no-keyword rest)
                                         after ...)]
    [(_ (required ...) (optional ...) after ...)
     (dependent-contract-after-arguments (append (dependent-parts required-part () (required ...))
                                                 (dependent-parts optional-part () (optional ...)))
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
       (set! name (bind/c contract name 'name (#%contract-location contract)))
       void)]
    [(define/contract (name args ...)
       contract
       body ...)
     (begin
       (define name
         (lambda (args ...)
           body ...))
       (set! name (bind/c contract name 'name (#%contract-location contract)))
       void)
     ;  (define name (bind/c contract (lambda (args ...) body ...) 'name))
     ]
    [(define/contract name
       contract
       expr)
     (define name ((bind/c (make-function/c (make/c contract 'contract)) (lambda () expr) 'name)))]))

(provide (for-syntax contract/out/test))

(define-syntax contract/out/test
  (syntax-rules ()
    [(contract/out/test name contract)
     (%require-ident-spec name (bind/c contract name 'name (#%contract-location contract)))]))

;; The parts a combinator made a contract from, kept with the predicate that
;; checks it so the contract can be read back as a type.
(struct CombinedPredicate (kind parts check) #:prop:procedure 2)

(provide contract?
         listof
         vectorof
         cons/c
         hashof
         hash/c
         struct/c
         non-empty-listof
         </c
         >/c
         <=/c
         >=/c
         any/c
         and/c
         or/c
         custom/c)

;; Whether `part`, what a combinator was given, is a contract that wraps
;; what it checks
(define (wrapping-part? part)
  (or (FunctionContract? part) (DependentContract? part) (WrappingContract? part)))

(define (any-wrapping-part? parts)
  (and (pair? parts) (or (wrapping-part? (car parts)) (any-wrapping-part? (cdr parts)))))

;; What says whether a value could pass `part`. For the contract of a
;; function, that is whether the value is one.
(define (part-test part)
  (cond
    [(or (FunctionContract? part) (DependentContract? part)) procedure?]
    [(WrappingContract? part) (WrappingContract-test part)]
    [(FlatContract? part) (FlatContract-predicate part)]
    [else part]))

;; `value`, which could pass `part`, with the functions in it checked by `bind`
(define (part-wrapped part value bind)
  (cond
    [(or (FunctionContract? part) (DependentContract? part)) (bind part value)]
    [(WrappingContract? part) ((WrappingContract-wrap part) value bind)]
    [else value]))

;; The contract a combinator of `kind` makes from `parts`. `test` says
;; whether a value could pass. `wrap` is what `WrappingContract-wrap` is
;; when a part is the contract of a function.
(define (combined-contract kind parts name test wrap)
  (if (any-wrapping-part? parts)
      (WrappingContract name test wrap)
      (make/c (CombinedPredicate kind parts test) name)))

;; Raises when a part of a combinator that can't hand on a changed value is
;; the contract of a function
(define (tests-only! kind parts)
  (when (any-wrapping-part? parts)
    (error (to-string kind)
           "can't check the contract of a function, since it would have to change the value it is given:"
           (map contract-or-procedure-name parts))))

;; Whether `value` is a list whose elements all pass `pred`. The compiler
;; writes the check of a `listof` contract as a call of this.
(define (#%list-of? pred value)
  (and (list? value) (all-pass? pred value)))

(define (wrapped-elements pred)
  (lambda (lst bind) (map (lambda (element) (part-wrapped pred element bind)) lst)))

(define (listof pred)
  (define element? (part-test pred))
  (combined-contract 'listof
                     (list pred)
                     (list 'listof (contract-or-procedure-name pred))
                     (lambda (lst) (#%list-of? element? lst))
                     (wrapped-elements pred)))

;; Whether `value` is a vector whose elements all pass `pred`. The compiler
;; writes the check of a `vectorof` contract as a call of this.
(define (#%vector-of? pred value)
  (and (vector? value) (elements-pass? pred value 0 (vector-length value))))

;;@doc
;; A contract for a vector whose elements all pass `pred`.
;;
;; # Examples
;;
;; ```scheme
;; ((vectorof int?) (vector 1 2 3)) ;; => #true
;; ((vectorof int?) (vector 1 "two")) ;; => #false
;; ```
(define (vectorof pred)
  (define element? (part-test pred))
  (tests-only! 'vectorof (list pred))
  (make/c (CombinedPredicate 'vectorof (list pred) (lambda (vec) (#%vector-of? element? vec)))
          (list 'vectorof (contract-or-procedure-name pred))))

(define (elements-pass? pred vec index end)
  (or (= index end) (and (pred (vector-ref vec index)) (elements-pass? pred vec (+ index 1) end))))

;;@doc
;; A contract for the values `predicate` accepts, the predicate of a struct,
;; whose fields pass `field-preds` in order. There has to be one for each
;; field.
;;
;; # Examples
;;
;; ```scheme
;; (struct point (x y))
;; (define point/c (struct/c point? number? number?))
;; (point/c (point 1 2)) ;; => #true
;; (point/c (point 1 "two")) ;; => #false
;; ```
(define (struct/c predicate . field-preds)
  (define count (length field-preds))
  (define name (contract-or-procedure-name predicate))
  (define field-tests (map part-test field-preds))
  (tests-only! 'struct/c field-preds)
  (make/c (CombinedPredicate
           'struct/c
           (cons predicate field-preds)
           ;; The fields are counted each time: `predicate` can accept
           ;; structs of more than one type
           (lambda (value)
             (and (predicate value) (each-passes? field-tests (counted-fields value count name)))))
          (cons 'struct/c
                (cons (contract-or-procedure-name predicate)
                      (map contract-or-procedure-name field-preds)))))

;; The `count` fields of `value`, which the predicate called `name` accepts.
;; Raises when it is not a struct with that many.
(define (counted-fields value count name)
  (with-handler (lambda (_)
                  (error "struct/c:" name "is not the predicate of a struct with" count "fields"))
                (#%struct-fields value count)))

;; Whether the fields of `value` pass `test`, a function of them all. The
;; compiler writes the check of a `struct/c` contract as a call of this.
(define (#%struct-fields-pass? test value count name)
  (apply test (counted-fields value count name)))

(define (each-passes? preds values)
  (or (null? preds) (and ((car preds) (car values)) (each-passes? (cdr preds) (cdr values)))))

(define (cons/c car-pred cdr-pred)
  (define car? (part-test car-pred))
  (define cdr? (part-test cdr-pred))
  (combined-contract
   'cons/c
   (list car-pred cdr-pred)
   (list 'cons/c (contract-or-procedure-name car-pred) (contract-or-procedure-name cdr-pred))
   (λ (pair) (and (pair? pair) (car? (car pair)) (cdr? (cdr pair))))
   (lambda (pair bind)
     (cons (part-wrapped car-pred (car pair) bind) (part-wrapped cdr-pred (cdr pair) bind)))))

;; Whether `value` is a hash whose keys all pass `key-pred` and whose
;; values all pass `value-pred`. The compiler writes the check of a `hashof`
;; contract as a call of this.
(define (#%hash-of? key-pred value-pred value)
  (and (hash? value)
       (#%list-of? key-pred (hash-keys->list value))
       (#%list-of? value-pred (hash-values->list value))))

;; `hashmap` with its keys and values as `key-pred` and `value-pred` hand them on
(define (wrapped-entries key-pred value-pred hashmap bind)
  (define (with-entries keys wrapped)
    (if (null? keys)
        wrapped
        (with-entries (cdr keys)
                      (hash-insert wrapped
                                   (part-wrapped key-pred (car keys) bind)
                                   (part-wrapped value-pred (hash-ref hashmap (car keys)) bind)))))
  (with-entries (hash-keys->list hashmap) (hash)))

(define (hashof key-pred value-pred)
  (define key? (part-test key-pred))
  (define value? (part-test value-pred))
  (combined-contract
   'hashof
   (list key-pred value-pred)
   (list 'hashof (contract-or-procedure-name key-pred) (contract-or-procedure-name value-pred))
   (lambda (hashmap) (#%hash-of? key? value? hashmap))
   (lambda (hashmap bind) (wrapped-entries key-pred value-pred hashmap bind))))

;;@doc
;; `hashof`, by the name Racket has for it.
(define hash/c hashof)

(define (contract-or-procedure-name x)
  (cond
    [(FlatContract? x) (FlatContract-name x)]
    [(WrappingContract? x) (WrappingContract-name x)]
    [(FunctionContract? x) (function-contract->datum x)]
    [(DependentContract? x) (dependent-contract->datum x)]
    [else
     (let ([lookup (function-name x)])
       (if (string? lookup)
           (string->symbol lookup)
           '#<function>))]))

;; Like listof, however requires that the list is non empty as well
(define (non-empty-listof pred)
  (define element? (part-test pred))
  (combined-contract 'non-empty-listof
                     (list pred)
                     (list 'non-empty-listof (contract-or-procedure-name pred))
                     (lambda (lst) (and (pair? lst) (#%list-of? element? lst)))
                     (wrapped-elements pred)))

;; Contracts for <, >, <= and >=. A value that is not a real number is refused.
(define (</c n)
  (make/c (fn (x) (and (real? x) (< x n))) (list '</c n)))

(define (>/c n)
  (make/c (fn (x) (and (real? x) (> x n))) (list '>/c n)))

(define (<=/c n)
  (make/c (fn (x) (and (real? x) (<= x n))) (list '<=/c n)))

(define (>=/c n)
  (make/c (fn (x) (and (real? x) (>= x n))) (list '>=/c n)))

;; Satisfies any single value
(define any/c (make/c (fn (_) #t) 'any/c))

;; A contract for the values that pass both `x` and `y`
(define (and/c x y)
  (define x? (part-test x))
  (define y? (part-test y))
  (combined-contract 'and/c
                     (list x y)
                     (list 'and/c (contract-or-procedure-name x) (contract-or-procedure-name y))
                     (lambda (z) (and (x? z) (y? z)))
                     (lambda (z bind) (part-wrapped y (part-wrapped x z bind) bind))))

;; A contract for the values that pass `x` or `y`. A value that passes one
;; that is a test is handed on as it is.
(define (or/c x y)
  (define x? (part-test x))
  (define y? (part-test y))
  (combined-contract 'or/c
                     (list x y)
                     (list 'or/c (contract-or-procedure-name x) (contract-or-procedure-name y))
                     (lambda (z) (or (x? z) (y? z)))
                     (lambda (z bind)
                       (cond
                         [(and (not (wrapping-part? x)) (x? z)) z]
                         [(and (not (wrapping-part? y)) (y? z)) z]
                         [(x? z) (part-wrapped x z bind)]
                         [else (part-wrapped y z bind)]))))

;;@doc
;; A contract for the values of the host type named `name`, the name its values
;; report, like `"app::Counter"`.
(define (custom/c name)
  (make/c (CombinedPredicate 'custom
                             (list name)
                             (lambda (value) (equal? (#%custom-type-name value) name)))
          (list 'custom/c name)))

(define combinators
  (hashset listof
           non-empty-listof
           vectorof
           struct/c
           cons/c
           hashof
           </c
           >/c
           <=/c
           >=/c
           and/c
           or/c
           custom/c))

(define (contract? predicate-or-contract)
  (cond
    [(FlatContract? predicate-or-contract) #t]
    [(WrappingContract? predicate-or-contract) #t]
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
