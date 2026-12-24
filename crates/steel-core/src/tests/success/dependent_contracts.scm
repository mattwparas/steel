(define (assert-equal! expected actual)
  (unless (equal? expected actual)
    (error "Expected value" expected "but got" actual)))

;; What the error from `thunk` says, or #f when it returns
(define (violation thunk)
  (with-handler (lambda (e) (error-object-message e))
                (begin
                  (thunk)
                  #f)))

;; The kind of the error from `thunk`, or #f when it returns
(define (kind-of thunk)
  (with-handler (lambda (e) (error-object-kind e))
                (begin
                  (thunk)
                  #f)))

;; A call with the wrong number of arguments is refused. Whether the
;; contract or the function under it does that, and so what the error says,
;; depends on how the contract was compiled. What the contract itself
;; reports is tested with `placed` below.
(define (assert-refused! thunk)
  (unless (kind-of thunk)
    (error "Expected the call to be refused")))

(define (assert-violation! expected thunk)
  (let ([message (violation thunk)])
    (unless (and message (string-contains? message expected))
      (error "Expected a violation mentioning" expected "but got" message))))

;; The contract on an argument can use the arguments before it
(define/contract (vector-at v i)
  (->i ([v vector?] [i (v) (and/c int? (</c (vector-length v)))]) [result any/c])
  (vector-ref v i))

(assert-equal! 'c (vector-at (vector 'a 'b 'c) 2))
(assert-violation! "argument 2 is" (lambda () (vector-at (vector 'a 'b 'c) 3)))
(assert-violation! "blaming the caller of vector-at" (lambda () (vector-at (vector 'a 'b 'c) 3)))
(assert-violation! "argument 1 is" (lambda () (vector-at '(a b c) 0)))
(assert-refused! (lambda () (vector-at (vector 'a))))

;; And the ones after it
(define/contract (below limit-first? x limit)
  (->i ([limit-first? boolean?] [x (limit) (</c limit)] [limit number?]) [result boolean?])
  limit-first?)

(assert-equal! #t (below #t 1 2))
(assert-violation! "argument 2 is" (lambda () (below #t 2 2)))
(assert-violation! "argument 3 is" (lambda () (below #t 2 "two")))

;; The contract on the result can use the arguments
(define/contract (clamp low high x)
  (->i ([low number?] [high number?] [x number?])
       #:pre (low high)
       (<= low high)
       [result (low high) (and/c (>=/c low) (<=/c high))])
  (if (equal? x 'broken)
      (+ high 1)
      (min high (max low x))))

(assert-equal! 10 (clamp 0 10 50))
(assert-equal! 5 (clamp 0 10 5))
(assert-violation! "#:pre condition" (lambda () (clamp 10 0 5)))

(define/contract (wrong-clamp low high x)
  (->i ([low number?] [high number?] [x number?]) [result (low high) (and/c (>=/c low) (<=/c high))])
  (+ high 1))

(assert-violation! "the result is" (lambda () (wrong-clamp 0 10 5)))
(assert-violation! "blaming wrong-clamp" (lambda () (wrong-clamp 0 10 5)))

;; `#:post` sees the result, and `any` leaves the result unchecked
(define/contract (grow x by)
  (->i ([x number?] [by number?]) [result number?] #:post (x result) (> result x))
  (+ x by))

(assert-equal! 3 (grow 1 2))
(assert-violation! "#:post condition" (lambda () (grow 1 -2)))

(define/contract (anything x)
  (->i ([x int?]) any)
  (list x 'unchecked))

(assert-equal! '(1 unchecked) (anything 1))
(assert-violation! "argument 1 is" (lambda () (anything "one")))

;; Extra arguments are checked as a list
(define/contract (sum-of-at-least n . xs)
  (->i ([n int?]) #:rest [xs (n) (lambda (given) (>= (length given) n))] [result (xs) (>=/c (length xs))])
  (apply + xs))

(assert-equal! 6 (sum-of-at-least 2 1 2 3))
(assert-equal! 0 (sum-of-at-least 0))
(assert-violation! "argument 2 is" (lambda () (sum-of-at-least 4 1 2 3)))
(assert-refused! (lambda () (sum-of-at-least)))

;; A contract that depends on nothing is made once, and one that depends on
;; an argument is made again for each call
(define made-once 0)
(define made-per-call 0)
(define/contract (counted x y z)
  (->i ([x (begin
             (set! made-once (+ made-once 1))
             int?)]
        [y (x)
           (begin
             (set! made-per-call (+ made-per-call 1))
             int?)]
        [z ()
           (begin
             (set! made-per-call (+ made-per-call 1))
             int?)])
       any)
  (+ x y z))

(assert-equal! 6 (counted 1 2 3))
(assert-equal! 6 (counted 3 2 1))
(assert-equal! 1 made-once)
(assert-equal! 4 made-per-call)

;; A function argument is wrapped in its contract before the others see it
(define/contract (call-on f x)
  (->i ([f (->/c int? int?)] [x (f) (lambda (x) (even? (f x)))]) [result even?])
  (f x))

(assert-equal! 4 (call-on (lambda (x) (* 2 x)) 2))
(assert-violation! "argument 2 is" (lambda () (call-on (lambda (x) (+ 1 x)) 2)))
(assert-violation! "the result is" (lambda () (call-on (lambda (x) "two") 2)))

;; A dependent contract works as a part of another contract
(define/contract (checked-ref)
  (->/c (->i ([v vector?] [i (v) (</c (vector-length v))]) any))
  vector-ref)

(assert-equal! 'b ((checked-ref) (vector 'a 'b) 1))
(assert-violation! "argument 2 is" (lambda () ((checked-ref) (vector 'a 'b) 2)))

(define/contract (apply-at at v i)
  (->i ([at (->i ([v vector?] [i (v) (</c (vector-length v))]) any)] [v vector?] [i int?]) any)
  (at v i))

(assert-equal! 'a (apply-at vector-ref (vector 'a 'b) 0))
(assert-violation! "argument 2 is" (lambda () (apply-at vector-ref (vector 'a 'b) 2)))

(define/contract (make-ref v)
  (->i ([v vector?]) [result (v) (->/c (</c (vector-length v)) any/c)])
  (lambda (i) (vector-ref v i)))

(assert-equal! 'b ((make-ref (vector 'a 'b)) 1))
(assert-violation! "argument 1 is" (lambda () ((make-ref (vector 'a 'b)) 2)))

;; A function with no arguments, and a contract on an argument that turns out
;; to be a function contract
(define/contract (always-one)
  (->i () [result int?])
  1)

(assert-equal! 1 (always-one))

(define/contract (call-below n f)
  (->i ([n int?] [f (n) (->/c (</c n) any/c)]) #:pre (n) (> n 0) any)
  (list (f (- n 1)) (with-handler (lambda (e) 'refused) (f n))))

(assert-equal! '(4 refused) (call-below 5 (lambda (x) x)))
(assert-violation! "#:pre condition" (lambda () (call-below 0 (lambda (x) x))))

;; Optional arguments. One that is left out is not checked, the function
;; uses its own default, and contracts that depend on it can tell.
(define/contract (pad s [width 5] [fill #\space])
  (->i ([s string?])
       ([width (s) (>=/c (string-length s))]
        [fill (width)
              (if (unsupplied-arg? width)
                  (lambda (_) #f)
                  char?)])
       [result (s width) list?])
  (list s width fill))

(assert-equal! '("ab" 5 #\space) (pad "ab"))
(assert-equal! '("ab" 7 #\space) (pad "ab" 7))
(assert-equal! '("ab" 7 #\x) (pad "ab" 7 #\x))
(assert-violation! "argument 2 is" (lambda () (pad "ab" 1)))
(assert-violation! "argument 3 is" (lambda () (pad "ab" 7 "x")))
(assert-refused! (lambda () (pad "ab" 7 #\x 9)))
(assert-refused! (lambda () (pad)))

;; Arguments given by keyword, required and optional
(define/contract (clamp-to x #:low low #:high [high 100])
  (->i ([x number?] #:low [low number?]) (#:high [high (low) (>=/c low)]) [result (low) (>=/c low)])
  (min high (max low x)))

(assert-equal! 10 (clamp-to 5 #:low 10))
(assert-equal! 100 (clamp-to 500 #:low 10))
(assert-equal! 20 (clamp-to 500 #:high 20 #:low 10))
(assert-equal! 20 (clamp-to #:low 10 500 #:high 20))
(assert-violation! "argument #:high is" (lambda () (clamp-to 500 #:high 2 #:low 10)))
(assert-violation! "argument #:low is" (lambda () (clamp-to 500 #:low "ten")))
;; A call without a required keyword breaks the contract
(assert-violation! "the argument #:low is missing" (lambda () (clamp-to 500)))
(assert-equal! 'contract-violation (kind-of (lambda () (clamp-to 500))))
(assert-violation! "does not expect an argument with given keyword: #:other"
                   (lambda () (clamp-to 500 #:low 1 #:other 3)))
(assert-refused! (lambda () (clamp-to 500 600 #:low 1)))

;; The function under these takes anything, so it is the contract that
;; refuses a call
(define keyed-only (bind/c (->i ([x number?] #:low [low number?]) any) (lambda arguments arguments) 'keyed-only))
(assert-equal! '(500 1) (list (car (keyed-only 500 #:low 1)) (caddr (keyed-only 500 #:low 1))))
(assert-violation! "does not expect an argument with given keyword: #:other"
                   (lambda () (keyed-only 500 #:low 1 #:other 3)))
(assert-violation! "function expected 1 arguments, found 2" (lambda () (keyed-only 500 600 #:low 1)))
(assert-equal! 'arity-mismatch (kind-of (lambda () (keyed-only 500 600 #:low 1))))
(assert-violation! "the argument #:low is missing" (lambda () (keyed-only 500)))

(define with-more
  (bind/c (->i ([a int?] [b int?]) #:rest [more (listof int?)] any) (lambda arguments arguments) 'with-more))
(assert-equal! '(1 2 3) (with-more 1 2 3))
(assert-violation! "function expected at least 2 arguments, found 1" (lambda () (with-more 1)))
(assert-equal! 'arity-mismatch (kind-of (lambda () (with-more 1))))

(define/contract (tagged #:tag tag . items)
  (->i (#:tag [tag symbol?]) #:rest [items (tag) (listof int?)] [result (items) (lambda (l) (= (length l) (+ 1 (length items))))])
  (cons tag items))

(assert-equal! '(t 1 2) (tagged 1 #:tag 't 2))
(assert-violation! "argument 1 is" (lambda () (tagged 1 "two" #:tag 't)))

;; Who is blamed. The caller for an argument, the function for its result.
(assert-violation! "blaming the caller of clamp-to" (lambda () (clamp-to "x" #:low 1)))

;; The contract, when it is the one that calls an argument wrongly
(define/contract (misusing-contract f x)
  (->i ([f (->/c int? int?)]
        [x (f)
           (begin
             (f "not an int")
             int?)])
       any)
  (f x))

(assert-violation! "blaming the contract on misusing-contract"
                   (lambda () (misusing-contract (lambda (x) x) 1)))

;; The caller, when the function it passed returns the wrong thing
(define/contract (trusting f x)
  (->i ([f (->/c int? int?)] [x int?]) any)
  (f x))

(assert-violation! "blaming the caller of trusting" (lambda () (trusting (lambda (x) "one") 1)))

;; And the function, when it calls an argument wrongly
(define/contract (misusing-function f x)
  (->i ([f (->/c int? int?)] [x int?]) any)
  (f "not an int"))

(define misuse (violation (lambda () (misusing-function (lambda (x) x) 1))))
(assert-equal! #t (string-contains? misuse "blaming misusing-function"))
(assert-equal! #f (string-contains? misuse "the caller of"))

;; The same holds for functions under `->/c`
(define/contract (plain-trusting f)
  (->/c (->/c int? int?) any/c)
  (f 1))

(assert-violation! "blaming the caller of plain-trusting" (lambda () (plain-trusting (lambda (x) "one"))))

;; Contracts that cannot be checked in any order, or that name something
;; that is not an argument, are refused when they are made
(assert-violation! "depend on each other" (lambda () (->i ([a (b) int?] [b (a) int?]) any)))
(assert-violation! "depend on each other" (lambda () (->i ([a (a) int?]) any)))
(assert-violation! "depends on" (lambda () (->i ([a (c) int?] [b int?]) any)))
(assert-violation! "depends on" (lambda () (->i ([a (result) int?]) [result int?])))

;; The contract can be read back, and has no signature
(assert-equal! #t (DependentContract? (get-contract-struct vector-at)))
(assert-equal! #t (contract? (->i ([x int?]) any)))
(assert-equal!
 "(->i ((low number?) (high number?) (x number?)) #:pre (low high) (<= low high) (result (low high) (and/c (>=/c low) (<=/c high))))"
 (contract->string (get-contract-struct clamp)))
(assert-equal! "(->i ((n int?)) #:rest (xs () list?) any #:post (n) (> n 0))"
               (contract->string (->i ([n int?]) #:rest [xs () list?] any #:post (n) (> n 0))))
(assert-equal!
 "(->i ((x number?) #:low (low number?)) (#:high (high (low) (>=/c low))) (result (low) (>=/c low)))"
 (contract->string (get-contract-struct clamp-to)))

;; Contracts for what a value holds
(struct span-of (start end))
(struct labelled (name value) #:mutable)

(define/contract (width s)
  (->/c (struct/c span-of? int? int?) int?)
  (- (span-of-end s) (span-of-start s)))

(assert-equal! 3 (width (span-of 1 4)))
(assert-violation! "(struct/c span-of int? int?)" (lambda () (width (span-of 1 "four"))))
(assert-violation! "argument 1 is" (lambda () (width (labelled 1 4))))
(assert-equal! #t ((struct/c labelled? symbol? any/c) (labelled 'a 1)))
(assert-equal! #f ((struct/c labelled? symbol? any/c) (labelled "a" 1)))

(define/contract (total-of v)
  (->/c (vectorof int?) int?)
  (apply + (vector->list v)))

(assert-equal! 6 (total-of (vector 1 2 3)))
(assert-equal! 0 (total-of (vector)))
(assert-equal! 3 (total-of (immutable-vector 1 2)))
(assert-violation! "(vectorof int?)" (lambda () (total-of (vector 1 "two"))))
(assert-violation! "(vectorof int?)" (lambda () (total-of (list 1 2))))

(assert-equal! #t ((hash/c symbol? int?) (hash 'a 1)))
(assert-equal! #f ((hash/c symbol? int?) (hash 'a "one")))
(assert-equal! #t ((cons/c int? string?) (cons 1 "one")))
(assert-equal! "(-> (vectorof (struct/c span-of int? int?)) any/c)"
               (contract->string (->/c (vectorof (struct/c span-of? int? int?)) any/c)))

;; What the contract itself reports for a call it can't place. The function
;; under it takes anything, so nothing here comes from the function.
(define placed
  (bind/c (->i ([s string?]) ([width int?]) any) (lambda arguments arguments) 'placed))
(assert-equal! '("ab" 7) (placed "ab" 7))
(assert-violation! "function expected 1 to 2 arguments, found 0" (lambda () (placed)))
(assert-violation! "function expected 1 to 2 arguments, found 3" (lambda () (placed "ab" 7 8)))
(assert-equal! 'arity-mismatch (kind-of (lambda () (placed))))

(define needs-low
  (bind/c (->i ([x int?] #:low [low int?]) any) (lambda arguments arguments) 'needs-low))
(assert-violation! "the argument #:low is missing, blaming the caller of needs-low"
                   (lambda () (needs-low 1)))
(assert-equal! 'contract-violation (kind-of (lambda () (needs-low 1))))

(define four
  (bind/c (->/c int? int? int? int? int?) (lambda arguments 1) 'four))
(assert-violation! "function expected 4 arguments, found 1" (lambda () (four 1)))
(assert-equal! 'arity-mismatch (kind-of (lambda () (four 1))))

;; A value that is not a function is refused where a function is asked for,
;; before anything calls it
(define/contract (maybe-call f x)
  (->/c (->/c int? int?) int? int?)
  (if (> x 0) (f x) 0))
(assert-violation! "argument 1 is 5, which is not a function" (lambda () (maybe-call 5 0)))
(assert-equal! 'contract-violation (kind-of (lambda () (maybe-call 5 0))))

(define/contract (make-wrong)
  (->/c (->/c int? int?))
  7)
(assert-violation! "the result is 7, which is not a function" (lambda () (make-wrong)))

;; A function argument that takes a function: each side is blamed for its part
(define/contract (hands-on h)
  (->/c (->/c (->/c int? int?) int?) int?)
  (h (lambda (x) "not an int")))
(assert-violation! "blaming hands-on" (lambda () (hands-on (lambda (g) (g 1)))))
(assert-violation! "blaming the caller of hands-on" (lambda () (hands-on (lambda (g) (g "x")))))

;; A contract part that is not a contract is refused when the contract is made
(assert-violation! "Unexpected value found in a function contract"
                   (lambda () (make-function/c 5 (make/c int? 'int?))))

;; `struct/c` given the wrong number of contracts says so
(assert-violation! "struct/c: span-of is not the predicate of a struct with 1 fields"
                   (lambda () ((struct/c span-of? int?) (span-of 1 2))))

;; A vector of any kind
(assert-equal! #t ((vectorof int?) (immutable-vector 1 2)))

;; `define/contract` of a value checks the value
(define/contract checked-answer int? 42)
(assert-equal! 42 checked-answer)
(assert-violation! "the result is \"no\", which int? refuses"
                   (lambda ()
                     (let ()
                       (define/contract wrong-answer int? "no")
                       wrong-answer)))

;; A comparison contract refuses what is not a number
(define below-five (bind/c (->/c (</c 5) any/c) (lambda (x) x) 'below-five))
(assert-equal! 4 (below-five 4))
(assert-violation! "argument 1 is \"five\", which (</c 5) refuses" (lambda () (below-five "five")))
(assert-equal! 'contract-violation (kind-of (lambda () (below-five "five"))))
(assert-equal! #f ((>=/c 1) "s"))
(assert-equal! #f ((<=/c 1) 'a))
(assert-equal! #f ((>/c 1) (list 2)))

;; A function that already checks a contract, for a call at the same place,
;; is not wrapped in it again. The contracts are held in variables so that
;; the contract module checks them, and not code the compiler writes.
(define function-keeper (->/c (->/c int? int?) any/c))
(define keep-function (bind/c function-keeper (lambda (f) f) 'keep-function))
(define (kept-here f)
  (keep-function f))
(define kept-once (kept-here (lambda (x) x)))
(assert-equal! #t (eq? kept-once (kept-here kept-once)))
(define dependent-keeper (->/c (->i ([x int?]) [result int?]) any/c))
(define keep-dependent (bind/c dependent-keeper (lambda (f) f) 'keep-dependent))
(define (kept-dependent f)
  (keep-dependent f))
(define dependent-once (kept-dependent (lambda (x) x)))
(assert-equal! #t (eq? dependent-once (kept-dependent dependent-once)))
;; The same contract for another function still wraps it
(define keep-other (bind/c function-keeper (lambda (f) f) 'keep-other))
(assert-equal! #f (eq? kept-once (keep-other kept-once)))
(assert-violation! "blaming keep-other" (lambda () ((keep-other kept-once) "s")))

;; A combinator given the contract of a function checks the functions it finds
(define first-applied
  (bind/c (->/c (listof (->/c int? int?)) any/c any/c)
          (lambda (functions x) ((car functions) x))
          'first-applied))
(assert-equal! 2 (first-applied (list (lambda (x) (+ x 1))) 1))
(assert-violation! "argument 1 is \"s\", which int? refuses, blaming first-applied"
                   (lambda () (first-applied (list (lambda (x) x)) "s")))
(assert-violation! "the result is \"no\", which int? refuses"
                   (lambda () (first-applied (list (lambda (x) "no")) 1)))
(assert-violation! "blaming the caller of first-applied"
                   (lambda () (first-applied (list (lambda (x) "no")) 1)))
(assert-violation! "argument 1 is (5), which (listof (-> int? int?)) refuses"
                   (lambda () (first-applied (list 5) 1)))

(define made-functions
  (bind/c (->/c (non-empty-listof (->/c int? int?))) (lambda () (list (lambda (x) "no"))) 'made-functions))
(assert-violation! "blaming made-functions" (lambda () ((car (made-functions)) 1)))

;; `or/c` hands on a value that passes a part that is a test as it is
(define number-or-function (bind/c (->/c (or/c int? (->/c int? int?)) any/c) (lambda (v) v) 'number-or-function))
(assert-equal! 1 (number-or-function 1))
(assert-equal! 2 ((number-or-function (lambda (x) (+ x 1))) 1))
(assert-violation! "which (or/c int? (-> int? int?)) refuses" (lambda () (number-or-function "s")))
(assert-violation! "which int? refuses" (lambda () ((number-or-function (lambda (x) x)) "s")))

(define positive-function
  (bind/c (->/c (and/c procedure? (->/c int? int?)) any/c) (lambda (f) (f "s")) 'positive-function))
(assert-violation! "blaming positive-function" (lambda () (positive-function (lambda (x) x))))

(define named-function
  (bind/c (->/c (cons/c symbol? (->/c int? int?)) any/c) (lambda (pair) ((cdr pair) "s")) 'named-function))
(assert-violation! "blaming named-function" (lambda () (named-function (cons 'id (lambda (x) x)))))
(assert-violation! "which (cons/c symbol? (-> int? int?)) refuses" (lambda () (named-function (cons 'id 5))))

(define by-name
  (bind/c (->/c (hashof symbol? (->/c int? int?)) any/c) (lambda (table) ((hash-ref table 'id) "s")) 'by-name))
(assert-violation! "blaming by-name" (lambda () (by-name (hash 'id (lambda (x) x)))))
(assert-violation! "refuses" (lambda () (by-name (hash "id" (lambda (x) x)))))

;; Called as a test, such a contract says whether the value could pass
(assert-equal! #t ((listof (->/c int? int?)) (list car)))
(assert-equal! #f ((listof (->/c int? int?)) (list 1)))

;; A vector or a struct can't be handed on with its functions checked
(assert-violation! "vectorof can't check the contract of a function" (lambda () (vectorof (->/c int? int?))))
(assert-violation! "struct/c can't check the contract of a function"
                   (lambda () (struct/c span-of? (->/c int? int?) int?)))

;; The contract of a function inside another is written as it is anywhere
(assert-equal! "(-> (listof (->i ((x int?)) any)) any/c)"
               (contract->string (->/c (listof (->i ([x int?]) any)) any/c)))
(assert-equal! "(-> (and/c int? (-> int? int?)) any/c)"
               (contract->string (->/c (and/c int? (->/c int? int?)) any/c)))

;; The same holds where the compiler writes the checks of the contract
(define keep-written (bind/c (->/c (->/c int? int?) any/c) (lambda (f) f) 'keep-written))
(define (kept-written f)
  (keep-written f))
(define written-once (kept-written (lambda (x) x)))
(assert-equal! #t (eq? written-once (kept-written written-once)))
(assert-violation! "which int? refuses" (lambda () (written-once "s")))

;; `null?` as a contract refuses an empty vector, as a call of it does
(define only-null (bind/c (->/c null? any/c) (lambda (x) x) 'only-null))
(assert-equal! '() (only-null '()))
(assert-violation! "which null? refuses" (lambda () (only-null (vector))))
(assert-equal! (list #f #f #t) (map null? (list (vector) (immutable-vector) '())))

;; `struct/c` counts the fields of each struct its predicate accepts
(struct two-fields (a b))
(struct three-fields (a b c))
(define (two-or-three? v)
  (or (two-fields? v) (three-fields? v)))
(define two-ints (struct/c two-or-three? int? int?))
(assert-equal! #t (two-ints (two-fields 1 2)))
(assert-violation! "struct/c:" (lambda () (two-ints (three-fields 1 2 3))))

;; The parts of an `->i` contract have names of their own
(assert-violation! "->i: more than one part is named x" (lambda () (->i ([x int?] [x string?]) any)))
(assert-violation! "->i: more than one part is named x" (lambda () (->i ([x int?]) [x string?])))
(assert-violation! "->i: a condition depends on result which it cannot"
                   (lambda () (->i ([a int?]) any #:post (a result) #t)))
