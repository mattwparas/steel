(define (assert-equal! expected actual)
  (unless (equal? expected actual)
    (error "Expected value" expected "but got" actual)))

;; What the error from `thunk` says, or #f when it returns
(define (violation thunk)
  (with-handler (lambda (e) (error-object-message e))
                (begin
                  (thunk)
                  #f)))

(define (assert-violation! expected thunk)
  (let ([message (violation thunk)])
    (unless (and message (string-contains? message expected))
      (error "Expected a violation mentioning" expected "but got" message))))

;; The contract on an argument can use the arguments before it
(define/contract (vector-at v i)
  (->i ([v vector?] [i (v) (and/c int? (</c (vector-length v)))]) [result any/c])
  (vector-ref v i))

(assert-equal! 'c (vector-at (vector 'a 'b 'c) 2))
(assert-violation! "domain position: 1" (lambda () (vector-at (vector 'a 'b 'c) 3)))
(assert-violation! "blaming  vector-at" (lambda () (vector-at (vector 'a 'b 'c) 3)))
(assert-violation! "domain position: 0" (lambda () (vector-at '(a b c) 0)))
(assert-violation! "Arity mismatch" (lambda () (vector-at (vector 'a))))

;; And the ones after it
(define/contract (below limit-first? x limit)
  (->i ([limit-first? boolean?] [x (limit) (</c limit)] [limit number?]) [result boolean?])
  limit-first?)

(assert-equal! #t (below #t 1 2))
(assert-violation! "domain position: 1" (lambda () (below #t 2 2)))
(assert-violation! "domain position: 2" (lambda () (below #t 2 "two")))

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

(assert-violation! "range position" (lambda () (wrong-clamp 0 10 5)))
(assert-violation! "blaming:  wrong-clamp" (lambda () (wrong-clamp 0 10 5)))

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
(assert-violation! "domain position: 0" (lambda () (anything "one")))

;; Extra arguments are checked as a list
(define/contract (sum-of-at-least n . xs)
  (->i ([n int?]) #:rest [xs (n) (lambda (given) (>= (length given) n))] [result (xs) (>=/c (length xs))])
  (apply + xs))

(assert-equal! 6 (sum-of-at-least 2 1 2 3))
(assert-equal! 0 (sum-of-at-least 0))
(assert-violation! "domain position: 1" (lambda () (sum-of-at-least 4 1 2 3)))
(assert-violation! "Arity mismatch" (lambda () (sum-of-at-least)))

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
(assert-violation! "domain position: 1" (lambda () (call-on (lambda (x) (+ 1 x)) 2)))
(assert-violation! "range position" (lambda () (call-on (lambda (x) "two") 2)))

;; A dependent contract works as a part of another contract
(define/contract (checked-ref)
  (->/c (->i ([v vector?] [i (v) (</c (vector-length v))]) any))
  vector-ref)

(assert-equal! 'b ((checked-ref) (vector 'a 'b) 1))
(assert-violation! "domain position: 1" (lambda () ((checked-ref) (vector 'a 'b) 2)))

(define/contract (apply-at at v i)
  (->i ([at (->i ([v vector?] [i (v) (</c (vector-length v))]) any)] [v vector?] [i int?]) any)
  (at v i))

(assert-equal! 'a (apply-at vector-ref (vector 'a 'b) 0))
(assert-violation! "domain position: 1" (lambda () (apply-at vector-ref (vector 'a 'b) 2)))

(define/contract (make-ref v)
  (->i ([v vector?]) [result (v) (->/c (</c (vector-length v)) any/c)])
  (lambda (i) (vector-ref v i)))

(assert-equal! 'b ((make-ref (vector 'a 'b)) 1))
(assert-violation! "domain position: 0" (lambda () ((make-ref (vector 'a 'b)) 2)))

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
