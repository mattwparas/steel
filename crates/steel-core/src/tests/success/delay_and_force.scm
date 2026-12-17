(define (assert-equal! expected actual)
  (unless (equal? expected actual)
    (error "Expected value" expected "but got" actual)))

(define runs 0)
(define counted
  (delay (begin
           (set! runs (+ runs 1))
           (list runs))))

;; Nothing runs until it is forced, and then only once
(assert-equal! 0 runs)
(assert-equal! '(1) (force counted))
(assert-equal! '(1) (force counted))
(assert-equal! 1 runs)

;; A value that is false, empty or itself a function is kept like any other
(define (forced-twice make)
  (define count 0)
  (define p
    (delay (begin
             (set! count (+ count 1))
             (make))))
  (define first (force p))
  (list (eq? first (force p)) count))

(assert-equal! '(#t 1) (forced-twice (lambda () #f)))
(assert-equal! '(#t 1) (forced-twice (lambda () '())))
(assert-equal! '(#t 1) (forced-twice (lambda () car)))

;; Anything else is its own value
(assert-equal! 5 (force 5))
(assert-equal! car (force car))

;; Forcing a promise while it is computed: the first value stays (R7RS 4.2.5)
(define count 0)
(define x 5)
(define p
  (delay (begin
           (set! count (+ count 1))
           (if (> count x)
               count
               (force p)))))
(assert-equal! 6 (force p))
(set! x 10)
(assert-equal! 6 (force p))

;; One that raises has no value yet, so it runs again
(define attempts 0)
(define fails-once
  (delay (begin
           (set! attempts (+ attempts 1))
           (if (= attempts 1) (error "not yet") attempts))))
(assert-equal! 'raised (with-handler (lambda (_) 'raised) (force fails-once)))
(assert-equal! 2 (force fails-once))
(assert-equal! 2 (force fails-once))

;; The names `delay` expands to are its own
(let ([make-delayed #f] [box #f])
  (assert-equal! 3 (force (delay (+ 1 2)))))

;; Infinite streams, whose rest is computed once however often it is read
(define made 0)
(define (from n)
  (set! made (+ made 1))
  (cons n (delay (from (+ n 1)))))
(define (nth-of stream n)
  (if (= n 0) (car stream) (nth-of (force (cdr stream)) (- n 1))))
(define naturals (from 0))
(assert-equal! 50 (nth-of naturals 50))
(assert-equal! 50 (nth-of naturals 50))
(assert-equal! 51 made)
