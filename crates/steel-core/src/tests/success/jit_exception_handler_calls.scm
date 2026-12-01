;; `with-handler` (`call-with-exception-handler`) called from compiled code runs
;; a compiled thunk without leaving native code. The handler is still on the
;; thunk's frame: an error in the thunk, or anything it calls, goes to it, and
;; the handler's value is the call's.

(define (guarded thunk)
  (with-handler (lambda (err) 'caught) (thunk)))

;; Not in tail position, with work after it
(define (add-guarded x)
  (+ (guarded (lambda () (* x 2))) (* x 3)))

;; In tail position
(define (tail-guarded x)
  (guarded (lambda () (if (odd? x) (error "odd") x))))

(define (count-caught n acc)
  (if (= n 0)
      acc
      (count-caught (- n 1) (if (equal? (tail-guarded n) 'caught) (+ acc 1) acc))))

(define (sum-guarded n acc)
  (if (= n 0)
      acc
      (sum-guarded (- n 1) (+ acc (add-guarded n)))))

;; Nested: the inner handler sees the error first, and raising again from it
;; goes to the outer one
(define inner-saw (box 0))

(define (nested x)
  (with-handler (lambda (err) 'outer)
                (+ 1
                   (with-handler (lambda (err)
                                   (set-box! inner-saw (+ (unbox inner-saw) 1))
                                   (error "again"))
                                 (if (> x 0) (error "inner") x)))))

;; A continuation escaping from inside the thunk skips the handler
(define (escape x)
  (call/cc (lambda (k)
             (with-handler (lambda (err) 'handler-ran)
                           (begin (k (list 'escaped x)) 'not-here)))))

;; The handler isn't left behind after a normal return
(define (after-return)
  (define v (guarded (lambda () 10)))
  (with-handler (lambda (err) (list 'second v))
                (begin v (error "late"))))

(define (check)
  (assert! (equal? (sum-guarded 100 0) 25250))
  (assert! (equal? (count-caught 100 0) 50))
  (assert! (equal? (tail-guarded 4) 4))
  (assert! (equal? (tail-guarded 3) 'caught))
  (assert! (equal? (nested 0) 1))
  (define seen (unbox inner-saw))
  (assert! (equal? (nested 1) 'outer))
  (assert! (equal? (unbox inner-saw) (+ seen 1)))
  (assert! (equal? (escape 7) '(escaped 7)))
  (assert! (equal? (after-return) '(second 10))))

;; Once interpreted, then again once everything is compiled
(check)
(#%jit-drain)
(check)
(check)
