;; Coroutines: code that stops at a yield and is carried on with later,
;; keeping its own dynamic-winds and parameterize bindings meanwhile.
(require "steel/coroutines")

(define notes (box '()))
(define (note x)
  (set-box! notes (cons x (unbox notes))))
(define (noted)
  (let ([so-far (reverse (unbox notes))])
    (set-box! notes '())
    so-far))
(define (message e)
  (trim (error-object-message e)))
(define (error-of thunk)
  (with-handler message
                (begin
                  (thunk)
                  #f)))
(define (errors? thunk)
  (string? (error-of thunk)))

;; Values go out with a yield and in with a resume
(define adder
  (make-coroutine (lambda ()
                    (define a (coroutine-yield 1))
                    (define b (coroutine-yield (+ a 1)))
                    (list a b))))
(assert! (coroutine? adder))
(assert! (not (coroutine-done? adder)))
(assert! (equal? (coroutine-resume! adder) 1))
(assert! (not (coroutine-done? adder)))
(assert! (equal? (coroutine-resume! adder 10) 11))
(assert! (equal? (coroutine-resume! adder 20) '(10 20)))
(assert! (coroutine-done? adder))
(assert! (errors? (lambda () (coroutine-resume! adder))))

;; Nothing runs until the first resume
(define lazy (make-coroutine (lambda () (note 'ran) 'done)))
(assert! (equal? (noted) '()))
(assert! (equal? (coroutine-resume! lazy) 'done))
(assert! (equal? (noted) '(ran)))

;; Two take turns, each keeping its place
(define (counter name)
  (make-coroutine (lambda ()
                    (let loop ([i 0])
                      (when (< i 3)
                        (note (list name i))
                        (coroutine-yield)
                        (loop (+ i 1))))
                    name)))
(define a (counter 'a))
(define b (counter 'b))
(coroutine-resume! a)
(coroutine-resume! b)
(coroutine-resume! a)
(coroutine-resume! b)
(assert! (equal? (noted) '((a 0) (b 0) (a 1) (b 1))))

;; A yield from deep in calls
(define (walk tree)
  (cond
    [(null? tree) void]
    [(pair? tree)
     (walk (car tree))
     (walk (cdr tree))]
    [else (coroutine-yield tree)]))
(define leaves
  (make-coroutine (lambda ()
                    (walk '((1 2) (3 (4 5))))
                    'end)))
(define (drain c)
  (let loop ([got '()])
    (let ([next (coroutine-resume! c)])
      (if (coroutine-done? c)
          (reverse got)
          (loop (cons next got))))))
(assert! (equal? (drain leaves) '(1 2 3 4 5)))

;; A yield is not leaving a dynamic-wind: the exit runs once, at the end
(define winding
  (make-coroutine (lambda ()
                    (dynamic-wind (lambda () (note 'in))
                                  (lambda ()
                                    (coroutine-yield 'first)
                                    (coroutine-yield 'second)
                                    'last)
                                  (lambda () (note 'out))))))
(assert! (equal? (coroutine-resume! winding) 'first))
(assert! (equal? (noted) '(in)))
(assert! (equal? (coroutine-resume! winding) 'second))
(assert! (equal? (noted) '()))
(assert! (equal? (coroutine-resume! winding) 'last))
(assert! (equal? (noted) '(out)))

;; The resumer's dynamic-winds are its own too
(define plain (make-coroutine (lambda () (coroutine-yield 1) 2)))
(dynamic-wind (lambda () (note 'outer-in))
              (lambda ()
                (coroutine-resume! plain)
                (note 'between)
                (coroutine-resume! plain))
              (lambda () (note 'outer-out)))
(assert! (equal? (noted) '(outer-in between outer-out)))

;; Parameters: a coroutine starts with those of the code that made it, keeps
;; its own across yields, and doesn't change the resumer's
(define who (make-parameter 'top))
(define asking
  (parameterize ([who 'maker])
    (make-coroutine (lambda ()
                      (note (who))
                      (parameterize ([who 'inside])
                        (coroutine-yield)
                        (note (who)))
                      (coroutine-yield)
                      (note (who))))))
(parameterize ([who 'resumer])
  (coroutine-resume! asking)
  (note (who))
  (coroutine-resume! asking)
  (note (who)))
(coroutine-resume! asking)
(note (who))
(assert! (equal? (noted) '(maker resumer inside resumer maker top)))

;; An error comes out of the resume, and the coroutine is done
(define failing
  (make-coroutine (lambda ()
                    (coroutine-yield 'before)
                    (error "it broke"))))
(assert! (equal? (coroutine-resume! failing) 'before))
(assert! (equal? (error-of (lambda () (coroutine-resume! failing))) "it broke"))
(assert! (coroutine-done? failing))

;; A handler inside sees the error, and can yield
(define handling
  (make-coroutine (lambda ()
                    (with-handler (lambda (err)
                                    (coroutine-yield 'caught)
                                    'recovered)
                                  (coroutine-yield 'trying)
                                  (error "inside")))))
(assert! (equal? (coroutine-resume! handling) 'trying))
(assert! (equal? (coroutine-resume! handling) 'caught))
(assert! (equal? (coroutine-resume! handling) 'recovered))
(assert! (coroutine-done? handling))

;; One coroutine resuming another
(define inner (make-coroutine (lambda () (coroutine-yield 'inner-1) 'inner-2)))
(define outer
  (make-coroutine (lambda ()
                    (define first (coroutine-resume! inner))
                    (coroutine-yield (list 'outer first))
                    (list 'outer (coroutine-resume! inner)))))
(assert! (equal? (coroutine-resume! outer) '(outer inner-1)))
(assert! (not (in-coroutine?)))
(assert! (equal? (coroutine-resume! outer) '(outer inner-2)))
(assert! (coroutine-done? inner))

;; in-coroutine?, and a yield with nothing to yield from
(assert! (not (in-coroutine?)))
(assert! (equal? (coroutine-resume! (make-coroutine (lambda () (in-coroutine?)))) #t))
(assert! (errors? (lambda () (coroutine-yield))))

;; A coroutine can't resume itself
(define self (box #f))
(set-box! self (make-coroutine (lambda () (error-of (lambda () (coroutine-resume! (unbox self)))))))
(assert! (string? (coroutine-resume! (unbox self))))

;; A yield from a function given to `map` or `transduce`, which loop in Steel
(define mapped
  (make-coroutine (lambda () (map (lambda (x) (coroutine-yield x)) '(1 2 3)))))
(assert! (equal? (coroutine-resume! mapped) 1))
(assert! (equal? (coroutine-resume! mapped 'a) 2))
(assert! (equal? (coroutine-resume! mapped 'b) 3))
(assert! (equal? (coroutine-resume! mapped 'c) '(a b c)))
(define transduced
  (make-coroutine (lambda ()
                    (transduce '(1 2) (mapping (lambda (x) (coroutine-yield x))) (into-list)))))
(assert! (equal? (coroutine-resume! transduced) 1))
(assert! (equal? (coroutine-resume! transduced 'a) 2))
(assert! (equal? (coroutine-resume! transduced 'b) '(a b)))

;; A yield from a function that native code called is an error, not a broken
;; stack, and so is a resume there of a coroutine started outside it
(define under-native
  (make-coroutine
   (lambda ()
     (error-of (lambda ()
                 (#%prim.transduce '(1 2 3) (mapping (lambda (x) (coroutine-yield x))) (into-list)))))))
(assert! (string? (coroutine-resume! under-native)))
(assert! (coroutine-done? under-native))
(define started-outside (make-coroutine (lambda () (coroutine-yield 1) (coroutine-yield 2) 3)))
(assert! (equal? (coroutine-resume! started-outside) 1))
(assert! (errors? (lambda ()
                    (#%prim.transduce '(1)
                                      (mapping (lambda (x) (coroutine-resume! started-outside)))
                                      (into-list)))))
(assert! (equal? (coroutine-resume! started-outside) 2))

;; One started and finished inside a function that native code called is fine
(assert! (equal? (#%prim.transduce '(5)
                                   (mapping (lambda (x)
                                              (define c (make-coroutine (lambda () (coroutine-yield x) (* 2 x))))
                                              (list (coroutine-resume! c) (coroutine-resume! c))))
                                   (into-list))
                 '((5 10))))

;; Many yields don't grow anything
(define long
  (make-coroutine (lambda ()
                    (let loop ([i 0])
                      (when (< i 20000)
                        (coroutine-yield i)
                        (loop (+ i 1))))
                    'finished)))
(define (run-long)
  (let loop ([last #f])
    (let ([next (coroutine-resume! long)])
      (if (coroutine-done? long)
          (list last next)
          (loop next)))))
(assert! (equal? (run-long) '(19999 finished)))
