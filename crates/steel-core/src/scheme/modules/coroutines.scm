(require "#%private/steel/switch")

(provide make-coroutine
         coroutine?
         coroutine-resume!
         coroutine-yield
         coroutine-done?
         in-coroutine?)

;; A coroutine is code that can stop part way and be carried on with later.
;; `coroutine-resume!` runs it until it calls `coroutine-yield` or finishes,
;; and the next `coroutine-resume!` carries on from that yield.
;;
;; Switching is `#%suspend` from `#%private/steel/switch`, not `call/cc`, as
;; in `steel/fibers`: a yield is not leaving the coroutine's `dynamic-wind`s,
;; and it doesn't change its `parameterize` bindings. A coroutine keeps its
;; own of both, and the code that resumes it gets its own back.
;;
;; Nothing here waits or needs a thread, a poller or a clock, so it works
;; where those are missing.

(struct coroutine
        (;; 'new, 'suspended, 'running or 'done
         state
         ;; The thunk while new, the continuation to carry on with while suspended
         resume
         ;; The continuation of the `coroutine-resume!` that is running it
         back
         ;; The run it was first resumed in. It can only be resumed and can
         ;; only yield there: see `coroutine-yield`.
         entry
         ;; The `parameterize` bindings it starts with: those of the code that made it
         parameterization)
        #:mutable)

;; The coroutine that is running, if one is
(define current-coroutine (make-tls #f))

;;@doc
;; Makes a coroutine that will call `thunk`. Nothing runs until the first
;; `coroutine-resume!`. It starts with the `parameterize` bindings of the
;; code that made it.
;;
;; (make-coroutine thunk) -> coroutine?
;;
;; # Examples
;;
;; ```scheme
;; (define c
;;   (make-coroutine (lambda ()
;;                     (define a (coroutine-yield 1))
;;                     (define b (coroutine-yield (+ a 1)))
;;                     (list a b))))
;; (coroutine-resume! c) ;; => 1
;; (coroutine-resume! c 10) ;; => 11
;; (coroutine-done? c) ;; => #f
;; (coroutine-resume! c 20) ;; => '(10 20)
;; (coroutine-done? c) ;; => #t
;; ```
(define (make-coroutine thunk)
  (unless (procedure? thunk)
    (error "make-coroutine: expects a procedure of no arguments, found:" thunk))
  (coroutine 'new thunk #f #f (#%current-parameterization)))

;;@doc
;; Whether a coroutine has finished, by returning or by raising an error
(define (coroutine-done? c)
  (equal? (coroutine-state c) 'done))

;;@doc
;; Whether the code calling it is running in a coroutine, so that
;; `coroutine-yield` has one to yield from
(define (in-coroutine?)
  (if (get-tls current-coroutine) #t #f))

;; Hands `message` to the `coroutine-resume!` that is running `c`. The
;; continuation is taken out of `c` first: calling it moves its saved stack
;; back in when nothing else refers to it, and copies it otherwise.
(define (hand-back! c message)
  (let ([back (coroutine-back c)])
    (set-coroutine-back! c #f)
    (back message)))

;;@doc
;; Runs a coroutine until it yields or finishes. Returns what it yielded, or
;; what its thunk returned; `coroutine-done?` tells the two apart. Raises what
;; the thunk raised, after which the coroutine is done.
;;
;; `value` is what the `coroutine-yield` it stopped at returns. The first
;; resume starts the thunk, and its `value` is not used.
;;
;; The resumes of one coroutine can be in different calls from the host:
;; a program that the host calls once a frame can resume it once a frame.
;;
;; (coroutine-resume! coroutine [value]) -> any/c
(define (coroutine-resume! c [value void])
  (unless (coroutine? c)
    (error "coroutine-resume!: expects a coroutine, found:" c))
  (define state (coroutine-state c))
  (cond
    [(equal? state 'running) (error "coroutine-resume!: the coroutine is already running")]
    [(equal? state 'done) (error "coroutine-resume!: the coroutine has finished")]
    [(and (equal? state 'suspended) (not (equal? (coroutine-entry c) (#%native-entry))))
     (error
      "coroutine-resume!: a coroutine can't be resumed from inside a function that native code called when it was started outside it, or the other way round")])
  (let* ([outer (get-tls current-coroutine)]
         [message (#%suspend
                   (lambda (back)
                     (set-coroutine-back! c back)
                     (set-coroutine-state! c 'running)
                     (set-tls! current-coroutine c)
                     (let ([resume (coroutine-resume c)])
                       (set-coroutine-resume! c #f)
                       (cond
                         [(equal? state 'new)
                          (set-coroutine-entry! c (#%native-entry))
                          (#%enter-dynamic-state! (#%current-winders)
                                                  (coroutine-parameterization c))
                          (let ([result (with-handler (lambda (err) (cons 'error err))
                                                      (cons 'ok (resume)))])
                            (set-coroutine-state! c 'done)
                            (hand-back! c result))]
                         [else (resume value)]))))])
    ;; The coroutine has yielded or finished, and this is the resumer again
    (set-tls! current-coroutine outer)
    (if (equal? (car message) 'error)
        (raise-error (cdr message))
        (cdr message))))

;;@doc
;; Stops the coroutine that is running and makes the `coroutine-resume!`
;; that was running it return `value`. Returns, once the coroutine is resumed
;; again, the value that resume was given.
;;
;; It can't be called from a function that native code called while the
;; coroutine was running, such as one given to a builtin written in Rust:
;; that native code would be in the middle of what has to stop. Functions
;; given to `map`, `for-each` and `transduce` are fine, since those loop in
;; Steel.
;;
;; (coroutine-yield [value]) -> any/c
(define (coroutine-yield [value void])
  (define c (get-tls current-coroutine))
  (unless c
    (error "coroutine-yield: only works in code run by coroutine-resume!"))
  (unless (equal? (coroutine-entry c) (#%native-entry))
    (error
     "coroutine-yield: can't yield from inside a function that native code called while the coroutine was running"))
  (#%suspend (lambda (k)
               (set-coroutine-resume! c k)
               (set-coroutine-state! c 'suspended)
               (hand-back! c (cons 'yield value)))))
