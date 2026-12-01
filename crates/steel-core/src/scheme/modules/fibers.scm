(require-builtin steel/polling)
(require-builtin steel/time)

(provide run-fibers
         spawn-fiber
         fiber?
         fiber-done?
         fiber-join
         yield-fiber
         fiber-sleep
         wait-readable
         wait-writable
         watch-source
         unwatch-source
         run-blocking
         in-fiber?)

;; Fibers are threads of Steel code that take turns on one OS thread. One
;; runs until it waits, for a socket, a timer, another fiber or work on
;; another thread, and then the next one that is ready runs. A fiber that
;; waits is a continuation, resumed by the scheduler once what it waits for
;; has happened.
;;
;; Switching uses the raw `#%prim.call/cc`, not `call/cc`: a switch is not
;; leaving the fiber's `dynamic-wind`s, and it doesn't change its
;; `parameterize` bindings. Each fiber keeps its own of both.

(struct scheduler
        (poller
         entry
         ;; Resumes the scheduler where it picks the next fiber
         back
         ;; Thunks to run, front first and back last
         ready-front
         ready-back
         ;; Event keys to their waits
         waits
         ;; Waits with a deadline, soonest first, as (deadline . wait)
         timers
         ;; Results of `run-blocking` work, sent from other threads
         finished-sender
         finished-receiver
         ;; How much `run-blocking` work hasn't come back
         working
         ;; The dynamic state outside every fiber
         winders
         parameterization)
        #:mutable)

(struct fiber (state value joiners) #:mutable)

;; A suspended fiber. `source` is what it's added to the poller for, and
;; `deadline` when it stops waiting, if anything.
(struct wait (resume source key deadline waiting?) #:mutable)

;; A fiber to resume with `value` once it's its turn.
(struct resumption (k value) #:mutable)

;; Resumes the fiber in `r`. Resuming a continuation moves its saved stack
;; back in when nothing else refers to it, and copies it otherwise. So `k` is
;; taken out of `r` here, `resume!` has already cleared the `wait` that held
;; it, and the local is used once, in the call, which moves it. This is easy
;; to undo by accident: keeping another reference to `k` anywhere until the
;; call, even in a local, is enough to bring the copy back.
(define (resume-with! r)
  (let ([k (resumption-k r)])
    (set-resumption-k! r #f)
    (k (resumption-value r))))

(define current-scheduler (make-tls #f))

(define (scheduler-here who)
  (or (get-tls current-scheduler) (error (string-append who ": only works in code run by run-fibers"))))

(define (add-wait! sched key waiting)
  (set-scheduler-waits! sched (hash-insert (scheduler-waits sched) key waiting)))

;;@doc
;; Whether the code calling it runs in a fiber that can wait without
;; holding up the other fibers. Code that native code called back into, such
;; as a function given to a builtin, can't: waiting there waits the whole
;; thread instead.
(define (in-fiber?)
  (let ([sched (get-tls current-scheduler)])
    (and sched (equal? (#%native-entry) (scheduler-entry sched)) #t)))

;; The ready queue holds thunks, and `resumption`s of fibers that waited
(define (enqueue! sched thunk)
  (set-scheduler-ready-back! sched (cons thunk (scheduler-ready-back sched))))

(define (dequeue! sched)
  (when (and (null? (scheduler-ready-front sched)) (not (null? (scheduler-ready-back sched))))
    (set-scheduler-ready-front! sched (reverse (scheduler-ready-back sched)))
    (set-scheduler-ready-back! sched '()))
  (let ([front (scheduler-ready-front sched)])
    (if (null? front)
        #f
        (begin
          (set-scheduler-ready-front! sched (cdr front))
          (car front)))))

;; Suspends this fiber. `register` gets the continuation to resume it with,
;; which is called with the value `park!` returns.
(define (park! sched register)
  (let* ([winders (get-tls #%winders)]
         [parameterization (get-tls #%parameterization)]
         [value (#%prim.call/cc (lambda (k)
                                  (register k)
                                  ((scheduler-back sched) #f)))])
    (set-tls! #%winders winders)
    (set-tls! #%parameterization parameterization)
    value))

(define (resume! sched waiting value)
  (when (wait-waiting? waiting)
    (set-wait-waiting?! waiting #f)
    (when (wait-key waiting)
      (set-scheduler-waits! sched (hash-remove (scheduler-waits sched) (wait-key waiting))))
    (when (wait-deadline waiting)
      (set-scheduler-timers! sched (remove-timer (scheduler-timers sched) waiting)))
    (when (wait-source waiting)
      (poller-done! (scheduler-poller sched) (wait-source waiting)))
    (let ([k (wait-resume waiting)])
      ;; See `resume-with!`
      (set-wait-resume! waiting #f)
      (enqueue! sched (resumption k value)))))

;; `timers` without the entry for `waiting`, which has one at most, sharing
;; what comes after it
(define (remove-timer timers waiting)
  (cond
    [(null? timers) timers]
    [(eq? (cdr (car timers)) waiting) (cdr timers)]
    [else (cons (car timers) (remove-timer (cdr timers) waiting))]))

(define (add-timer! sched waiting)
  (define deadline (wait-deadline waiting))
  (define (insert timers)
    (cond
      [(null? timers) (list (cons deadline waiting))]
      [(< deadline (car (car timers))) (cons (cons deadline waiting) timers)]
      [else (cons (car timers) (insert (cdr timers)))]))
  (set-scheduler-timers! sched (insert (scheduler-timers sched))))

;; Parks until `arm!` reports the source ready, giving #t, or `timeout`
;; milliseconds pass, giving #f.
(define (park-on-source! sched source arm! timeout)
  (park! sched
         (lambda (k)
           (define key (fresh-event-id))
           (define waiting
             (wait k source key (and timeout (+ (current-milliseconds) timeout)) #t))
           (arm! (scheduler-poller sched) source key)
           (add-wait! sched key waiting)
           (when timeout
             (add-timer! sched waiting)))))

;; Waits for `source` on this thread alone, for code that can't park.
(define (block-on-source source add! timeout)
  (define poller (make-poller))
  (add! poller source 0)
  (define found (poller-wait poller timeout))
  (poller-delete! poller source)
  (> found 0))

(define (wait-for source arm! add! timeout who)
  (unless (or (not timeout) (and (int? timeout) (>= timeout 0)))
    (error (string-append who ": expects a timeout in milliseconds or #false, found:") timeout))
  (if (in-fiber?)
      (park-on-source! (get-tls current-scheduler) source arm! timeout)
      (block-on-source source add! timeout)))

;;@doc
;; Waits until a tcp listener or stream has something to read, or a
;; connection to accept, and returns #t. With a timeout, returns #f if
;; nothing came by then. Other fibers run while it waits. Only one fiber can
;; wait on a source at a time.
;;
;; (wait-readable source [timeout-ms]) -> bool?
;;
;; * source : (or/c tcp-listener? tcp-stream?)
;; * timeout-ms : (or/c int? #f) = #f
(define (wait-readable source [timeout #f])
  (wait-for source arm-event-interest-read! add-event-interest-read timeout "wait-readable"))

;;@doc
;; Waits until a tcp stream has room to write. See `wait-readable`.
;;
;; (wait-writable source [timeout-ms]) -> bool?
(define (wait-writable source [timeout #f])
  (wait-for source arm-event-interest-write! add-event-interest-write timeout "wait-writable"))

;;@doc
;; Keeps a source on this thread's poller between waits, so each
;; `wait-readable` or `wait-writable` on it takes one system call instead of
;; two. The poller holds the source open until `unwatch-source`, or until
;; `run-fibers` returns. Outside `run-fibers` it does nothing.
;;
;; (watch-source source) -> void?
;;
;; * source : (or/c tcp-listener? tcp-stream?)
(define (watch-source source)
  (let ([sched (get-tls current-scheduler)])
    (when sched
      (poller-keep! (scheduler-poller sched) source #t))))

;;@doc
;; Lets go of a source `watch-source` kept on the poller.
;;
;; (unwatch-source source) -> void?
(define (unwatch-source source)
  (let ([sched (get-tls current-scheduler)])
    (when sched
      (poller-keep! (scheduler-poller sched) source #f))))

;;@doc
;; Lets the other fibers that are ready run before this one goes on.
(define (yield-fiber)
  (when (in-fiber?)
    (let ([sched (get-tls current-scheduler)])
      (park! sched (lambda (k) (enqueue! sched (resumption k #f)))))))

;;@doc
;; Waits `ms` milliseconds while the other fibers run.
(define (fiber-sleep ms)
  (unless (and (int? ms) (>= ms 0))
    (error "fiber-sleep: expects a number of milliseconds, found:" ms))
  (if (in-fiber?)
      (let ([sched (get-tls current-scheduler)])
        (park! sched
               (lambda (k)
                 (add-timer! sched (wait k #f #f (+ (current-milliseconds) ms) #t)))))
      (time/sleep-ms ms)))

;; A thunk's value as (ok . value) or its error as (error . err)
(define (outcome thunk)
  (with-handler (lambda (err) (cons 'error err)) (cons 'ok (thunk))))

(define (outcome-value result)
  (if (equal? (car result) 'ok)
      (cdr result)
      (raise-error (cdr result))))

;;@doc
;; Runs `thunk` on a thread of its own and returns what it returns, or raises
;; what it raises. Other fibers run in the meantime, so this is for work that
;; would hold them up: blocking calls, or a lot of computing.
;;
;; (run-blocking thunk) -> any/c
(define (run-blocking thunk)
  (if (in-fiber?)
      (let* ([sched (get-tls current-scheduler)]
             [sender (scheduler-finished-sender sched)]
             [poller (scheduler-poller sched)])
        (outcome-value
         (park! sched
                (lambda (k)
                  (define key (fresh-event-id))
                  (add-wait! sched key (wait k #f key #f #t))
                  (set-scheduler-working! sched (+ (scheduler-working sched) 1))
                  (spawn-native-thread (lambda ()
                                         (channel/send sender (cons key (outcome thunk)))
                                         (poller-notify poller)))))))
      (thunk)))

;;@doc
;; Starts `thunk` as a fiber, which runs once the fibers ahead of it have had
;; a turn. It starts with the `parameterize` bindings of the code that
;; spawned it.
;;
;; (spawn-fiber thunk) -> fiber?
(define (spawn-fiber thunk)
  (define sched (scheduler-here "spawn-fiber"))
  (define started (fiber 'running #f '()))
  (define parameterization (get-tls #%parameterization))
  (enqueue! sched
            (lambda ()
              (set-tls! #%winders (scheduler-winders sched))
              (set-tls! #%parameterization parameterization)
              (finish! sched started (outcome thunk))))
  started)

(define (finish! sched done result)
  (set-fiber-state! done (car result))
  (set-fiber-value! done (cdr result))
  (for-each (lambda (k) (enqueue! sched (resumption k result))) (fiber-joiners done))
  (set-fiber-joiners! done '()))

;;@doc
;; Whether a fiber has finished, by returning or by raising an error
(define (fiber-done? f)
  (not (equal? (fiber-state f) 'running)))

;;@doc
;; Waits for a fiber to finish, and returns what it returned or raises what
;; it raised.
;;
;; (fiber-join fiber) -> any/c
(define (fiber-join f)
  (cond
    [(fiber-done? f) (outcome-value (cons (fiber-state f) (fiber-value f)))]
    [(in-fiber?)
     (outcome-value (park! (get-tls current-scheduler)
                           (lambda (k) (set-fiber-joiners! f (cons k (fiber-joiners f))))))]
    [else (error "fiber-join: can't wait here for a fiber that hasn't finished")]))

;; Wakes what is due or ready, waiting for it if nothing is ready to run.
;; Returns #f once nothing is left to wait for.
(define (wait-for-events! sched)
  (define now (current-milliseconds))
  (define timers (scheduler-timers sched))
  (define something-pending?
    (or (not (null? timers))
        (> (hash-length (scheduler-waits sched)) 0)
        (> (scheduler-working sched) 0)))
  (when something-pending?
    (let ([timeout (if (null? timers)
                       #f
                       (max 0 (- (car (car timers)) now)))])
      (poller-wait (scheduler-poller sched) timeout))
    (for-each (lambda (key)
                (let ([waiting (hash-try-get (scheduler-waits sched) key)])
                  (when waiting
                    (resume! sched waiting #t))))
              (events->list))
    (let drain ()
      (let ([message (channel/try-recv (scheduler-finished-receiver sched))])
        (unless (or (empty-channel-object? message) (disconnected-channel-object? message))
          (set-scheduler-working! sched (- (scheduler-working sched) 1))
          (let ([waiting (hash-try-get (scheduler-waits sched) (car message))])
            (when waiting
              (resume! sched waiting (cdr message))))
          (drain))))
    (let expire ([timers (scheduler-timers sched)]
                 [now (current-milliseconds)])
      (if (and (not (null? timers)) (<= (car (car timers)) now))
          (begin
            (resume! sched (cdr (car timers)) #f)
            (expire (cdr timers) now))
          (set-scheduler-timers! sched timers))))
  something-pending?)

(define (run-scheduler! sched)
  ;; A fiber that parks jumps back here through `back`, which is taken once
  ;; and not on every turn: taking it copies the stack.
  (#%prim.call/cc (lambda (back) (set-scheduler-back! sched back)))
  (let loop ()
    ;; Whichever fiber was running has finished or parked
    (set-tls! #%winders (scheduler-winders sched))
    (set-tls! #%parameterization (scheduler-parameterization sched))
    (let ([next (dequeue! sched)])
      (cond
        [(resumption? next)
         (resume-with! next)
         (loop)]
        [next
         (next)
         (loop)]
        [(wait-for-events! sched) (loop)]
        [else (set-scheduler-back! sched #f)]))))

;;@doc
;; Runs `thunk` as a fiber, along with every fiber it spawns, until they have
;; all finished. Returns what `thunk` returned, or raises what it raised.
;;
;; (run-fibers thunk) -> any/c
;;
;; # Examples
;;
;; ```scheme
;; (run-fibers (lambda ()
;;               (define a (spawn-fiber (lambda () (fiber-sleep 10) 'a)))
;;               (list (fiber-join a) 'main)))
;; ;; => '(a main)
;; ```
(define (run-fibers thunk)
  (when (get-tls current-scheduler)
    (error "run-fibers: fibers are already running on this thread"))
  (define channel (channels/new))
  (define sched
    (scheduler (make-poller)
               (#%native-entry)
               #f
               '()
               '()
               (hash)
               '()
               (channels-sender channel)
               (channels-receiver channel)
               0
               (get-tls #%winders)
               (get-tls #%parameterization)))
  (set-tls! current-scheduler sched)
  (define main #f)
  (define result
    (outcome (lambda ()
               (set! main (spawn-fiber thunk))
               (run-scheduler! sched))))
  (set-tls! current-scheduler #f)
  (outcome-value result)
  (cond
    [(fiber-done? main) (outcome-value (cons (fiber-state main) (fiber-value main)))]
    [else (error "run-fibers: every fiber is waiting for another, so none can go on")]))
