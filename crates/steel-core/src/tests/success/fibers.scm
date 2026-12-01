;; Fibers taking turns on one thread: yielding, sleeping, waiting on sockets,
;; for each other and for work on other threads, and keeping their own
;; dynamic-winds and parameterize bindings while they wait.
(require "steel/fibers")
(require-builtin steel/tcp)
(require-builtin steel/time)

(define notes (box '()))
(define (note x)
  (set-box! notes (cons x (unbox notes))))
(define (noted)
  (let ([so-far (reverse (unbox notes))])
    (set-box! notes '())
    so-far))
(define (message e)
  (trim (error-object-message e)))
(define (errors? thunk)
  (string? (error-of thunk)))
(define (error-of thunk)
  (with-handler message
                (begin
                  (thunk)
                  #f)))

;; Taking turns
(assert! (equal? (run-fibers (lambda ()
                               (define (count name)
                                 (lambda ()
                                   (note (list name 1))
                                   (yield-fiber)
                                   (note (list name 2))
                                   name))
                               (define a (spawn-fiber (count 'a)))
                               (define b (spawn-fiber (count 'b)))
                               (list (fiber-join a) (fiber-join b))))
                 '(a b)))
(assert! (equal? (noted) '((a 1) (b 1) (a 2) (b 2))))

;; The value of the first fiber, and its error
(assert! (= (run-fibers (lambda () 10)) 10))
(assert! (equal? (error-of (lambda () (run-fibers (lambda () (error "main failed"))))) "main failed"))

;; An error stays in its fiber until something joins it
(assert! (equal? (run-fibers (lambda ()
                               (define failing (spawn-fiber (lambda () (error "inner failed"))))
                               (define fine (spawn-fiber (lambda () 'fine)))
                               (list (fiber-join fine)
                                     (with-handler message (fiber-join failing))
                                     (fiber-done? failing))))
                 '(fine "inner failed" #t)))

;; Sleeping fibers wake in deadline order, sleeping at the same time
(define started (current-milliseconds))
(run-fibers (lambda ()
              (spawn-fiber (lambda ()
                             (fiber-sleep 60)
                             (note 'slow)))
              (spawn-fiber (lambda ()
                             (fiber-sleep 20)
                             (note 'fast)))
              (note 'main)))
(assert! (equal? (noted) '(main fast slow)))
(assert! (< (- (current-milliseconds) started) 1000))

;; Waiting for a socket while another fiber writes to it
(define (connected)
  (define listener (tcp-listen "127.0.0.1:0"))
  (define client (tcp-connect (tcp-listener-local-addr listener)))
  (list listener client (tcp-accept listener)))

(define (main-sockets)
  (define sockets (connected))
  (define client (list-ref sockets 1))
  (define server (list-ref sockets 2))
  (tcp-stream-set-non-blocking! server)
  (define reader (tcp-stream-buffered-reader server))
  (assert! (equal? (run-fibers (lambda ()
                                 (define reading
                                   (spawn-fiber (lambda ()
                                                  (note 'waiting)
                                                  (list (wait-readable server) (read-char reader)))))
                                 (spawn-fiber (lambda ()
                                                (fiber-sleep 20)
                                                (note 'writing)
                                                (write-string "x" (tcp-stream-writer client))))
                                 (fiber-join reading)))
                   '(#t #\x)))
  (assert! (equal? (noted) '(waiting writing)))
  ;; A wait that times out, and one that doesn't keep run-fibers going
  ;; after it's done
  (assert! (equal? (run-fibers (lambda () (wait-readable server 20))) #f))
  (define quick (current-milliseconds))
  (write-string "y" (tcp-stream-writer client))
  (assert! (equal? (run-fibers (lambda () (wait-readable server 5000))) #t))
  (assert! (< (- (current-milliseconds) quick) 2000))
  (assert! (equal? (read-char reader) #\y))
  (assert! (errors? (lambda () (run-fibers (lambda () (wait-readable server "soon")))))))
(main-sockets)
;; A watched source stays on the poller between waits, which only re-arm it.
;; A wait on it that times out leaves it to wait again, and once it's let go
;; it waits as any other source does.
(define (watched-sockets)
  (define sockets (connected))
  (define client (list-ref sockets 1))
  (define server (list-ref sockets 2))
  (tcp-stream-set-non-blocking! server)
  (define reader (tcp-stream-buffered-reader server))
  (define writer (tcp-stream-writer client))
  (assert! (equal? (run-fibers (lambda ()
                                 (watch-source server)
                                 ;; Twice is the same as once
                                 (watch-source server)
                                 (define got
                                   (let loop ([i 0]
                                              [got '()])
                                     (if (= i 3)
                                         (reverse got)
                                         (begin
                                           (spawn-fiber (lambda ()
                                                          (fiber-sleep 5)
                                                          (write-string (number->string i) writer)))
                                           (wait-readable server)
                                           (loop (+ i 1) (cons (read-char reader) got))))))
                                 (define timed-out (wait-readable server 20))
                                 (write-string "z" writer)
                                 (define again (wait-readable server 5000))
                                 (define z (read-char reader))
                                 (unwatch-source server)
                                 ;; Already let go
                                 (unwatch-source server)
                                 (write-string "w" writer)
                                 (define after (wait-readable server 5000))
                                 (list got timed-out again z after (read-char reader))))
                   '((#\0 #\1 #\2) #f #t #\z #t #\w)))
  ;; Outside run-fibers they do nothing
  (watch-source server)
  (unwatch-source server))
(watched-sockets)

;; An echo server serving clients that take turns with it, all on one thread
(define (echo-round clients)
  (define listener (tcp-listen "127.0.0.1:0"))
  (tcp-listener-set-non-blocking! listener)
  (define address (tcp-listener-local-addr listener))
  (define (accept)
    (let ([stream (tcp-accept listener)])
      (if (would-block-object? stream)
          (begin
            (wait-readable listener)
            (accept))
          stream)))
  (define (serve stream)
    (tcp-stream-set-non-blocking! stream)
    (define reader (tcp-stream-buffered-reader stream))
    (let loop ()
      (define line (read-line* reader))
      (cond
        [(would-block-object? line)
         (wait-readable stream)
         (loop)]
        [(eof-object? line) 'closed]
        [else
         (tcp-write-some stream (string->bytes (string-append "echo " line "\n")))
         (loop)])))
  (run-fibers (lambda ()
                (spawn-fiber (lambda ()
                               (let loop ([left clients])
                                 (when (> left 0)
                                   (let ([stream (accept)])
                                     (spawn-fiber (lambda () (serve stream)))
                                     (loop (- left 1)))))))
                (define talking
                  (map (lambda (n)
                         (spawn-fiber
                          (lambda ()
                            (define stream (tcp-connect address))
                            (tcp-stream-set-non-blocking! stream)
                            (define reader (tcp-stream-buffered-reader stream))
                            (tcp-write-some stream (string->bytes (string-append (int->string n) "\n")))
                            (let loop ()
                              (define line (read-line* reader))
                              (if (would-block-object? line)
                                  (begin
                                    (wait-readable stream)
                                    (loop))
                                  (begin
                                    (tcp-shutdown! stream)
                                    (trim line)))))))
                       (range 0 clients)))
                (map fiber-join talking))))
(assert! (equal? (echo-round 20) (map (lambda (n) (string-append "echo " (int->string n))) (range 0 20))))

;; dynamic-wind and parameterize belong to the fiber that set them up
(define p (make-parameter 'outside))
(run-fibers (lambda ()
              (spawn-fiber (lambda ()
                             (dynamic-wind (lambda () (note 'in))
                                           (lambda ()
                                             (parameterize ([p 'first])
                                               (yield-fiber)
                                               (note (p))
                                               (fiber-sleep 5)
                                               (note (p))))
                                           (lambda () (note 'out)))))
              (spawn-fiber (lambda ()
                             (note (p))
                             (parameterize ([p 'second])
                               (yield-fiber)
                               (note (p)))))))
(assert! (equal? (noted) '(in outside first second first out)))
(assert! (equal? (p) 'outside))
;; A fiber starts with its spawner's bindings
(assert! (equal? (parameterize ([p 'spawner])
                   (run-fibers (lambda () (fiber-join (spawn-fiber (lambda () (p)))))))
                 'spawner))

;; Work on another thread, while the fibers here go on
(assert! (equal? (run-fibers (lambda ()
                               (define ticking
                                 (spawn-fiber (lambda ()
                                                (let loop ([n 0])
                                                  (if (< n 5)
                                                      (begin
                                                        (fiber-sleep 5)
                                                        (loop (+ n 1)))
                                                      n)))))
                               (list (run-blocking (lambda ()
                                                     (time/sleep-ms 50)
                                                     'slow-work))
                                     (fiber-join ticking)
                                     (with-handler message
                                                   (run-blocking (lambda () (error "work failed")))))))
                 '(slow-work 5 "work failed")))

;; Under a callback from native code a fiber can't park, so waiting holds
;; up the whole thread instead
(assert! (equal? (run-fibers (lambda ()
                               (list (in-fiber?)
                                     (#%prim.transduce (list 1)
                                                       (mapping (lambda (x)
                                                                  (fiber-sleep 5)
                                                                  (yield-fiber)
                                                                  (in-fiber?)))
                                                       (into-list)))))
                 '(#t (#f))))

;; Misuse
(assert! (not (in-fiber?)))
(assert! (errors? (lambda () (spawn-fiber (lambda () 1)))))
(assert! (errors? (lambda () (run-fibers (lambda () (run-fibers (lambda () 1)))))))
(assert! (errors? (lambda ()
                     (run-fibers (lambda ()
                                   (define self #f)
                                   (set! self (spawn-fiber (lambda () (fiber-join self))))
                                   (fiber-join self))))))
;; The thread is fine for fibers after an error
(assert! (= (run-fibers (lambda () 3)) 3))

;; Many fibers, often enough for the jit to compile the scheduler
(define (many n)
  (run-fibers (lambda ()
                (define all
                  (map (lambda (i)
                         (spawn-fiber (lambda ()
                                        (yield-fiber)
                                        (yield-fiber)
                                        i)))
                       (range 0 n)))
                (apply + (map fiber-join all)))))
(assert! (= (many 2000) (quotient (* 1999 2000) 2)))
(let loop ([i 0])
  (when (< i 50)
    (assert! (= (many 50) 1225))
    (loop (+ i 1))))
