;; Waiting on tcp listeners and streams with a poller, writing to a
;; non-blocking stream without losing track of what was written, and telling
;; runs of the VM apart.
(require-builtin steel/tcp)
(require-builtin steel/polling)
(require-builtin steel/time)

(define (errors? thunk)
  (with-handler (lambda (e) #t)
                (begin
                  (thunk)
                  #f)))

(define (connected)
  (define listener (tcp-listen "127.0.0.1:0"))
  (define client (tcp-connect (tcp-listener-local-addr listener)))
  (list listener client (tcp-accept listener)))

(define (main)
  (define sockets (connected))
  (define listener (list-ref sockets 0))
  (define client (list-ref sockets 1))
  (define server (list-ref sockets 2))
  (define poller (make-poller))
  (define reader (tcp-stream-buffered-reader server))
  (define client-writer (tcp-stream-writer client))
  (define client-reader (tcp-stream-reader client))
  (tcp-stream-set-non-blocking! server)

  ;; Reading
  (add-event-interest-read poller server 7)
  (assert! (= (poller-wait poller 30) 0))
  (assert! (equal? (events->list) '()))
  (assert! (would-block-object? (read-char reader)))
  ;; "h" and the first byte of "é"
  (write-bytes (bytes 104 195) client-writer)
  (flush-output-port client-writer)
  (assert! (= (poller-wait poller 1000) 1))
  (assert! (equal? (events->list) '(7)))
  (assert! (equal? (read-char reader) #\h))
  (assert! (would-block-object? (read-char reader)))
  (write-bytes (bytes 169) client-writer)
  (flush-output-port client-writer)
  ;; Events are one shot, so the stream is waited on again
  (modify-event-interest-read! poller server 8)
  (poller-wait poller 1000)
  (assert! (equal? (events->list) '(8)))
  (assert! (equal? (read-char reader) #\é))
  (assert! (errors? (lambda () (add-event-interest-read poller server 9))))
  (poller-delete! poller server)
  (add-event-interest-read poller server 10)
  (assert! (= (poller-wait poller 10) 0))
  (poller-delete! poller server)

  ;; A listener is readable when there's a connection to accept
  (tcp-listener-set-non-blocking! listener)
  (add-event-interest-read poller listener 11)
  (define another (tcp-connect (tcp-listener-local-addr listener)))
  (poller-wait poller 1000)
  (assert! (equal? (events->list) '(11)))
  (poller-delete! poller listener)

  ;; Another thread can wake a wait that has no timeout
  (define waker
    (spawn-native-thread (lambda ()
                           (time/sleep-ms 20)
                           (poller-notify poller))))
  (assert! (= (poller-wait poller) 0))
  (thread-join! waker)
  (assert! (errors? (lambda () (poller-wait poller "soon"))))
  (assert! (errors? (lambda () (add-event-interest-read poller 5 1))))

  ;; Writing until the stream is full, then again once it's drained
  (define chunk (make-bytes 65536 120))
  (define written
    (let loop ([total 0])
      (define n (tcp-write-some server chunk))
      (if (would-block-object? n)
          total
          (loop (+ total n)))))
  (assert! (> written 0))
  (assert! (would-block-object? (tcp-write-some server chunk)))
  (add-event-interest-write poller server 12)
  (assert! (= (poller-wait poller 30) 0))
  (let drain ([left written])
    (when (> left 0)
      (drain (- left (bytes-length (read-bytes (min left 65536) client-reader))))))
  (poller-wait poller 1000)
  (assert! (equal? (events->list) '(12)))
  (assert! (= (tcp-write-some server (bytes 1 2 3 4 5) 1 4) 3))
  (assert! (= (tcp-write-some server (bytes 1 2) 1 1) 0))
  (assert! (errors? (lambda () (tcp-write-some server (bytes 1 2) 3))))
  (assert! (equal? (read-bytes 3 client-reader) (bytes 2 3 4)))

  ;; Runs of the VM
  (define here (#%native-entry))
  (assert! (equal? here (#%native-entry)))
  (assert! (not (equal? (list here)
                        (#%prim.transduce (list 1)
                                          (mapping (lambda (x) (#%native-entry)))
                                          (into-list))))))

(main)

;; A poller that's dropped with sources still added lets go of them
(define dropped (make-poller))
(add-event-interest-read dropped (tcp-listen "127.0.0.1:0") 1)
(set! dropped #f)
