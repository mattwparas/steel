(require-builtin steel/tcp)
(require "steel/fibers")
(require "chars.scm")
(require "url.scm")
(require "headers.scm")
(require "message.scm")
(require "tcp.scm")
(require "dates.scm")

(provide *server-name*
         *max-body-bytes*
         server?
         server-listener
         server-address
         http-listen
         http-read-request
         http-write-response!
         http-serve-connection
         http-serve-one
         http-serve)

;;@doc
;; The value sent in the `Server` header
(define *server-name* "steel-http/0.1.0")

;;@doc
;; The largest request body this server reads
(define *max-body-bytes* 8388608)

(struct server (listener address read-timeout write-timeout) #:transparent)

;; TODO: hacking around a bug where re-raising inside handler panics
(struct problem-report (status text) #:transparent)

;;@doc
;; Binds a listener. A port of `0` takes a free port from the os.
;;
;; A read timeout ends a connection whose client sends nothing for that long,
;; and a write timeout ends one whose client reads nothing for that long, such
;; as one that asked for a large file and stopped reading it. A client that is
;; slow but keeps up is not cut off. Without them, such a client holds its
;; connection, and with threads its thread, until it goes away.
;;
;; (http-listen address [#:read-timeout read-timeout]
;;              [#:write-timeout write-timeout]) -> server?
;;
;; * address : string?
;; * read-timeout : (or/c int? #f) = #f - milliseconds
;; * write-timeout : (or/c int? #f) = #f - milliseconds
(define (http-listen address #:read-timeout [read-timeout #f] #:write-timeout [write-timeout #f])
  (unless (or (not read-timeout) (and (int? read-timeout) (> read-timeout 0)))
    (error "http: a read timeout is a positive number of milliseconds or #false, got:" read-timeout))
  (unless (or (not write-timeout) (and (int? write-timeout) (> write-timeout 0)))
    (error "http: a write timeout is a positive number of milliseconds or #false, got:" write-timeout))
  (define listener (tcp-listen address))
  (server listener (tcp-listener-local-addr listener) read-timeout write-timeout))

(define (request-line-parts line)
  (define parts (split-many line " "))
  (if (equal? (length parts) 3) parts #f))

(define (host-char? char)
  (not (string-contains? "/?#@" char)))

(define (target->url target host)
  (cond
    [(and host (not (every-char? host host-char?))) #f]
    [(equal? target "*") (make-url (or host "") #:path "*")]
    [(string-contains? target "://") (parse-url target)]
    [(not (starts-with? target "/")) #f]
    [host (parse-url (string-append "http://" host target))]
    [else
     (let ([split (split-once target "?")])
       (if (list? split)
           (make-url "" #:path (car split) #:query (list-ref split 1))
           (make-url "" #:path target)))]))

(define (request-body-mode headers)
  (define encodings (header-tokens headers "Transfer-Encoding"))
  (define declared (content-length headers))
  (cond
    [(equal? encodings '("chunked"))
     (if declared
         (problem-report 400 "a request carried both Transfer-Encoding: chunked and Content-Length")
         'chunked)]
    [(not (empty? encodings))
     (problem-report 501
                     (string-append "unsupported Transfer-Encoding: " (string-join encodings ", ")))]
    [(and declared (> declared *max-body-bytes*))
     (problem-report 413
                     (string-append "a request declared a body of " (int->string declared) " bytes"))]
    [declared declared]
    [else 'none]))

(define (or-bad-request thunk)
  (with-handler (lambda (err)
                  (problem-report (if (would-block-error? err) 408 400)
                                  (trim (to-string (error-object-message err)))))
                (thunk)))

(define (expects-continue? headers)
  (if (member "100-continue" (header-tokens headers "Expect")) #t #f))

(define (read-request-line reader)
  (let loop ([skipped 0])
    (define line (read-wire-line reader))
    (cond
      [(eof-object? line) line]
      [(and (equal? line "") (< skipped 2)) (loop (+ skipped 1))]
      [else line])))

(define (read-request reader writer [idle? #f])
  (define line (or-bad-request (lambda () (read-request-line reader))))
  (cond
    [(eof-object? line) line]
    [(and idle? (problem-report? line) (equal? (problem-report-status line) 408)) (eof-object)]
    [(problem-report? line) line]
    [else
     (let ([parts (request-line-parts line)])
       (cond
         [(not parts) (problem-report 400 "not a request line")]
         [(not (token? (car parts))) (problem-report 400 "not a usable method")]
         [(not (known-version? (list-ref parts 2)))
          (problem-report 505 (string-append "this server speaks HTTP/1.1, not " (list-ref parts 2)))]
         [else (read-request-headers reader writer parts)]))]))

(define (read-request-headers reader writer parts)
  (define version (list-ref parts 2))
  (define headers (or-bad-request (lambda () (read-wire-headers reader))))
  (cond
    [(problem-report? headers) headers]
    [else
     (let ([hosts (header-ref* headers "Host")])
       (cond
         [(> (length hosts) 1) (problem-report 400 "a request carried more than one Host header")]
         [(and (equal? version "HTTP/1.1") (empty? hosts))
          (problem-report 400 "an HTTP/1.1 request without a Host header")]
         [else
          (let ([url (or-bad-request (lambda ()
                                       (target->url (list-ref parts 1)
                                                    (if (empty? hosts)
                                                        #f
                                                        (car hosts)))))])
            (cond
              [(or (problem-report? url) (not url))
               (problem-report 400 "not a usable request target")]
              [else (read-request-body reader writer parts headers url)]))]))]))

(define (read-request-body reader writer parts headers url)
  (define mode (or-bad-request (lambda () (request-body-mode headers))))
  (cond
    [(problem-report? mode) mode]
    [else
     (when (and writer (expects-continue? headers))
       (with-handler (lambda (err) void)
                     (begin
                       (display (string-append *http-version* " 100 Continue\r\n\r\n") writer)
                       (flush-output-port writer))))
     (let ([body-and-trailers (or-bad-request (lambda ()
                                                (cond
                                                  [(equal? mode 'none) (cons #f '())]
                                                  [(equal? mode 'chunked)
                                                   (read-chunked reader #:limit *max-body-bytes*)]
                                                  [else (cons (read-exactly reader mode) '())])))])
       (cond
         [(problem-report? body-and-trailers) body-and-trailers]
         [(equal? body-and-trailers 'too-large)
          (problem-report 413 "a chunked request body grew past what this server reads")]
         [else
          (request (string-upcase (car parts))
                   url
                   (append headers (usable-trailers (cdr body-and-trailers)))
                   (car body-and-trailers)
                   (list-ref parts 2))]))]))

(define (http-read-request reader #:continue [continue #f])
  (define outcome (read-request reader continue))
  (cond
    [(eof-object? outcome) outcome]
    [(problem-report? outcome)
     (error "http:" (problem-report-text outcome) "- would answer" (problem-report-status outcome))]
    [else outcome]))

(define (bodyless-status? status)
  (or (equal? status 204) (equal? status 304) (and (>= status 100) (< status 200))))

(define (wire-headers received keep-alive?)
  (define body (response-body received))
  (define headers (response-headers received))
  (define bodyless? (bodyless-status? (response-status received)))
  (when (header-contains? headers "Transfer-Encoding")
    (error
     "http: this server sends a body with a Content-Length, not chunked - take Transfer-Encoding off the response"))
  ;; The defaults are known to be usable headers, so they are not checked again
  (define defaults
    (let* ([added (if (or bodyless? (header-contains? headers "Content-Length"))
                      '()
                      (list (cons "Content-Length" (int->string (body-length body)))))]
           [added (if (header-contains? headers "Connection")
                      added
                      (cons (cons "Connection" (if keep-alive? "keep-alive" "close")) added))]
           [added (if (header-contains? headers "Server")
                      added
                      (cons (cons "Server" *server-name*) added))])
      (if (header-contains? headers "Date")
          added
          (cons (cons "Date" (current-http-date)) added))))
  (define kept
    (if bodyless?
        (header-remove headers "Content-Length")
        headers))
  (if (empty? defaults)
      kept
      (append kept defaults)))

(define (response->wire received keep-alive method)
  (define status (response-status received))
  (define reason (response-reason received))
  (cons (string-append *http-version*
                       " "
                       (int->string status)
                       (if (equal? reason "")
                           ""
                           (string-append " " reason))
                       "\r\n"
                       (headers->string (wire-headers received keep-alive))
                       "\r\n")
        (if (or (bodyless-status? status) (equal? (method->string method) "HEAD"))
            (bytes)
            (response-body received))))

(define (write-wire! writer wire)
  (define body (cdr wire))
  (cond
    [(file-body? body) (write-file-body! writer (car wire) body)]
    [(equal? (bytes-length body) 0) (display (car wire) writer)]
    [else (write-bytes (bytes-append (string->bytes (car wire)) body) writer)])
  (flush-output-port writer))

;; How much of a file body is read and written at a time
(define *file-piece-bytes* 65536)

;; Writes `head` and then the file behind `body`, a piece at a time. The head
;; goes out with the first piece, so a small file takes one write.
(define (write-file-body! writer head body)
  (define head-bytes (string->bytes head))
  (define head-length (bytes-length head-bytes))
  (define total (file-body-length body))
  (define buffer (make-bytes (+ head-length (min total *file-piece-bytes*)) 0))
  (bytes-copy! buffer 0 head-bytes)
  (call-with-file-body
   body
   (lambda (port)
     ;; `from` is where the file's bytes go in the buffer: after the head the
     ;; first time, at the start after that
     (let loop ([left total]
                [from head-length])
       (define wanted (min left (- (bytes-length buffer) from)))
       (define read
         (if (> wanted 0)
             (read-bytes! buffer port from (+ from wanted))
             0))
       (when (or (eof-object? read) (and (equal? read 0) (> wanted 0)))
         (error "http: the file ended before the body did:" (file-body-file body)))
       (write-bytes buffer writer 0 (+ from read))
       (when (> left read)
         (loop (- left read) 0))))))

(define (http-write-response! writer received #:keep-alive [keep-alive #f] #:method [method "GET"])
  (write-wire! writer (response->wire received keep-alive method)))

(define (answer-to handler sent)
  (define answered (with-handler (lambda (err) (make-response 500)) (handler sent)))
  (if (framable? answered (request-method sent))
      answered
      (make-response 500)))

(define (framable? answered method)
  (and (response? answered)
       (with-handler (lambda (err) #f)
                     (begin
                       (response->wire answered #f method)
                       #t))))

(define (problem-response report)
  (make-response (problem-report-status report)
                 #:headers (list (cons "Content-Type" "text/plain; charset=utf-8"))
                 #:body (string-append (reason-phrase (problem-report-status report)) "\n")))

(define (write-answer writer answered keep-alive? method)
  (with-handler (lambda (err) #f)
                (begin
                  (write-wire! writer (response->wire answered keep-alive? method))
                  #t)))

;;@doc
;; Serves requests on one connection until it ends, and returns how many it
;; served. `handler` takes a `request?` and returns a `response?`. If it fails
;; or returns anything else, the response is a 500.
;;
;; (http-serve-connection reader writer handler [#:keep-alive keep-alive]
;;                        [#:limit limit]) -> int?
;;
;; * reader : input-port?
;; * writer : output-port?
;; * handler : procedure?
;; * keep-alive : bool? = #true - hold the connection open for another request
;; * limit : (or/c int? #f) = #f - stop after this many requests
;; With a read waiter (the async server), waits for the next request before
;; reading it rather than part way through. A fiber resumes in the interpreter
;; up to where it parked, so parking here leaves reading the request to compiled
;; code, and less of the stack is saved. A wait that times out ends as it would
;; in `read-request`.
(define (read-next-request reader writer idle?)
  (if (and (current-read-waiter) (would-block-object? (peek-byte reader)))
      (let ([waited (or-bad-request (lambda () (wait-to-read) #t))])
        (cond
          [(and idle? (problem-report? waited) (equal? (problem-report-status waited) 408)) (eof-object)]
          [(problem-report? waited) waited]
          [else (read-next-request reader writer idle?)]))
      (read-request reader writer idle?)))

(define (http-serve-connection reader writer handler #:keep-alive [keep-alive #t] #:limit [limit #f])
  (let loop ([served 0])
    (cond
      [(and limit (>= served limit)) served]
      [else
       (let ([outcome (read-next-request reader writer (> served 0))])
         (cond
           [(eof-object? outcome) served]
           [(problem-report? outcome)
            (if (write-answer writer (problem-response outcome) #f "GET")
                (+ served 1)
                served)]
           [else
            (let* ([sent outcome]
                   [answered (answer-to handler sent)]
                   [again? (and keep-alive
                                (request-keep-alive? sent)
                                (response-keep-alive? answered)
                                (not (and limit (>= (+ served 1) limit))))])
              (cond
                [(not (write-answer writer answered again? (request-method sent))) served]
                [again? (loop (+ served 1))]
                [else (+ served 1)]))]))])))

(define (connection-ports server stream)
  (when (server-read-timeout server)
    (tcp-stream-set-read-timeout! stream (server-read-timeout server)))
  (when (server-write-timeout server)
    (tcp-stream-set-write-timeout! stream (server-write-timeout server)))
  (cons (tcp-stream-buffered-reader stream) (tcp-stream-writer stream)))

;; Serves a connection with `ports`, a reader and writer pair, and closes it
(define (serve-stream stream ports handler keep-alive limit)
  (dynamic-wind
   (lambda () void)
   (lambda ()
     (http-serve-connection (car ports) (cdr ports) handler #:keep-alive keep-alive #:limit limit))
   (lambda () (with-handler (lambda (err) void) (tcp-shutdown! stream)))))

;;@doc
;; Waits for one connection, serves it, and closes it.
(define (http-serve-one server handler #:keep-alive [keep-alive #t] #:limit [limit #f])
  (define stream (tcp-accept (server-listener server)))
  (serve-stream stream (connection-ports server stream) handler keep-alive limit))

;; Serves a connection in a fiber, which waits for the stream instead of
;; blocking the thread
(define (serve-stream-async server stream handler keep-alive limit)
  (define ports
    (waiting-stream-ports stream (server-read-timeout server) (server-write-timeout server)))
  ;; Kept on the poller while it's served, so each wait on it only re-arms it
  (watch-source stream)
  (dynamic-wind (lambda () void)
                (lambda ()
                  (parameterize ([current-read-waiter (list-ref ports 2)])
                    (serve-stream stream (cons (car ports) (list-ref ports 1)) handler keep-alive limit)))
                (lambda () (unwatch-source stream))))

;; The next connection on a non-blocking listener, waiting for one in a fiber
(define (accept-waiting listener)
  (define stream (tcp-accept listener))
  (if (would-block-object? stream)
      (begin
        (wait-readable listener)
        (accept-waiting listener))
      stream))

;; Takes the next of `connections` for a thread to serve, or #false once
;; they have all been taken.
(define (connection-claimer connections)
  (define lock (mutex))
  (define claimed (box 0))
  (lambda ()
    (define guard (lock-acquire! lock))
    (define taken (unbox claimed))
    (define claim? (or (not connections) (< taken connections)))
    (when claim?
      (set-box! claimed (+ taken 1)))
    (lock-release! guard)
    claim?))

;; Runs `(serve n)` on a thread for each `n` below `threads`, and sums what
;; they return
(define (sum-on-threads threads serve)
  (define workers
    (map (lambda (n) (spawn-native-thread (lambda () (serve n)))) (range 0 threads)))
  (foldl (lambda (worker total) (+ total (thread-join! worker))) 0 workers))

(define (serve-on-threads server handler keep-alive connections requests threads)
  (define claim! (connection-claimer connections))
  (sum-on-threads threads
                  (lambda (n)
                    (let loop ([served 0])
                      (if (claim!)
                          (begin
                            (http-serve-one server handler #:keep-alive keep-alive #:limit requests)
                            (loop (+ served 1)))
                          served)))))

;; How many connections each thread has open, so that a thread takes a new
;; one only when no other thread has fewer. Otherwise whichever thread wakes
;; first would take every connection waiting.
(struct balancer (lock open))

(define (make-balancer threads)
  (balancer (mutex) (make-vector threads 0)))

(define (with-balancer balancer proc)
  (define guard (lock-acquire! (balancer-lock balancer)))
  (define result (proc (balancer-open balancer)))
  (lock-release! guard)
  result)

(define (fewest-open? balancer n)
  (with-balancer balancer
                 (lambda (open)
                   (define mine (vector-ref open n))
                   (let loop ([other 0])
                     (cond
                       [(>= other (vector-length open)) #t]
                       [(< (vector-ref open other) mine) #f]
                       [else (loop (+ other 1))])))))

(define (count-open! balancer n change)
  (with-balancer balancer
                 (lambda (open) (vector-set! open n (+ (vector-ref open n) change)))))

;; Waits until thread `n` has no more connections open than any other
(define (wait-for-turn balancer n)
  (unless (fewest-open? balancer n)
    (fiber-sleep 1)
    (wait-for-turn balancer n)))

;; Thread `n`: accepts the connections it claims, and serves each in a fiber,
;; until it claims no more and they are all done. A thread waits for its turn
;; before claiming, so the last of the connections goes to a thread that can
;; take it.
(define (serve-claimed-async server handler keep-alive requests claim! balancer n)
  (define listener (server-listener server))
  (define (serve stream)
    (dynamic-wind (lambda () void)
                  (lambda () (serve-stream-async server stream handler keep-alive requests))
                  (lambda () (count-open! balancer n -1))))
  (run-fibers (lambda ()
                (let loop ([served 0])
                  (wait-for-turn balancer n)
                  (if (claim!)
                      (let ([stream (accept-waiting listener)])
                        (count-open! balancer n 1)
                        (spawn-fiber (lambda () (serve stream)))
                        (loop (+ served 1)))
                      served)))))

(define (serve-async server handler keep-alive connections requests threads)
  (define listener (server-listener server))
  (define claim! (connection-claimer connections))
  (define balancer (make-balancer threads))
  (define (serve-claimed n)
    (serve-claimed-async server handler keep-alive requests claim! balancer n))
  (dynamic-wind (lambda () (tcp-listener-set-non-blocking! listener))
                (lambda ()
                  (if (equal? threads 1)
                      (serve-claimed 0)
                      (sum-on-threads threads serve-claimed)))
                (lambda () (tcp-listener-set-non-blocking! listener #f))))

;;@doc
;; Serves connections one after another, and returns how many it served.
;; With `threads` above 1, that many threads each take connections as they
;; come in and serve them at the same time, so `handler` has to be safe to
;; run on several threads at once.
;;
;; A thread serves one connection at a time, so an idle keep-alive connection
;; holds its thread until the server's read timeout, or until the client
;; closes it. Give a server with threads a read timeout.
;;
;; An error accepting a connection ends the thread that hit it, and is raised
;; once the other threads are done.
;;
;; With `async` as #true, a thread serves every connection it takes at once,
;; each in its own fiber (see `steel/fibers`). A connection waiting for its
;; client lets the others run, so idle keep-alive connections cost no thread.
;; With `threads` above 1 as well, each thread takes connections and serves
;; them in fibers. `handler` runs in the connection's fiber: it can wait with
;; the fiber functions, such as `fiber-sleep` or `run-blocking`, but anything
;; else that blocks holds up every connection on its thread.
;;
;; (http-serve server handler [#:keep-alive keep-alive]
;;             [#:connections connections] [#:requests requests]
;;             [#:threads threads] [#:async async]) -> int?
;;
;; * server : server?
;; * handler : procedure?
;; * keep-alive : bool? = #true - hold connections open for another request
;; * connections : (or/c int? #f) = #f - stop after this many connections
;; * requests : (or/c int? #f) = #f - the most requests served on one connection
;; * threads : int? = 1 - how many connections are served at once
;; * async : bool? = #false - serve connections in fibers
;;
;; # Examples
;;
;; ```scheme
;; (define server (http-listen "127.0.0.1:0"))
;; (http-serve server (lambda (sent) (make-response 200 #:body "hello")))
;; ```
(define (http-serve server
                    handler
                    #:keep-alive [keep-alive #t]
                    #:connections [connections #f]
                    #:requests [requests #f]
                    #:threads [threads 1]
                    #:async [async #f])
  (unless (and (int? threads) (> threads 0))
    (error "http: threads is a positive number, got:" threads))
  (unless (boolean? async)
    (error "http: async is #true or #false, got:" async))
  (cond
    [async (serve-async server handler keep-alive connections requests threads)]
    [(equal? threads 1)
     (let loop ([served 0])
       (cond
         [(and connections (>= served connections)) served]
         [else
          (http-serve-one server handler #:keep-alive keep-alive #:limit requests)
          (loop (+ served 1))]))]
    [else (serve-on-threads server handler keep-alive connections requests threads)]))
