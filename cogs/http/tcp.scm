;; The parts of the client and the server that touch a tcp stream. They need
;; `steel/tcp` and `steel/fibers`; the rest of the library does not.
(require-builtin steel/tcp)
(require "steel/fibers")
(require "url.scm")
(require "message.scm")
(require "client-core.scm")

(provide tcp-connector
         waiting-stream-ports)

;; A writer for a non-blocking stream that lets other fibers run while the
;; stream has no room. With a timeout, a write fails once the peer has taken
;; nothing for that many milliseconds.
(define (waiting-writer stream [timeout #f])
  (make-output-port 'http-connection
                    #f
                    (lambda (bytes start end non-block? enable-break?)
                      (let loop ()
                        (define written (tcp-write-some stream bytes start end))
                        (cond
                          ;; an empty range is a flush, and nothing is held back
                          [(equal? start end) #t]
                          [(would-block-object? written)
                           (unless (wait-writable stream timeout)
                             (error "http: the peer took nothing to read for" timeout "milliseconds"))
                           (loop)]
                          [else written])))
                    #f))

;;@doc
;; Makes `stream` non-blocking, and returns a reader, a writer and a read
;; waiter for it that let other fibers run while it waits. The waiter gives
;; up after `timeout` milliseconds, or never with #f. The writer fails once
;; the peer has taken nothing for `write-timeout` milliseconds, or never waits
;; that long with #f.
;;
;; (waiting-stream-ports stream timeout [write-timeout]) -> (list input-port? output-port? procedure?)
(define (waiting-stream-ports stream timeout [write-timeout #f])
  (tcp-stream-set-non-blocking! stream)
  (list (tcp-stream-buffered-reader stream)
        (waiting-writer stream write-timeout)
        (lambda () (wait-readable stream timeout))))

(define (connect-address url)
  (define host (url-host url))
  (string-append (if (string-contains? host ":")
                     (string-append "[" host "]")
                     host)
                 ":"
                 (int->string (url-port url))))

;;@doc
;; Opens a plain tcp connection to the host of a url. Opened in a fiber, the
;; connection lets other fibers run while it waits to read or write
;; (connecting itself still blocks).
(define (tcp-connector url #:read-timeout [read-timeout #f])
  (unless (equal? (url-scheme url) "http")
    (error "http: the tcp connector only speaks http, not"
           (url-scheme url)
           "- require steel/http/tls.scm and parameterize current-http-connector for https"))
  (define stream (tcp-connect (connect-address url)))
  (define (close)
    (with-handler (lambda (err) void) (tcp-shutdown! stream)))
  (cond
    [(in-fiber?)
     (let ([ports (waiting-stream-ports stream read-timeout)])
       (make-transport (car ports) (list-ref ports 1) #:close close #:wait (list-ref ports 2)))]
    [else
     (tcp-stream-set-read-timeout! stream read-timeout)
     (make-transport (tcp-stream-buffered-reader stream) (tcp-stream-writer stream) #:close close)]))
