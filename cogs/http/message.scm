(require-builtin steel/tcp)
(require "steel/fibers")
(require "chars.scm")
(require "url.scm")
(require "headers.scm")
(require "base64.scm")

(provide *http-version*
         *max-header-lines*
         *max-line-length*
         known-version?
         request
         response
         request?
         request-method
         request-url
         request-headers
         request-body
         request-version
         request-keep-alive?
         request-target
         request-header
         request-header*
         make-request
         response?
         response-version
         response-status
         response-reason
         response-headers
         response-body
         response-ok?
         response-text
         response-header
         response-header*
         response-keep-alive?
         make-response
         file-body
         file-body?
         file-body-file
         call-with-file-body
         file-body-start
         file-body-length
         body-length
         reason-phrase
         method->string
         content-length
         read-wire-line
         read-wire-headers
         read-exactly
         read-until-close
         read-chunked
         usable-trailers
         current-read-waiter
         wait-to-read
         waiting-stream-ports
         would-block-error?)

;;@doc
;; The version written on every request line and status line
(define *http-version* "HTTP/1.1")

;;@doc
;; The maximum number of header lines in a message. Reading more is an error.
(define *max-header-lines* 200)

;;@doc
;; The maximum length of one line of a head. A longer line is an error.
(define *max-line-length* 8192)

(struct request (method url headers body version) #:transparent)

(define (method->string method)
  (define text
    (cond
      [(string? method) (string-upcase method)]
      [(symbol? method) (string-upcase (symbol->string method))]
      [else (error "http: a method has to be a string or a symbol, got:" method)]))
  (unless (token? text)
    (error "http: not a usable method:" text))
  text)

(define (body->bytes body)
  (cond
    [(not body) #f]
    [(string? body) (string->bytes body)]
    [(bytes? body) body]
    [(file-span? body) (read-file-span body)]
    [else (error "http: a body has to be a string or a bytevector, got:" body)]))

;; The bytes of a file body, read all at once
(define (read-file-span body)
  (call-with-file-body body
                       (lambda (port)
                         (define read (read-bytes (file-span-length body) port))
                         (if (eof-object? read)
                             (bytes)
                             read))))

;; `source` is a path, or an input port already open on the file
(struct file-span (source start length))

;;@doc
;; A response body made of `length` bytes of a file, starting at byte
;; `start`. The server copies it to the connection a piece at a time rather
;; than holding the whole file in memory. Without a `length`, it runs from
;; `start` to the end of the file as it is now.
;;
;; The file is a path, or an input port open on it. A path is opened when the
;; response is written, so whatever is at that path then is sent. A port reads
;; the file that was opened, even if the path has been replaced since, and is
;; closed once the body is written. Either way, if the file has fewer bytes
;; than the body when it is written, the connection is closed part way
;; through the body.
;;
;; (file-body file [#:start start] [#:length length]) -> file-body?
;;
;; * file : (or/c string? input-port?)
;; * start : int? = 0
;; * length : (or/c int? #f) = #f
(define (file-body file #:start [start 0] #:length [length #f])
  (unless (or (string? file) (input-port? file))
    (error "http: a file body needs a path or an input port, got:" file))
  (unless (and (int? start) (>= start 0))
    (error "http: a file body starts at a byte offset, got:" start))
  (unless (or (not length) (and (int? length) (>= length 0)))
    (error "http: a file body's length is a number of bytes, got:" length))
  (define size (fs-metadata-len (file-metadata file)))
  (when (> start size)
    (error "http: a file body starts past the end of the file:" file))
  (when (and length (> (+ start length) size))
    (error "http: a file body runs past the end of the file:" file))
  (file-span file start (or length (- size start))))

;;@doc
;; Whether `body` is a `file-body`
(define (file-body? body)
  (file-span? body))

;;@doc
;; The path or input port a `file-body` reads from
(define (file-body-file body)
  (file-span-source body))

;;@doc
;; Calls `proc` with an input port on the file behind a `file-body`,
;; positioned at its start, and closes the port after
(define (call-with-file-body body proc)
  (define source (file-span-source body))
  (define port
    (if (string? source)
        (open-input-file source)
        source))
  (dynamic-wind (lambda () void)
                (lambda ()
                  (file-position port (file-span-start body))
                  (proc port))
                (lambda () (close-input-port port))))

;;@doc
;; The byte of the file a `file-body` starts at
(define (file-body-start body)
  (file-span-start body))

;;@doc
;; How many bytes of the file a `file-body` holds
(define (file-body-length body)
  (file-span-length body))

;;@doc
;; How many bytes a response body holds, for a bytevector or a `file-body`
(define (body-length body)
  (if (file-span? body)
      (file-span-length body)
      (bytes-length body)))

(define (basic-credentials auth)
  (cond
    [(string? auth) auth]
    [(and (pair? auth) (not (list? auth))) (string-append (car auth) ":" (cdr auth))]
    [(and (list? auth) (equal? (length auth) 2)) (string-append (car auth) ":" (list-ref auth 1))]
    [else
     (error "http: expected a \"user:password\" string or a (user . password) pair, got:" auth)]))

(define (authorization headers url auth)
  (cond
    [auth
     (header-set headers
                 "Authorization"
                 (string-append "Basic " (base64-encode (basic-credentials auth))))]
    [(url-userinfo url)
     (header-set headers
                 "Authorization"
                 (string-append "Basic " (base64-encode (url-decode (url-userinfo url) #:form #f))))]
    [else headers]))

;;@doc
;; Builds a request. Takes either a `body` or a `form`, not both since the form already
;; carries the body information.
;;
;; (make-request method target [#:headers headers] [#:body body]
;;               [#:form form] [#:query query] [#:auth auth]
;;               [#:version version]) -> request?
;;
;; * method : (or/c string? symbol?)
;; * target : (or/c string? url?)
;; * headers : (or/c list? hash?) = '()
;; * body : (or/c string? bytes? #f) = #f
;; * form : (or/c list? #f) = #f - an alist, sent url encoded
;; * query : (or/c string? list? #f) = #f - replaces the target's query
;; * auth : (or/c string? pair? #f) = #f - "user:password" or (user . password)
;; * version : string? = *http-version*
(define (make-request method
                      target
                      #:headers [headers '()]
                      #:body [body #f]
                      #:form [form #f]
                      #:query [query #f]
                      #:auth [auth #f]
                      #:version [version *http-version*])
  (when (and body form)
    (error "http: give a request either a body or a form, not both"))
  (define url
    (let ([parsed (parse-url target)])
      (if query
          (url-with-query parsed query)
          parsed)))
  (define given (normalize-headers headers))
  (define with-content-type
    (if form
        (header-default given "Content-Type" "application/x-www-form-urlencoded")
        given))
  (request (method->string method)
           url
           (authorization with-content-type url auth)
           (body->bytes (if form
                            (alist->query form)
                            body))
           version))

;;@doc
;; The target for the request line: the path, and the query when there is one
(define (request-target sent)
  (url-target (request-url sent)))

;;@doc
;; The first value of a request header, or `default` when it is absent
(define (request-header sent name [default #f])
  (header-ref (request-headers sent) name default))

;;@doc
;; Every value of a request header
(define (request-header* sent name)
  (header-ref* (request-headers sent) name))

(define (keeping-alive? version headers)
  (define tokens (header-tokens headers "Connection"))
  (cond
    [(member "close" tokens) #f]
    [(equal? version "HTTP/1.1") #t]
    [(member "keep-alive" tokens) #t]
    [else #f]))

;;@doc
;; Whether the request allows another exchange on the connection
(define (request-keep-alive? sent)
  (keeping-alive? (request-version sent) (request-headers sent)))

(struct response (version status reason headers body) #:transparent)

;;@doc
;; Whether the status is a 2xx
(define (response-ok? received)
  (and (>= (response-status received) 200) (< (response-status received) 300)))

;;@doc
;; The body decoded as utf8. It is an error if the body is not utf8.
(define (response-text received)
  (bytes->string/utf8 (body->bytes (response-body received))))

;;@doc
;; The first value of a response header, or `default` when it is absent
(define (response-header received name [default #f])
  (header-ref (response-headers received) name default))

;;@doc
;; Every value of a response header
(define (response-header* received name)
  (header-ref* (response-headers received) name))

;;@doc
;; Whether the response allows another exchange on the connection
(define (response-keep-alive? received)
  (keeping-alive? (response-version received) (response-headers received)))

(define *reasons*
  (list (cons 100 "Continue")
        (cons 101 "Switching Protocols")
        (cons 200 "OK")
        (cons 201 "Created")
        (cons 202 "Accepted")
        (cons 204 "No Content")
        (cons 206 "Partial Content")
        (cons 301 "Moved Permanently")
        (cons 302 "Found")
        (cons 303 "See Other")
        (cons 304 "Not Modified")
        (cons 307 "Temporary Redirect")
        (cons 308 "Permanent Redirect")
        (cons 400 "Bad Request")
        (cons 401 "Unauthorized")
        (cons 403 "Forbidden")
        (cons 404 "Not Found")
        (cons 405 "Method Not Allowed")
        (cons 406 "Not Acceptable")
        (cons 408 "Request Timeout")
        (cons 409 "Conflict")
        (cons 411 "Length Required")
        (cons 412 "Precondition Failed")
        (cons 413 "Content Too Large")
        (cons 414 "URI Too Long")
        (cons 415 "Unsupported Media Type")
        (cons 416 "Range Not Satisfiable")
        (cons 418 "I'm a teapot")
        (cons 422 "Unprocessable Content")
        (cons 426 "Upgrade Required")
        (cons 429 "Too Many Requests")
        (cons 431 "Request Header Fields Too Large")
        (cons 500 "Internal Server Error")
        (cons 501 "Not Implemented")
        (cons 502 "Bad Gateway")
        (cons 503 "Service Unavailable")
        (cons 504 "Gateway Timeout")
        (cons 505 "HTTP Version Not Supported")))

(define (reason-phrase status)
  (define found (assv status *reasons*))
  (if found
      (cdr found)
      ""))

;;@doc
;; Builds a response. A string body is sent as utf8. A `file-body` is copied
;; from its file when the response is written.
;;
;; (make-response status [#:reason reason] [#:headers headers] [#:body body]
;;                [#:version version]) -> response?
;;
;; * status : int?
;; * reason : (or/c string? #f) = #f - the usual phrase for `status`
;; * headers : (or/c list? hash?) = '()
;; * body : (or/c string? bytes? file-body? #f) = #f
;; * version : string? = *http-version*
(define (make-response status
                       #:reason [reason #f]
                       #:headers [headers '()]
                       #:body [body #f]
                       #:version [version *http-version*])
  (unless (and (int? status) (>= status 100) (< status 1000))
    (error "http: not a usable status code:" status))
  (when (and reason (or (string-contains? reason "\r") (string-contains? reason "\n")))
    (error "http: a reason phrase cannot contain a newline:" reason))
  (response version
            status
            (or reason (reason-phrase status))
            (normalize-headers headers)
            (if (file-span? body)
                body
                (or (body->bytes body) (bytes)))))

(define (strip-cr line)
  (if (ends-with? line "\r")
      (substring line 0 (- (string-length line) 1))
      line))

(define *would-block-message*
  "http: this read would block - the port is non blocking, or its read timeout ran out")

(define (would-block-error)
  (error *would-block-message*))

(define (would-block-error? err)
  (equal? (trim (to-string (error-object-message err))) *would-block-message*))

;;@doc
;; What a read does when its port has nothing ready. `#f` gives up with an
;; error. A procedure is called with no arguments: it waits, and returns #t
;; for the read to try again, or #f to give up. The async server sets one
;; that lets other fibers run while it waits.
(define current-read-waiter (make-parameter #f))

;; Waits for the port to have more, or raises the would-block error
(define (wait-to-read)
  (define wait (current-read-waiter))
  (unless (and wait (wait))
    (would-block-error)))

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

(define (read-wire-line reader)
  (let loop ()
    (define line (read-line* reader *max-line-length*))
    (cond
      [(would-block-object? line)
       (wait-to-read)
       (loop)]
      [(not line) (error "http: a line of the head was longer than" *max-line-length* "characters")]
      [(eof-object? line) line]
      [else (strip-cr line)])))

(define (known-version? version)
  (or (equal? version "HTTP/1.1") (equal? version "HTTP/1.0")))

(define (continuation-line? line)
  (or (starts-with? line " ") (starts-with? line "\t")))

(define (read-wire-headers reader)
  (let loop ([headers '()]
             [lines 0])
    (when (>= lines *max-header-lines*)
      (error "http: a message had more than" *max-header-lines* "header lines"))
    (define line (read-wire-line reader))
    (cond
      [(eof-object? line) (error "http: the connection closed in the middle of the headers")]
      [(equal? line "") (reverse headers)]
      [(and (continuation-line? line) (not (empty? headers)))
       (loop (cons (cons (car (car headers)) (string-append (cdr (car headers)) " " (trim line)))
                   (cdr headers))
             (+ lines 1))]
      [else
       (let ([header (parse-header-line line)])
         (unless header
           (error "http: not a header line:" line))
         (loop (cons header headers) (+ lines 1)))])))

(define (digit-char? char)
  (define code (char->integer char))
  (and (>= code 48) (<= code 57)))

(define (hex-digit-char? char)
  (define code (char->integer char))
  (or (digit-char? char) (and (>= code 65) (<= code 70)) (and (>= code 97) (<= code 102))))

(define (content-length headers)
  (define parts (header-parts headers "Content-Length"))
  (cond
    [(empty? parts) #f]
    [else
     (let ([lengths (map (lambda (part) (and (every-char? part digit-char?) (string->number part)))
                         parts)])
       (for-each (lambda (each)
                   (unless (and (int? each) (>= each 0))
                     (error "http: not a usable Content-Length:"
                            (header-ref headers "Content-Length"))))
                 lengths)
       (for-each (lambda (each)
                   (unless (equal? each (car lengths))
                     (error "http: a message carried Content-Length headers that disagree:" parts)))
                 lengths)
       (car lengths))]))

(define *read-chunk-bytes* 65536)

(define (read-exactly reader amount)
  (let loop ([chunks '()]
             [left amount])
    (cond
      [(equal? left 0) (apply bytes-append (reverse chunks))]
      [else
       (let ([chunk (read-bytes (min left *read-chunk-bytes*) reader)])
         (cond
           [(eof-object? chunk)
            (error "http: the connection closed with" left "bytes of the body still to come")]
           [(would-block-object? chunk)
            (wait-to-read)
            (loop chunks left)]
           [(equal? (bytes-length chunk) 0)
            (error "http: the port stopped handing out bytes with" left "left to read")]
           [else (loop (cons chunk chunks) (- left (bytes-length chunk)))]))])))

(define (read-until-close reader)
  (let loop ([chunks '()])
    (define chunk (read-bytes *read-chunk-bytes* reader))
    (cond
      [(eof-object? chunk) (apply bytes-append (reverse chunks))]
      [(would-block-object? chunk)
       (wait-to-read)
       (loop chunks)]
      [else (loop (cons chunk chunks))])))

(define (parse-chunk-size line)
  (define digits (trim (car (split-many line ";"))))
  (define size (and (every-char? digits hex-digit-char?) (string->number digits 16)))
  (unless (and (int? size) (>= size 0))
    (error "http: not a usable chunk size:" line))
  size)

(define *head-only-fields*
  (map string-downcase
       (list "Host"
             "Content-Length"
             "Transfer-Encoding"
             "Trailer"
             "Connection"
             "TE"
             "Expect"
             "Max-Forwards"
             "Cache-Control"
             "Pragma"
             "Range"
             "Content-Type"
             "Content-Encoding"
             "Content-Range"
             "Authorization"
             "Proxy-Authorization"
             "Cookie"
             "Set-Cookie"
             "WWW-Authenticate"
             "Proxy-Authenticate"
             "Location"
             "Age"
             "Date"
             "Expires"
             "Retry-After"
             "Vary")))

(define (usable-trailers trailers)
  (filter (lambda (entry)
            (define name (string-downcase (car entry)))
            (not (or (starts-with? name "if-") (member name *head-only-fields*))))
          trailers))

(define (read-chunked reader #:limit [limit #f])
  (let loop ([chunks '()]
             [read-so-far 0])
    (define line (read-wire-line reader))
    (when (eof-object? line)
      (error "http: the connection closed before a chunk size"))
    (define size (parse-chunk-size line))
    (cond
      [(and limit (> (+ read-so-far size) limit)) 'too-large]
      [(equal? size 0) (cons (apply bytes-append (reverse chunks)) (read-wire-headers reader))]
      [else
       (let* ([chunk (read-exactly reader size)]
              [terminator (read-wire-line reader)])
         (unless (equal? terminator "")
           (error "http: a chunk did not end in a crlf:" terminator))
         (loop (cons chunk chunks) (+ read-so-far size)))])))
