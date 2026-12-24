(require-builtin steel/base)
(require "#%private/steel/control")

(provide read-port-to-string
         read-port-to-string*
         port->string
         port->string*
         read-port-to-bytes
         read-port-to-bytes*
         port->bytes
         port->bytes*
         read-line
         read-line*
         read-byte
         read-u8
         peek-byte
         peek-u8
         read-bytes
         read-bytevector
         read-bytes-into-buf
         read-bytes!
         read-bytevector!
         write-byte
         write-u8
         write-bytes
         write-bytevector
         read-char
         peek-char
         call-with-port
         call-with-output-file
         call-with-input-file
         with-output-to-file
         with-input-from-file
         call-with-output-string
         call-with-input-string
         with-output-to-string
         with-input-from-string
         file-position
         file-position*
         file-truncate
         ftell
         fsync
         make-input-port
         make-output-port
         close-port
         close-input-port
         close-output-port
         flush-output-port
         #%refilling)

;; A procedure of an optional input port, the current input port without one
(define-syntax input-port-case
  (syntax-rules ()
    [(_ port body)
     (case-lambda
       [() (let ([port (current-input-port)]) body)]
       [(port) body])]))

;;;;;; Ports made from Steel procedures

;; Asks the `read-in` of a port made by `make-input-port` for more to read
(define (#%custom-refill! port)
  (define buffer (make-bytes 4096 0))
  (define result ((#%custom-port-procedure port) buffer))
  (if (or (eof-object? result) (and (int? result) (> result 0)))
      (#%custom-port-feed! port buffer result)
      (error "read-in: expected the number of bytes it read (at least 1) or eof, found:" result)))

;; `(read port)`, and when a port made by `make-input-port` has run out of what it was given,
;; its `read-in` asked for more until `read` can finish
(define (#%refilling port read)
  (#%refilled port read (read port)))

;; The same, given `result`, what `(read port)` just returned
(define (#%refilled port read result)
  (if (and (would-block-object? result) (#%custom-port? port))
      (begin
        (#%custom-refill! port)
        (#%refilled port read (read port)))
      result))

;; `(#%refilling port read)` for a `read` that mostly returns what `usual?`
;; accepts. One that does is returned at once, with `read` called where this
;; is written and not through a function.
(define-syntax reading-usually
  (syntax-rules ()
    [(_ usual? port read)
     (let ([result (read port)])
       (if (usual? result)
           result
           (#%refilled port read result)))]))

;; Reads into `buf` from `start` to `end` from a port made by `make-input-port`, asking `read-in`
;; for more until it has them all or reaches the end of the input, as Racket's `read-bytes!`
;; does. How many it read, or eof if there was nothing left
(define (#%custom-read-bytes! buf port start end)
  (let loop ([at start])
    (if (>= at end)
        (- at start)
        (let ([read (#%refilling port (lambda (port) (#%read-bytes! buf port at end)))])
          (cond
            [(not (eof-object? read)) (loop (+ at read))]
            [(= at start) read]
            [else (- at start)])))))

;; A read that waits, for an input port: a port made by `make-input-port` reads with
;; `read-in` asked for more, others with `blocking`
(define (#%waiting-read port blocking without-waiting)
  (if (#%custom-port? port)
      (#%refilling port without-waiting)
      (blocking port)))

;;@doc
;; Makes an input port whose bytes come from `read-in`, as Racket's `make-input-port` does.
;;
;; `read-in` is called with a mutable byte vector when a read needs more than the port has,
;; and returns how many bytes it put at its start (at least one; it waits until it has some),
;; or `(eof-object)`. `peek` must be `#f`: peeking reads ahead with `read-in`, keeping what it read for
;; the next read. `close` is called with no arguments the first time the port is closed, or is
;; `#f`. `name` is how the port prints.
;;
;; (make-input-port name read-in peek close) -> input-port?
;;
;; * name : any/c
;; * read-in : (-> bytes? (or/c exact-positive-integer? eof-object?))
;; * peek : #f
;; * close : (or/c (-> any) #f)
;;
;; # Examples
;;
;; ```scheme
;; (define chunks (list "hello " "world\n"))
;; (define port
;;   (make-input-port 'chunks
;;                    (lambda (buffer)
;;                      (if (null? chunks)
;;                          (eof-object)
;;                          (let ([bytes (string->bytes (car chunks))])
;;                            (set! chunks (cdr chunks))
;;                            (bytes-copy! buffer 0 bytes)
;;                            (bytes-length bytes))))
;;                    #f
;;                    #f))
;; (read-line port) ;; => "hello world"
;; ```
(define (make-input-port name read-in peek close)
  (when peek
    (error "make-input-port: peek must be #f; peeking reads ahead with read-in"))
  (#%make-custom-input-port name read-in close))

;;@doc
;; Makes an output port that hands what's written to it to `write-out`, as Racket's
;; `make-output-port` does.
;;
;; `write-out` is called as `(write-out bytes start end non-block? enable-break?)` after each
;; write, with the bytes from `start` to `end` of `bytes`; `non-block?` and `enable-break?` are
;; always `#f`. It returns how many it took (it's called again with the rest), or anything but
;; a number when it took them all. `flush-output-port` calls it with an empty range. `evt` is
;; ignored. `close` is called with no arguments the first time the port is closed, or is `#f`.
;; `name` is how the port prints.
;;
;; Don't write to the same port from `write-out`.
;;
;; (make-output-port name evt write-out close) -> output-port?
;;
;; * name : any/c
;; * evt : any/c
;; * write-out : (-> bytes? int? int? boolean? boolean? any)
;; * close : (or/c (-> any) #f)
;;
;; # Examples
;;
;; ```scheme
;; (define seen '())
;; (define port
;;   (make-output-port 'log
;;                     #f
;;                     (lambda (bytes start end non-block? enable-break?)
;;                       (set! seen (cons (bytes->string/utf-8 bytes #f start end) seen)))
;;                     #f))
;; (display "hi" port)
;; seen ;; => '("hi")
;; ```
(define (make-output-port name evt write-out close)
  (#%make-custom-output-port name write-out close))

;; Closes `port` with `close-primitive` for `who`. A port made from Steel procedures first has what's
;; written to it handed to `write-out` and its `close` called, the first time only; closing it
;; again does nothing, as in Racket. The port ends up closed even if either of those raises.
(define (#%close-with port who close-primitive)
  (if (#%custom-port? port)
      (let ([close (#%custom-port-close! port who)])
        (when close
          (with-handler (lambda (err)
                          (close-primitive port)
                          (raise-error err))
                        (#%custom-drain! port)
                        (when (procedure? close)
                          (close)))
          (close-primitive port)))
      (close-primitive port)))

;;@doc
;; Close a port. If the port is a file, the file will be closed.
;;
;; (close-port port?) -> void
(define (close-port port)
  (#%close-with port "close-port" #%close-port))

;;@doc
;; Close an input port. If the port is a file, the file will be closed.
;;
;; (close-input-port input-port?) -> void
(define (close-input-port port)
  (#%close-with port "close-input-port" #%close-input-port))

;;@doc
;; Close an output port. If the port is a file, the file will be closed.
;;
;; (close-output-port output-port?) -> void
(define (close-output-port port)
  (#%close-with port "close-output-port" #%close-output-port))

;;@doc
;; Writes out what an output port is holding.
;;
;; (flush-output-port [port]) -> void?
;;
;; * port : output-port? = (current-output-port)
(define flush-output-port
  (case-lambda
    [() (flush-output-port (current-output-port))]
    [(port)
     (if (#%custom-port? port)
         (begin
           (unless (output-port? port)
             (error "flush-output-port: expected an open output port, found:" port))
           (#%custom-drain! port)
           (#%custom-write-out port (bytes) 0 0))
         (#%flush-output-port port))]))

;;@doc
;; Returns the position of a port, or sets it when given `position`.
;;
;; (file-position port [position]) -> (or/c int? void?)
;;
;; * port : port?
;; * position : (or/c int? eof-object?)
(define file-position
  (case-lambda
    [(port) (port-position port)]
    [(port position) (set-port-position! port position)]))

;;@doc
;; Returns the position of a port, or `#f` for a port that has no position.
;;
;; (file-position* port) -> (or/c int? #f)
;;
;; * port : port?
(define (file-position* port)
  (and (port-has-port-position? port) (port-position port)))

;;@doc
;; Sets the length of the file behind an output port.
;;
;; (file-truncate port length) -> void?
;;
;; * port : output-port?
;; * length : int?
(define (file-truncate port length)
  (port-truncate! port length))

;;@doc
;; Returns the position of a port.
;;
;; (ftell port) -> int?
;;
;; * port : port?
(define (ftell port)
  (port-position port))

;;@doc
;; Flushes a port. For a file port, also waits for the os to write the bytes to disk.
;;
;; (fsync port) -> void?
;;
;; * port : output-port?
(define (fsync port)
  (port-sync! port))

;;@doc
;; Reads the entire content of an input port into a string.
;;
;; (read-port-to-string [port]) -> string?
;;
;; * port : input-port? = (current-input-port)
(define read-port-to-string
  (input-port-case port (#%waiting-read port #%read-port-to-string #%read-port-to-string*)))

;;@doc
;; Reads the entire content of an input port into a string, without waiting.
;;
;; (read-port-to-string* [port]) -> (or string? would-block-object?)
;;
;; * port : input-port? = (current-input-port)
(define read-port-to-string*
  (input-port-case port (#%read-port-to-string* port)))

;;@doc
;; Alias of `read-port-to-string`.
(define port->string read-port-to-string)

;;@doc
;; Alias of `read-port-to-string*`.
(define port->string* read-port-to-string*)

;;@doc
;; Reads the entire content of an input port into a byte vector.
;;
;; (read-port-to-bytes [port]) -> string?
;;
;; * port : input-port? = (current-input-port)
(define read-port-to-bytes
  (input-port-case port (#%waiting-read port #%read-port-to-bytes #%read-port-to-bytes*)))

;;@doc
;; Reads the entire content of an input port into a byte vector, without waiting.
;;
;; (read-port-to-bytes* [port]) -> (or bytes? would-block-object?)
;;
;; * port : input-port? = (current-input-port)
(define read-port-to-bytes*
  (input-port-case port (#%read-port-to-bytes* port)))

;;@doc
;; Alias of `read-port-to-bytes`.
(define port->bytes read-port-to-bytes)

;;@doc
;; Alias of `read-port-to-bytes*`.
(define port->bytes* read-port-to-bytes*)

;;@doc
;; Reads a line from an input port.
;;
;; (read-line [port]) -> string?
;;
;; * port : input-port? = (current-input-port)
(define read-line
  (input-port-case port (#%waiting-read port #%read-line #%read-line*)))

;;@doc
;; Reads a line from an input port, without waiting. With `max`, a line longer
;; than `max` bytes, not counting the newline at its end, gives #false and is
;; left unread.
;;
;; (read-line* [port] [max]) -> (or string? eof-object? would-block-object? #false)
;;
;; * port : input-port? = (current-input-port)
;; * max : (and/c int? (>=/c 0))
(define read-line*
  (case-lambda
    [() (read-line* (current-input-port))]
    [(port) (reading-usually string? port #%read-line*)]
    [(port max) (#%refilling port (lambda (port) (#%read-line-limited* port max)))]))

;;@doc
;; Reads a single byte from an input port.
;;
;; (read-byte [port]) -> byte?
;;
;; * port : input-port? = (current-input-port)
(define read-byte
  (input-port-case port (reading-usually int? port #%read-byte)))

;;@doc
;; Alias of `read-byte`.
(define read-u8 read-byte)

;;@doc
;; Peeks the next byte from an input port.
;;
;; (peek-byte [port]) -> byte?
;;
;; * port : input-port? = (current-input-port)
(define peek-byte
  (input-port-case port (reading-usually int? port #%peek-byte)))

;;@doc
;; Alias of `peek-byte`.
(define peek-u8 peek-byte)

;;@doc
;; Reads bytes from an input port.
;;
;; (read-bytes amt [port]) -> bytes?
;;
;; * amt : (and positive? int?)
;; * port : input-port? = (current-input-port)
(define read-bytes
  (case-lambda
    [(amt) (read-bytes amt (current-input-port))]
    [(amt port)
     (if (#%custom-port? port)
         (let* ([buf (make-bytes amt 0)]
                [read (#%custom-read-bytes! buf port 0 amt)])
           (if (eof-object? read)
               read
               (bytes-copy buf 0 read)))
         (#%read-bytes amt port))]))

;;@doc
;; Alias of `read-bytes`.
(define read-bytevector read-bytes)

;;@doc
;; Reads *amt* bytes from an input port into a given buffer.
;;
;; (read-bytes-into-buf buf amt [port]) -> int?
;;
;; * buf : bytes?
;; * amt : (and positive? int?)
;; * port : input-port? = (current-input-port)
(define read-bytes-into-buf
  (case-lambda
    [(buf amt) (read-bytes! buf (current-input-port) 0 amt)]
    [(buf amt port) (read-bytes! buf port 0 amt)]))

;;@doc
;; Reads *end* - *start* bytes from an input port into a given buffer.
;;
;; (read-bytes! buf [port] [start] [end])
;;
;; * buf : bytes?
;; * port : input-port? = (current-input-port)
;; * start : (and positive? int?) = 0
;; * end : (and positive? int?) = (bytes-length buf)
(define read-bytes!
  (case-lambda
    [(buf) (read-bytes! buf (current-input-port) 0 (bytes-length buf))]
    [(buf port) (read-bytes! buf port 0 (bytes-length buf))]
    [(buf port start) (read-bytes! buf port start (bytes-length buf))]
    [(buf port start end)
     (if (#%custom-port? port)
         (#%custom-read-bytes! buf port start end)
         (#%read-bytes! buf port start end))]))

;;@doc
;; Alias of `read-bytes!`.
(define read-bytevector! read-bytes!)

;;@doc
;; Writes a single byte to an output port.
;;
;; (write-byte b [port])
;;
;; * b : byte?
;; * port : output-port? = (current-output-port)
(define write-byte
  (case-lambda
    [(byte) (write-byte byte (current-output-port))]
    [(byte port)
     (#%write-byte byte port)
     (#%custom-drain! port)]))

;;@doc
;; Alias of `write-byte`.
(define write-u8 write-byte)

;;@doc
;; Writes the bytes of `buf` from `start` up to `end` into an output port, and
;; returns how many bytes were written.
;;
;; (write-bytes buf [port start end]) -> int?
;;
;; * buf : bytes?
;; * port : output-port? = (current-output-port)
;; * start : int? = 0
;; * end : int? = (bytes-length buf)
(define write-bytes
  (case-lambda
    [(bytes) (write-bytes bytes (current-output-port))]
    [(bytes port) (let ([written (#%write-bytes bytes port)]) (#%custom-drain! port) written)]
    [(bytes port start) (let ([written (#%write-bytes bytes port start)]) (#%custom-drain! port) written)]
    [(bytes port start end) (let ([written (#%write-bytes bytes port start end)]) (#%custom-drain! port) written)]))

;;@doc
;; Alias of `write-bytes`.
(define write-bytevector write-bytes)

;;@doc
;; Reads the next character from an input port.
;;
;; (read-char [port]) -> char?
;;
;; * port : input-port? = (current-input-port)
(define read-char
  (input-port-case port (reading-usually char? port #%read-char)))

;;@doc
;; Peeks the next character from an input port.
;;
;; (peek-char [port]) -> char?
;;
;; * port : input-port? = (current-input-port)
(define peek-char
  (input-port-case port (reading-usually char? port #%peek-char)))

;;@doc
;; Calls the given *proc* with the *port*.
;; If *proc* returns, then the port will be closed and the return value of *proc* returned.
;;
;; (call-with-port port proc) -> any/c
;;
;; - port : port?
;; - proc : procedure?
(define (call-with-port port proc)
  (let ([ret (proc port)])
    (close-port port)
    ret))

;;@doc
;; Calls the given *proc* with an output port obtained opening *file*.
;; If *proc* returns, then the temporary port will be closed and the return value of *proc* returned.
;;
;; (call-with-output-file file proc) -> any/c
;;
;; - file : string?
;; - proc : procedure?
(define (call-with-output-file file proc #:exists [exists 'error])
  (call-with-port (open-output-file file #:exists exists) proc))

;;@doc
;; Calls the given *proc* with an input port obtained opening *file*.
;; If *proc* returns, then the temporary port will be closed and the return value of *proc* returned.
;;
;; (call-with-input-file file proc) -> any/c
;;
;; - file : string?
;; - proc : procedure?
(define (call-with-input-file file proc)
  (call-with-port (open-input-file file) proc))

;;@doc
;; Similar to `call-with-output-file`, but installs the newly opened port as the `current-output-port` instead of passing it as an argument.
;; If *thunk* returns, then the temporary port will be closed and the return value of *thunk* returned.
;;
;; (with-output-to-file file proc) > any/c
;;
;; - file : string?
;; - thunk : procedure?
(define (with-output-to-file file thunk #:exists [exists 'error])
  (call-with-output-file file
                         (lambda (port)
                           (parameterize ([current-output-port port])
                             (thunk)))
                         #:exists exists))

;;@doc
;; Similar to `call-with-input-file`, but installs the newly opened port as the `current-input-port` instead of passing it as an argument.
;; If *thunk* returns, then the temporary port will be closed and the return value of *thunk* returned.
;;
;; (with-input-from-file file proc) > any/c
;;
;; - file : string?
;; - thunk : procedure?
(define (with-input-from-file file thunk)
  (call-with-input-file file
                        (lambda (port)
                          (parameterize ([current-input-port port])
                            (thunk)))))

;;@doc
;; Calls the given *proc* with an output string port created with `open-output-string`.
;; If *proc* returns, then the content from the string port will be returned.
;;
;; (call-with-output-string proc) -> string?
;;
;; - proc : procedure?
(define (call-with-output-string proc)
  (define output-string (open-output-string))
  (proc output-string)
  (get-output-string output-string))

;;@doc
;; Calls the given *proc* with an input string port created by opening the given *string* with `open-input-string`.
;; If *proc* returns, then the return value of *proc* returned.
;;
;; (call-with-input-string proc) -> any/c
;;
;; - proc : procedure?
(define (call-with-input-string string proc)
  (call-with-port (open-input-string string) proc))

;;@doc
;; Similar to `call-with-output-string`, but installs the newly opened port as the `current-input-port` instead of passing it as an argument.
;; If *thunk* returns, then the content from the string port will be returned.
;;
;; (with-output-to-string thunk) -> string?
;;
;; - thunk : procedure?
(define (with-output-to-string thunk)
  (call-with-output-string (lambda (port)
                             (parameterize ([current-output-port port])
                               (thunk)))))

;;@doc
;; Similar to `call-with-output-string`, but installs the newly opened port as the `current-input-port` instead of passing it as an argument.
;; If *thunk* returns, then the return value of *thunk* returned.
;;
;; (with-input-from-string string thunk) -> any/c
;;
;; - string : string?
;; - thunk : procedure?
(define (with-input-from-string string thunk)
  (call-with-input-string string
                          (lambda (port)
                            (parameterize ([current-input-port port])
                              (thunk)))))
