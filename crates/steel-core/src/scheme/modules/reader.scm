(require-builtin #%private/steel/reader as reader.)
(require "#%private/steel/ports")

(provide read
         read-syntax-object)

(define (read . port)
  (reader.#%intern (#%refilling (if (null? port)
                                    (current-input-port)
                                    (car port))
                                reader.reader-read-one)))

(define (read-syntax-object . port)
  (#%refilling (if (null? port)
                   (current-input-port)
                   (car port))
               reader.reader-read-one-syntax-object))
