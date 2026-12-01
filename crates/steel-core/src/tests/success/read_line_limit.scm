;; `read-line*` with a maximum length: a line of at most `max` bytes before its
;; newline comes back as usual, a longer one gives #false and is left unread.

(define port (open-input-string "abc\nabcd\n\nlast"))

(assert! (equal? (read-line* port 3) "abc"))
(assert! (equal? (read-line* port 3) #false))
;; Nothing was taken
(assert! (equal? (read-line* port 4) "abcd"))
(assert! (equal? (read-line* port 0) ""))
(assert! (equal? (read-line* port 4) "last"))
(assert! (eof-object? (read-line* port 4)))

;; Without a limit, as before
(define unlimited (open-input-string "a long line\nnext"))
(assert! (equal? (read-line* unlimited) "a long line"))
(assert! (equal? (read-line* unlimited) "next"))

;; A port made by `make-input-port` is asked for more, as `read-char` asks it
(define (pieces . chunks)
  (define left chunks)
  (make-input-port 'pieces
                   (lambda (buffer)
                     (if (null? left)
                         (eof-object)
                         (let ([chunk (string->bytes (car left))])
                           (set! left (cdr left))
                           (bytes-copy! buffer 0 chunk)
                           (bytes-length chunk))))
                   #f
                   void))

(define custom (pieces "first li" "ne\nsecond" " line is too long\n"))
(assert! (equal? (read-line* custom 10) "first line"))
(assert! (equal? (read-line* custom 10) #false))
(assert! (equal? (read-line* custom) "second line is too long"))

(define custom-unlimited (pieces "one " "two\n"))
(assert! (equal? (read-line* custom-unlimited) "one two"))
