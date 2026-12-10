;; Bytevectors as buffers: bytes-resize!, bytes-append!, bytes-index and
;; bytes-search. The searches are checked against a byte-at-a-time search
;; written here, over inputs from a small alphabet so that partial matches
;; are common.
(define (attempt thunk)
  (with-handler (lambda (e) 'error) (thunk)))
(define (check name expected value)
  (unless (equal? expected value)
    (error "buffer operation differs:" name expected value)))

;; bytes-resize!

(define b (bytes 1 2 3))
(bytes-resize! b 5 9)
(check "grow with fill" (bytes 1 2 3 9 9) b)
(bytes-resize! b 7)
(check "grow with zeros" (bytes 1 2 3 9 9 0 0) b)
(bytes-resize! b 2)
(check "shrink" (bytes 1 2) b)
(bytes-resize! b 2)
(check "same length" (bytes 1 2) b)
(check "past the new end" 'error (attempt (lambda () (bytes-ref b 2))))
(bytes-resize! b 0)
(check "empty" (bytes) b)
(bytes-push! b 4)
(check "push after resize" (bytes 4) b)

(define big (make-bytes 100000 7))
(bytes-resize! big 3)
(check "shrink a big one" (bytes 7 7 7) big)
(bytes-resize! big 100000 1)
(check "grow it again" (list 7 7 7 1 1) (list (bytes-ref big 0) (bytes-ref big 2) (bytes-ref big 2)
                                              (bytes-ref big 3) (bytes-ref big 99999)))

(check "fill too big" 'error (attempt (lambda () (bytes-resize! b 4 256))))
(check "fill not a byte" 'error (attempt (lambda () (bytes-resize! b 4 1.0))))
(check "negative length" 'error (attempt (lambda () (bytes-resize! b -1))))
(check "too many arguments" 'error (attempt (lambda () (bytes-resize! b 4 0 0))))
(check "failed resizes change nothing" (bytes 4) b)

;; bytes-append!

(define buffer (bytes))
(bytes-append! buffer (bytes 1 2))
(bytes-append! buffer (bytes 3 4 5 6) 1)
(bytes-append! buffer (bytes 7 8 9) 1 2)
(bytes-append! buffer (bytes))
(check "appends" (bytes 1 2 4 5 6 8) buffer)
(bytes-append! buffer buffer)
(check "itself" (bytes 1 2 4 5 6 8 1 2 4 5 6 8) buffer)
(bytes-append! buffer buffer 10)
(check "its own end" (bytes 1 2 4 5 6 8 1 2 4 5 6 8 6 8) buffer)
(define before (bytes-copy buffer))
(check "end too big" 'error (attempt (lambda () (bytes-append! buffer (bytes 1 2) 0 3))))
(check "start after end" 'error (attempt (lambda () (bytes-append! buffer (bytes 1 2) 2 1))))
(check "negative start" 'error (attempt (lambda () (bytes-append! buffer (bytes 1 2) -1))))
(check "not a bytevector" 'error (attempt (lambda () (bytes-append! buffer (list 1 2)))))
(check "failed appends change nothing" before buffer)

;; bytes-index and bytes-search, by hand

(define text (string->bytes "Host: x\r\n\r\nbody\r\n"))
(check "index" 4 (bytes-index text (char->integer #\:)))
(check "index from" 9 (bytes-index text 13 8))
(check "index before end" #f (bytes-index text 13 0 7))
(check "index missing" #f (bytes-index text 0))
(check "search" 7 (bytes-search text (string->bytes "\r\n\r\n")))
(check "search from" 15 (bytes-search text (string->bytes "\r\n") 10))
(check "search across end" #f (bytes-search text (string->bytes "\r\n\r\n") 0 10))
(check "search a byte" 5 (bytes-search text 32))
(check "empty pattern" 3 (bytes-search text (bytes) 3))
(check "pattern too long" #f (bytes-search (bytes 1 2) (bytes 1 2 3)))
(check "itself" 0 (bytes-search text text))
(check "itself, later" #f (bytes-search text text 1))
(check "empty range" #f (bytes-index text 72 3 3))
(check "end too big" 'error (attempt (lambda () (bytes-search text 1 0 100))))
(check "start after end" 'error (attempt (lambda () (bytes-index text 1 5 4))))
(check "not a byte" 'error (attempt (lambda () (bytes-index text 256))))
(check "not a pattern" 'error (attempt (lambda () (bytes-search text "Host"))))
(check "negative start" 'error (attempt (lambda () (bytes-index text 1 -1))))

;; bytes-index and bytes-search against a reference

(define (reference-search haystack pattern start end)
  (define n (bytes-length pattern))
  (let loop ([i start])
    (cond
      [(> (+ i n) end) #f]
      [(let match ([k 0])
         (or (= k n)
             (and (= (bytes-ref haystack (+ i k)) (bytes-ref pattern k))
                  (match (+ k 1)))))
       i]
      [else (loop (+ i 1))])))

(define seed 12345)
(define (random-below n)
  (set! seed (modulo (+ (* seed 1103515245) 12345) 2147483648))
  (modulo (quotient seed 65536) n))
(define (random-bytes length alphabet)
  (let ([b (make-bytes length 0)])
    (let loop ([i 0])
      (when (< i length)
        (bytes-set! b i (random-below alphabet))
        (loop (+ i 1))))
    b))

(define (search-cases)
  (let loop ([round 0])
    (when (< round 3000)
      (let* ([haystack (random-bytes (random-below 80) 3)]
             [length (bytes-length haystack)]
             [pattern (random-bytes (random-below 6) 3)]
             [start (random-below (+ length 1))]
             [end (+ start (random-below (+ (- length start) 1)))]
             [byte (random-below 4)])
        (check (list "search" haystack pattern start end)
               (reference-search haystack pattern start end)
               (bytes-search haystack pattern start end))
        (check (list "index" haystack byte start end)
               (reference-search haystack (bytes byte) start end)
               (bytes-index haystack byte start end))
        (check (list "whole" haystack pattern)
               (reference-search haystack pattern 0 length)
               (bytes-search haystack pattern)))
      (loop (+ round 1)))))

(search-cases)
