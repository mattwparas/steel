(provide every-char?)

(define (every-char? str ok?)
  (define length (string-length str))
  (let loop ([i 0])
    (or (= i length) (and (ok? (string-ref str i)) (loop (+ i 1))))))
