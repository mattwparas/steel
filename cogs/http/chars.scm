(provide every-char?
         digits?)

(define (every-char? str ok?)
  (define length (string-length str))
  (let loop ([i 0])
    (or (= i length) (and (ok? (string-ref str i)) (loop (+ i 1))))))

;; Whether `str` is one or more ascii digits
(define (digits? str)
  (and (not (equal? str ""))
       (every-char? str (lambda (char) (and (char>=? char #\0) (char<=? char #\9))))))
