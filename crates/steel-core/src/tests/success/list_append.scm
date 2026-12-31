(define (assert-equal! expected actual)
  (unless (equal? expected actual)
    (error "expected value" expected "but got" actual)))

;; empty
(assert-equal! (append) '())
;; proper lists
(assert-equal! (append '(x) '(y) '(z)) '(x y z))
(assert-equal! (append '(a) '() '(b c d)) '(a b c d))
(assert-equal! (append '(a (b)) '((c))) '(a (b) (c)))
;; improper lists
(assert-equal! (append 'a) 'a)
(assert-equal! (append '() 'a) 'a)
(assert-equal! (append '(a b) '(c . d)) '(a b c . d))
(assert-equal! (append '(a b) '() '(c) 'd) '(a b c . d))

;; Appending many lists preserves order, including empty and multi-node inputs.
(define chunks (map list (range 0 4096)))
(assert-equal! (range 0 4096) (apply append chunks))
(assert-equal! '() (append '() '() '()))

(define long-list (range 0 100))
(define tail-list (list-tail long-list 7))
(assert-equal! (range 0 100)
               (append (take long-list 7) '() tail-list '()))
(assert-equal! (range 0 100) long-list)
(assert-equal! (range 7 100) tail-list)
