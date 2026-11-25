;; A keyword the function doesn't take, or one given twice, is an error, as in Racket
(define (message thunk)
  (with-handler (lambda (e) (error-object-message e)) (thunk)))

(define (f x #:foo [foo 1] #:bar [bar 2])
  (list x foo bar))

(assert! (equal? (f 0 #:foo 10) '(0 10 2)))
(assert! (equal? (f 0 #:bar 5 #:foo 6) '(0 6 5)))
(assert! (equal? (message (lambda () (f 0 #:fooo 10)))
                 "f: procedure does not expect an argument with given keyword: #:fooo"))
(assert! (equal? (message (lambda () (f 0 #:foo 1 #:foo 2)))
                 "f: duplicate keyword in arguments: #:foo"))

;; Through a variable, so the call isn't known when compiling
(define g (if (> (length (list 1 2)) 1) f car))
(assert! (equal? (message (lambda () (g 0 #:baz 1)))
                 "f: procedure does not expect an argument with given keyword: #:baz"))

(define (opt x [y 2])
  (list x y))
(assert! (equal? (opt 1) '(1 2)))
(assert! (equal? (message (lambda () (opt 1 #:y 3)))
                 "opt: procedure does not expect an argument with given keyword: #:y"))

(define (with-rest #:k [k 0] . rest)
  (list k rest))
(assert! (equal? (with-rest #:k 1 2 3) '(1 (2 3))))
(assert! (equal? (message (lambda () (with-rest #:q 1 2)))
                 "with-rest: procedure does not expect an argument with given keyword: #:q"))

;; A quoted keyword is a keyword value, so it's a positional argument
(define (two a [b 'none] #:k [k 0])
  (list a b k))
(assert! (equal? (two 1 '#:k) '(1 #:k 0)))
(assert! (equal? (two '#:k 2 #:k 3) '(#:k 2 3)))
(define (first-of . xs) (car xs))
(assert! (keyword? (first-of '#:k)))
(assert! (not (symbol? (first-of '#:k))))

;; Keyword arguments aren't part of the rest list, as in Racket
(define (keys-and-rest #:k [k 0] . rest)
  (list k rest))
(assert! (equal? (keys-and-rest 1 #:k 2 3) '(2 (1 3))))
(assert! (equal? (keys-and-rest 1 '#:k 3) '(0 (1 #:k 3))))

;; Through apply, the keyword is still a keyword
(define (call f . args)
  (apply f args))
(assert! (equal? (call two 1 #:k 5) '(1 none 5)))
(assert! (equal? (message (lambda () (call two 1 #:kk 5)))
                 "two: procedure does not expect an argument with given keyword: #:kk"))


;; Onto the tail of a list, and after serializing
(assert! (equal? (apply list 0 (cdr (list 9 8 1))) '(0 8 1)))
(define (args . xs) xs)
(assert! (equal? (apply two 1 (cdr (args 9 #:k 5))) '(1 none 5)))
(define round-tripped (deserialize-value (serialize-value (args #:k 7))))
(assert! (equal? (apply two 1 round-tripped) '(1 none 7)))

;; Keywords can come before the positional arguments
(define (leading a #:k [k 1] . r) (list a k r))
(assert! (equal? (leading #:k 2 1 3) '(1 2 (3))))
(define (fixed a #:k [k 1]) (list a k))
(assert! (equal? (fixed #:k 2 1) '(1 2)))

;; Keywords are values of their own, as in Racket: the symbol spelled `#:k` is another value
(assert! (keyword? '#:k))
(assert! (not (symbol? '#:k)))
(assert! (symbol? (string->symbol "#:k")))
(assert! (not (keyword? (string->symbol "#:k"))))
(assert! (not (equal? '#:k (string->symbol "#:k"))))
(assert! (eq? '#:k (string->keyword "k")))
(assert! (equal? (keyword->string '#:apple) "apple"))
(assert! (keyword<? '#:a '#:b '#:c))
(assert! (not (keyword<? '#:b '#:a)))
(assert! (equal? (hash-ref (hash '#:a 1) (string->keyword "a")) 1))
(assert! (equal? (let ([p (open-output-string)]) (write (list (quote #:k) (string->symbol "#:k")) p) (get-output-string p)) "(#:k |#:k|)"))
(assert! (identifier? (datum->syntax #'x (string->symbol "#:k"))))
(assert! (not (identifier? #'#:k)))
(assert! (keyword? (syntax-e #'#:k)))
(assert! (keyword? (syntax->datum (datum->syntax #'x '#:k))))
(define (keyword-of x) (keyword? x))
(assert! (keyword-of (car (deserialize-value (serialize-value (list '#:k))))))
(assert! (equal? (match '(#:k 1) [(list #:k n) n]) 1))
(define (round-trip v)
  (let ([p (open-output-string)])
    (write v p)
    (read (open-input-string (get-output-string p)))))
(assert! (equal? (round-trip (string->symbol "#:a|b")) (string->symbol "#:a|b")))
(assert! (equal? (round-trip (string->symbol "#:a\\b")) (string->symbol "#:a\\b")))
(assert! (symbol? (round-trip (string->symbol "#:k"))))
(assert! (keyword? (round-trip '#:k)))
(for-each (lambda (name)
            (assert! (equal? (round-trip (string->symbol name)) (string->symbol name))))
          (list "a b" "a|b" "12" "nan" "" "." "x;y" "-" "1+" "1/2" "+inf.0" "#t" "#false" "1+2i"))
