;; A tail call to a function from a lambda inside it calls the function. It isn't
;; the function's own loop, which would start the lambda again.

(define (assert-equal! expected actual)
  (unless (equal? expected actual)
    (error "Expected value" expected "but got" actual)))

(define (after-null x env)
  (if (pair? x)
      (after-null (cdr x) env)
      (if (null? x)
          (lambda (y) (after-null (cdr y) env))
          (list x env))))

(assert-equal! '(5 1) ((after-null '(a b) 1) '(a . 5)))

(define (after-null-rest x env)
  (if (pair? x)
      (after-null-rest (cdr x) env)
      (if (null? x)
          (lambda args (after-null-rest (cdr (car args)) env))
          (list x env))))

(assert-equal! '(5 1) ((after-null-rest '(a b) 1) '(a . 5)))

(define (local-function n)
  (define (walk x env)
    (if (pair? x)
        (walk (cdr x) env)
        (if (null? x)
            (lambda (y) (walk (cdr y) env))
            (list x env n))))
  ((walk '(a b) 1) '(a . 5)))

(assert-equal! '(5 1 2) (local-function 2))

(define (lookup x env)
  (cond
    [(null? env) (error "unbound" x)]
    [(eq? (car (car env)) x) (cdr (car env))]
    [else (lookup x (cdr env))]))

(define (ev x env)
  (cond
    [(symbol? x) (lookup x env)]
    [(not (pair? x)) x]
    [(eq? (car x) 'quote) (cadr x)]
    [(eq? (car x) 'if)
     (if (ev (cadr x) env) (ev (list-ref x 2) env) (ev (list-ref x 3) env))]
    [(eq? (car x) 'lambda)
     (lambda args (ev (list-ref x 2) (append (map cons (cadr x) args) env)))]
    [else (apply (ev (car x) env) (map (lambda (y) (ev y env)) (cdr x)))]))

(define base (list (cons '+ +) (cons '- -) (cons '* *) (cons '= =)))

(assert-equal! 7 (ev '((lambda (x) 7) 5) base))
(assert-equal! 6 (ev '((lambda (x) (+ x 1)) 5) base))
(assert-equal! 120
               (ev '((lambda (f n) (f f n))
                     (lambda (f n) (if (= n 0) 1 (* n (f f (- n 1)))))
                     5)
                   base))
