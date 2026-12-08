(define (message-of thunk)
  (with-handler (lambda (err) (error-object-message err)) (thunk)))

(assert! (equal? "plain" (message-of (lambda () (error "plain")))))
(assert! (equal? "say \"hi\" a\\b" (message-of (lambda () (error "say \"hi\" a\\b")))))
(assert! (equal? "value: 10 sym" (message-of (lambda () (error "value:" 10 'sym)))))

;; Raising the message of a caught error again keeps it unchanged
(define m (message-of (lambda () (error "say \"hi\""))))
(assert! (equal? m (message-of (lambda () (error m)))))
