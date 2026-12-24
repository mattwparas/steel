(provide native-crypto?
         native-function)

;; #f until looked for, then 'missing or 'loaded
(define dylib-state (box #f))

(define (load-dylib!)
  (unless (unbox dylib-state)
    (set-box! dylib-state
              (with-handler (lambda (err) 'missing)
                            (eval '(#%require-dylib "libsteel_crypto"
                                                    (only-in native-random-bytes
                                                             native-password-hash
                                                             native-password-verify
                                                             native-password-line?
                                                             native-sha256
                                                             native-crc32
                                                             native-inflate)))
                            'loaded))))

;;@doc
;; Whether the `steel-crypto` dylib is installed. Looked for once. To install
;; it, run `cargo steel-lib` in `libs/steel-crypto`.
(define (native-crypto?)
  (load-dylib!)
  (equal? (unbox dylib-state) 'loaded))

;; The dylib's functions by name, each fetched once
(define functions-found (box (hash)))

;;@doc
;; One of the dylib's functions by name, such as `'native-inflate`, or #f
;; when the dylib is not installed.
(define (native-function name)
  (cond
    [(not (native-crypto?)) #f]
    [(hash-contains? (unbox functions-found) name) (hash-ref (unbox functions-found) name)]
    [else
     (let ([function (eval name)])
       (set-box! functions-found (hash-insert (unbox functions-found) name function))
       function)]))
