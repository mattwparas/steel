;; The `steel-crypto` dylib, when it is installed: native code for what
;; `cogs/crypto` and `cogs/zip` otherwise do in Steel. Nothing here fails
;; when the dylib is missing; `(native-crypto?)` says whether it is there.
;;
;; To install it:  cd libs/steel-crypto && cargo steel-lib
(provide native-crypto?
         native-function)

;; #f until looked for, then 'missing or 'loaded
(define state (box #f))

(define (load!)
  (unless (unbox state)
    (set-box! state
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
;; Whether the `steel-crypto` dylib is installed. Looked for once.
(define (native-crypto?)
  (load!)
  (equal? (unbox state) 'loaded))

;; The dylib's functions by name, each fetched once
(define found (box (hash)))

;;@doc
;; One of the dylib's functions by name, such as `'native-inflate`, or #f
;; when the dylib is not installed.
(define (native-function name)
  (cond
    [(not (native-crypto?)) #f]
    [(hash-contains? (unbox found) name) (hash-ref (unbox found) name)]
    [else
     (let ([function (eval name)])
       (set-box! found (hash-insert (unbox found) name function))
       function)]))
