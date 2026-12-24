(require "sha256.scm")
(require "password.scm")
(require "native.scm")
(require "steel/tests/unit-test.scm"
         (for-syntax "steel/tests/unit-test.scm"))

(define __crypto-module 'crypto-module)

(provide __crypto-module)

(define (errors? thunk)
  (with-handler (lambda (err) #t)
                (begin
                  (thunk)
                  #f)))

(define stored (password-hash "correct horse" #:rounds 50 #:native #f))

;; What a thunk's error says, or #f if it raised none
(define (error-of thunk)
  (with-handler (lambda (err) (trim (to-string (error-object-message err))))
                (begin
                  (thunk)
                  #f)))

;; A line the dylib made, kept here so that a run without the dylib can
;; still be asked about one
(define native-line "$argon2id$v=19$m=19456,t=2,p=1$KKrqRb6rStL3OqLW5+AoKQ$SX/D8b+kQU6kgEdzJAvhXlLjUZQkmqb8VCRmXYzRm3E")

(test-module
 "crypto-tests"
 (check-equal? "sha256 of nothing"
               "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
               (sha256-hex ""))
 (check-equal? "sha256 of abc"
               "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
               (sha256-hex "abc"))
 (check-equal? "sha256 of 56 bytes, which pads into a second block"
               "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
               (sha256-hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))
 (check-equal? "sha256 at each length around a block's end"
               (list "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318" "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a" "7d3e74a05d7db15bce4ad9ec0658ea98e3f06eeecf16b4c6fff2da457ddc2f34" "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb" "635361c48bb9eab14198e76ea8ab7f1a41685d6ad62aa9146d301d4f17eb0ae0" "31eba51c313a5c08226adf18d4a359cfdfd8d2e816b13f4af952f7ea6584dcfb" "2f3d335432c70b580af0e8e1b3674a7c020d683aa5f73aaaedfdc55af904c21c")
               (map (lambda (n) (sha256-hex (make-bytes n 97))) (list 55 56 63 64 65 119 120)))
 (check-equal? "sha256 of 100,000 bytes"
               "6d1cf22d7cc09b085dfc25ee1a1f3ae0265804c607bc2074ad253bcc82fd81ee"
               (sha256-hex (make-bytes 100000 97)))
 (check-equal? "sha256 of bytes is 32 bytes" 32 (bytes-length (sha256 (bytes 0 255 1))))
 (check-equal? "hex both ways"
               (list "00ff10ab" (bytes 0 255 16 171) (bytes 171) #f #f)
               (list (bytes->hex (bytes 0 255 16 171)) (hex->bytes "00ff10ab") (hex->bytes "AB") (hex->bytes "abc") (hex->bytes "zz")))
 (check-equal? "hmac, RFC 4231 case 1"
               "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
               (bytes->hex (hmac-sha256 (make-bytes 20 #x0b) "Hi There")))
 (check-equal? "hmac, RFC 4231 case 2"
               "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
               (bytes->hex (hmac-sha256 "Jefe" "what do ya want for nothing?")))
 (check-equal? "hmac with a key longer than a block, RFC 4231 case 6"
               "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54"
               (bytes->hex (hmac-sha256 (make-bytes 131 #xaa) "Test Using Larger Than Block-Size Key - Hash Key First")))
 (check-equal? "hmac of a message longer than a block"
               "490bee35cd1811c14d45ee2954c98a0b7149a17a63f81a55d9cbb1c198eaae95"
               (bytes->hex (hmac-sha256 "key" (make-bytes 200 109))))
 (check-equal? "pbkdf2, one round"
               "120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b"
               (bytes->hex (pbkdf2-hmac-sha256 "password" "salt" 1)))
 (check-equal? "pbkdf2, two rounds"
               "ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43"
               (bytes->hex (pbkdf2-hmac-sha256 "password" "salt" 2)))
 (check-equal? "pbkdf2, 4096 rounds"
               "c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a"
               (bytes->hex (pbkdf2-hmac-sha256 "password" "salt" 4096)))
 (check-equal? "pbkdf2, a key longer than one hash"
               "348c89dbcbd32b2f32d814b8116e84cf2b17347ebc1800181c4e2a1fb8dd53e1c635518c7dac47e9"
               (bytes->hex (pbkdf2-hmac-sha256 "passwordPASSWORDpassword" "saltSALTsaltSALTsaltSALTsaltSALTsalt" 4096 40)))
 (check-equal? "pbkdf2 refuses no rounds" #t (errors? (lambda () (pbkdf2-hmac-sha256 "p" "s" 0))))
 (check-equal? "bytes-same?"
               (list #t #f #f #f #t)
               (list (bytes-same? (bytes 1 2 3) (bytes 1 2 3))
                     (bytes-same? (bytes 1 2 3) (bytes 1 2 4))
                     (bytes-same? (bytes 1 2 3) (bytes 1 2))
                     (bytes-same? (bytes 1) "a")
                     (bytes-same? (bytes) (bytes))))
 (check-equal? "random bytes are as many as asked for, and differ"
               (list 16 0 #f)
               (list (bytes-length (random-bytes 16)) (bytes-length (random-bytes 0)) (equal? (random-bytes 16) (random-bytes 16))))
 (check-equal? "a stored password says how it was made"
               (list "pbkdf2-sha256" "50" 32 64 50)
               (let ([parts (split-many stored "$")])
                 (list (car parts)
                       (list-ref parts 1)
                       (string-length (list-ref parts 2))
                       (string-length (list-ref parts 3))
                       (password-rounds stored))))
 (check-equal? "the right password, the wrong one, and one that differs in case"
               (list #t #f #f)
               (list (password-verify "correct horse" stored)
                     (password-verify "wrong" stored)
                     (password-verify "Correct horse" stored)))
 (check-equal? "the same password hashed twice is two lines"
               #f
               (equal? stored (password-hash "correct horse" #:rounds 50 #:native #f)))
 (check-equal? "which kind a line is"
               (list #f #t #f)
               (list (password-native? stored) (password-native? native-line) (password-native? 42)))
 (check-equal? "password-hash makes the native kind when the dylib is there"
               (native-crypto?)
               (password-native? (password-hash "correct horse" #:rounds 50)))
 (check-equal? "a native line checks with the dylib, and is an error without it"
               (if (native-crypto?)
                   (list #t #f)
                   (list "error" "error"))
               (map (lambda (password)
                      (with-handler (lambda (err) "error") (password-verify password native-line)))
                    (list "correct horse" "wrong")))
 (check-equal? "a line made now checks against its own password only"
               (list #t #f)
               (let ([line (password-hash "a new one" #:rounds 50)])
                 (list (password-verify "a new one" line) (password-verify "another" line))))
 (check-equal? "asking for the native kind without the dylib is an error"
               (not (native-crypto?))
               (string? (error-of (lambda () (password-hash "p" #:native #t)))))
 (check-equal? "a Steel line still checks with the dylib there"
               #t
               (password-verify "correct horse" stored))
 (check-equal? "a line made elsewhere with the same recipe is accepted"
               #t
               (password-verify "password"
                                "pbkdf2-sha256$4096$73616c74$c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a"))
 (check-equal? "what is not a stored line is #f, not an error"
               (list #f #f #f #f #f #f #f)
               (map (lambda (line) (password-verify "password" line))
                    (list ""
                          "password"
                          42
                          "md5$1$73616c74$00"
                          "pbkdf2-sha256$0$73616c74$c5e478d5"
                          "pbkdf2-sha256$99999999999$73616c74$c5e478d5"
                          "pbkdf2-sha256$4096$zz$c5e478d5")))
 (check-equal? "a hash of another length is not a stored line"
               (list #f #f #f)
               (list (password-verify "password" "pbkdf2-sha256$4096$73616c74$c5")
                     (password-rounds "pbkdf2-sha256$4096$73616c74$c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a00")
                     (password-rounds "pbkdf2-sha256$4096$73616c74$c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa9813")))
 (check-equal? "rounds are written in digits"
               (list 4096 #f #f #f #f)
               (map (lambda (rounds)
                      (password-rounds (string-append "pbkdf2-sha256$" rounds "$73616c74$c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a")))
                    (list "4096" "#x1000" "+4096" "4096/1" "4e3")))
 (check-equal? "password-hash refuses no rounds" #t (errors? (lambda () (password-hash "p" #:rounds 0))))
 (check-equal? "a native line that is not one is #f"
               (if (native-crypto?) #f "error")
               (with-handler (lambda (err) "error") (password-verify "p" "$argon2id$not-a-line"))))
