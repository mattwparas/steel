(require "sha256.scm")
(require "native.scm")

(provide password-hash
         password-verify
         password-rounds
         password-native?
         random-bytes
         bytes-same?
         *password-rounds*)

;;@doc
;; How many rounds `password-hash` uses for the hash it makes in Steel,
;; unless told otherwise. This is about a second of work. 600,000 is what is
;; usually advised for PBKDF2, and the native hash is the stronger one where
;; the `steel-crypto` dylib can be installed.
(define *password-rounds* 100000)

;; The most rounds `password-verify` will do for a stored hash, so that a
;; hash someone else wrote can't hold the caller for as long as it likes
(define MOST-ROUNDS 10000000)

(define SALT-BYTES 16)
(define HASH-BYTES 32)
(define NAME "pbkdf2-sha256")

;;@doc
;; `count` bytes from the operating system's random source, for salts and
;; tokens. Without the dylib it reads `/dev/urandom`, so it then works on
;; Unix only.
;;
;; (random-bytes count) -> bytes?
(define (random-bytes count)
  (unless (and (int? count) (>= count 0))
    (error "random-bytes: expects how many bytes, found:" count))
  (cond
    [(equal? count 0) (bytes)]
    [(native-crypto?) ((native-function 'native-random-bytes) count)]
    [else
     (let* ([source (with-handler (lambda (err)
                                    (error "random-bytes: could not open /dev/urandom, the system's random source"))
                                  (open-input-file "/dev/urandom"))]
            [got (read-bytes count source)])
       (close-input-port source)
       (unless (and (bytes? got) (equal? (bytes-length got) count))
         (error "random-bytes: the system's random source gave too few bytes"))
       got)]))

;;@doc
;; Whether two byte vectors hold the same bytes. Unlike `equal?` it looks at
;; every byte whatever it finds, so how long it takes says nothing about
;; where they differ. For comparing hashes and tokens.
;;
;; (bytes-same? a b) -> bool?
(define (bytes-same? a b)
  (and (bytes? a)
       (bytes? b)
       (equal? (bytes-length a) (bytes-length b))
       (let loop ([i 0] [differ 0])
         (if (< i (bytes-length a))
             (loop (+ i 1) (bitwise-ior differ (bitwise-xor (bytes-ref a i) (bytes-ref b i))))
             (equal? differ 0)))))

(define (as-password who value)
  (cond
    [(string? value) (string->bytes value)]
    [(bytes? value) value]
    [else (error who ": expects the password as a string or bytes, found:" value)]))

;;@doc
;; The line to store for a password. Hashing the same password twice gives
;; two different lines, since each has a salt of its own.
;;
;; With the `steel-crypto` dylib installed the line is Argon2id, made in
;; native code, and `rounds` is not used. Without it, or with `native` as
;; #false, it is PBKDF2 made in Steel.
;;
;; (password-hash password [#:rounds rounds] [#:native native]) -> string?
;;
;; * password : (or/c string? bytes?) - with the dylib, a string
;; * rounds : int? = *password-rounds*
;; * native : bool? = whether the dylib is installed
;;
;; # Examples
;;
;; ```scheme
;; (define stored (password-hash "correct horse"))
;; (password-verify "correct horse" stored) ;; => #t
;; (password-verify "wrong" stored) ;; => #f
;; ```
(define (password-hash password #:rounds [rounds *password-rounds*] #:native [native (native-crypto?)])
  (unless (and (int? rounds) (>= rounds 1) (<= rounds MOST-ROUNDS))
    (error "password-hash: rounds is a number from 1 to" MOST-ROUNDS "- found:" rounds))
  (cond
    [native
     (unless (native-crypto?)
       (error "password-hash: the steel-crypto dylib is not installed"))
     ((native-function 'native-password-hash) (as-text "password-hash" password))]
    [else
     (let* ([salt (random-bytes SALT-BYTES)]
            [hash (pbkdf2-hmac-sha256 (as-password "password-hash" password) salt rounds HASH-BYTES)])
       (string-append NAME "$" (int->string rounds) "$" (bytes->hex salt) "$" (bytes->hex hash)))]))

;; A password as text, which is what the dylib takes
(define (as-text who value)
  (cond
    [(string? value) value]
    [(bytes? value)
     (with-handler (lambda (err) (error who ": with the dylib, a password has to be text"))
                   (bytes->string/utf8 value))]
    [else (error who ": expects the password as a string or bytes, found:" value)]))

;;@doc
;; Whether a stored line is the native kind, Argon2id. A server that has
;; the dylib can hash a password again at the next login when this is #f.
;;
;; (password-native? stored) -> bool?
(define (password-native? stored)
  (and (string? stored) (starts-with? stored "$argon2")))

;; The rounds, salt and hash of a stored line, or #f if it is not one
(define (parse-stored stored)
  (define parts (and (string? stored) (split-many stored "$")))
  (and parts
       (equal? (length parts) 4)
       (equal? (car parts) NAME)
       (let ([rounds (and (all-digits? (list-ref parts 1)) (string->number (list-ref parts 1)))]
             [salt (hex->bytes (list-ref parts 2))]
             [hash (hex->bytes (list-ref parts 3))])
         ;; The work is the rounds times the length of the hash, so a line
         ;; with a longer hash than `password-hash` makes is not one
         (and (int? rounds)
              (>= rounds 1)
              (<= rounds MOST-ROUNDS)
              salt
              hash
              (equal? (bytes-length hash) HASH-BYTES)
              (list rounds salt hash)))))

;; Whether `text` is one or more of the digits 0 to 9
(define (all-digits? text)
  (define (digits-from? index)
    (or (equal? index (string-length text))
        (and (char-digit? (string-ref text index)) (digits-from? (+ index 1)))))
  (and (> (string-length text) 0) (digits-from? 0)))

;;@doc
;; Whether a password is the one a stored line was made from, whichever of
;; the two kinds the line is. A line that `password-hash` did not make is
;; #f, not an error.
;;
;; A native line can only be checked with the dylib installed. Without it
;; that is an error and not #f, so that a server which has lost its dylib
;; says so, where #f would tell every user their password was wrong.
;;
;; (password-verify password stored) -> bool?
(define (password-verify password stored)
  (define parts (parse-stored stored))
  (if (password-native? stored)
      (if (native-crypto?)
          ((native-function 'native-password-verify) (as-text "password-verify" password) stored)
          (error "password-verify: this line was made with the steel-crypto dylib, which is not installed"))
  (and parts
       (bytes-same? (pbkdf2-hmac-sha256 (as-password "password-verify" password)
                                        (list-ref parts 1)
                                        (car parts)
                                        (bytes-length (list-ref parts 2)))
                    (list-ref parts 2)))))

;;@doc
;; How many rounds a stored line was made with, or #f if it is not one. A
;; server that raises its rounds can hash a password again at the next
;; login when this is lower than it wants.
;;
;; (password-rounds stored) -> (or/c int? #f)
(define (password-rounds stored)
  (define parts (parse-stored stored))
  (and parts (car parts)))
