;; SHA-256, HMAC-SHA256 and PBKDF2-HMAC-SHA256, written in Steel.
;;
;; Everything is arithmetic on whole numbers kept below 2^32, so nothing here
;; needs more than the language itself.
(provide sha256
         sha256-hex
         hmac-sha256
         pbkdf2-hmac-sha256
         bytes->hex
         hex->bytes)

(define MASK #xFFFFFFFF)

(define K
  (vector #x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
          #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
          #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
          #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
          #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
          #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
          #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
          #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2))

(define (initial-state)
  (mutable-vector #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))

(define (rotr x n)
  (bitwise-and (bitwise-ior (arithmetic-shift x (- n)) (arithmetic-shift x (- 32 n))) MASK))

;; Mixes the 64 bytes of `block` from `at` into `state`, eight numbers.
;; `w` is 64 numbers of working room, kept by the caller so that hashing a
;; long message, or many short ones, makes no new one each time.
(define (compress! state w block at)
  (let fill ([i 0])
    (when (< i 16)
      (let ([p (+ at (* 4 i))])
        (vector-set! w
                     i
                     (bitwise-ior (arithmetic-shift (bytes-ref block p) 24)
                                  (arithmetic-shift (bytes-ref block (+ p 1)) 16)
                                  (arithmetic-shift (bytes-ref block (+ p 2)) 8)
                                  (bytes-ref block (+ p 3)))))
      (fill (+ i 1))))
  (let extend ([i 16])
    (when (< i 64)
      (let* ([x (vector-ref w (- i 15))]
             [y (vector-ref w (- i 2))]
             [s0 (bitwise-xor (rotr x 7) (rotr x 18) (arithmetic-shift x -3))]
             [s1 (bitwise-xor (rotr y 17) (rotr y 19) (arithmetic-shift y -10))])
        (vector-set! w i (bitwise-and (+ (vector-ref w (- i 16)) s0 (vector-ref w (- i 7)) s1) MASK)))
      (extend (+ i 1))))
  (let round ([i 0]
              [a (vector-ref state 0)]
              [b (vector-ref state 1)]
              [c (vector-ref state 2)]
              [d (vector-ref state 3)]
              [e (vector-ref state 4)]
              [f (vector-ref state 5)]
              [g (vector-ref state 6)]
              [h (vector-ref state 7)])
    (if (< i 64)
        (let* ([s1 (bitwise-xor (rotr e 6) (rotr e 11) (rotr e 25))]
               [ch (bitwise-xor (bitwise-and e f) (bitwise-and (bitwise-xor e MASK) g))]
               [t1 (+ h s1 ch (vector-ref K i) (vector-ref w i))]
               [s0 (bitwise-xor (rotr a 2) (rotr a 13) (rotr a 22))]
               [maj (bitwise-xor (bitwise-and a b) (bitwise-and a c) (bitwise-and b c))])
          (round (+ i 1) (bitwise-and (+ t1 s0 maj) MASK) a b c (bitwise-and (+ d t1) MASK) e f g))
        (begin
          (vector-set! state 0 (bitwise-and (+ (vector-ref state 0) a) MASK))
          (vector-set! state 1 (bitwise-and (+ (vector-ref state 1) b) MASK))
          (vector-set! state 2 (bitwise-and (+ (vector-ref state 2) c) MASK))
          (vector-set! state 3 (bitwise-and (+ (vector-ref state 3) d) MASK))
          (vector-set! state 4 (bitwise-and (+ (vector-ref state 4) e) MASK))
          (vector-set! state 5 (bitwise-and (+ (vector-ref state 5) f) MASK))
          (vector-set! state 6 (bitwise-and (+ (vector-ref state 6) g) MASK))
          (vector-set! state 7 (bitwise-and (+ (vector-ref state 7) h) MASK))))))

;; Writes the eight numbers of `state` into `out` from `at`, high byte first
(define (state->bytes! state out at)
  (let loop ([i 0])
    (when (< i 8)
      (let ([x (vector-ref state i)] [p (+ at (* 4 i))])
        (bytes-set! out p (arithmetic-shift x -24))
        (bytes-set! out (+ p 1) (bitwise-and (arithmetic-shift x -16) 255))
        (bytes-set! out (+ p 2) (bitwise-and (arithmetic-shift x -8) 255))
        (bytes-set! out (+ p 3) (bitwise-and x 255)))
      (loop (+ i 1)))))

;; Writes how many bits a message of `length` bytes is into the last eight
;; bytes of the block ending at `end`
(define (length-bits! block end length)
  (let ([bits (* 8 length)])
    (let loop ([i 0] [rest bits])
      (when (< i 8)
        (bytes-set! block (- end 1 i) (bitwise-and rest 255))
        (loop (+ i 1) (arithmetic-shift rest -8))))))

;; Mixes the rest of a message into `state`: its bytes from `from` (a whole
;; number of blocks from the start of what `state` has seen), then the
;; padding. `seen` is how many bytes went in before `message`.
(define (finish! state w message from seen)
  (define total (+ seen (bytes-length message)))
  (define left (- (bytes-length message) from))
  ;; One block of what is left, a 1 bit and the length, or two if they don't fit
  (define tail (make-bytes (if (< left 56) 64 128) 0))
  (bytes-copy! tail 0 message from (bytes-length message))
  (bytes-set! tail left #x80)
  (length-bits! tail (bytes-length tail) total)
  (compress! state w tail 0)
  (when (> (bytes-length tail) 64)
    (compress! state w tail 64)))

;;@doc
;; The SHA-256 hash of some bytes, as 32 bytes.
;;
;; (sha256 message) -> bytes?
;;
;; * message : (or/c bytes? string?) - a string is hashed as its utf8 bytes
;;
;; # Examples
;;
;; ```scheme
;; (sha256-hex "abc")
;; ;; => "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
;; ```
(define (sha256 message)
  (define input (as-bytes "sha256" message))
  (define state (initial-state))
  (define w (make-vector 64 0))
  (define whole (* 64 (quotient (bytes-length input) 64)))
  (let loop ([at 0])
    (when (< at whole)
      (compress! state w input at)
      (loop (+ at 64))))
  (finish! state w input whole 0)
  (let ([out (make-bytes 32 0)])
    (state->bytes! state out 0)
    out))

;;@doc
;; The SHA-256 hash of some bytes, as 64 hex digits.
(define (sha256-hex message)
  (bytes->hex (sha256 message)))

(define (as-bytes who value)
  (cond
    [(bytes? value) value]
    [(string? value) (string->bytes value)]
    [else (error who ": expects bytes or a string, found:" value)]))

(define HEX "0123456789abcdef")

;;@doc
;; Bytes as hex digits, two for each byte.
(define (bytes->hex bytes)
  (let loop ([i (- (bytes-length bytes) 1)] [out '()])
    (if (< i 0)
        (list->string out)
        (let ([b (bytes-ref bytes i)])
          (loop (- i 1)
                (cons (string-ref HEX (arithmetic-shift b -4)) (cons (string-ref HEX (bitwise-and b 15)) out)))))))

(define (hex-digit c)
  (cond
    [(and (char>=? c #\0) (char<=? c #\9)) (- (char->integer c) 48)]
    [(and (char>=? c #\a) (char<=? c #\f)) (- (char->integer c) 87)]
    [(and (char>=? c #\A) (char<=? c #\F)) (- (char->integer c) 55)]
    [else #f]))

;;@doc
;; The bytes that hex digits stand for, or #f if the text is not an even
;; number of hex digits.
(define (hex->bytes text)
  (define count (string-length text))
  (if (odd? count)
      #f
      (let ([out (make-bytes (quotient count 2) 0)])
        (let loop ([i 0])
          (if (>= i count)
              out
              (let ([high (hex-digit (string-ref text i))] [low (hex-digit (string-ref text (+ i 1)))])
                (if (and high low)
                    (begin
                      (bytes-set! out (quotient i 2) (+ (* 16 high) low))
                      (loop (+ i 2)))
                    #f)))))))

;; The states of the two hashes HMAC makes, each with the key's block
;; already mixed in: every HMAC with that key starts from a copy of them.
(define (hmac-states key)
  (define short
    (if (> (bytes-length key) 64)
        (sha256 key)
        key))
  (define (keyed pad)
    (define block (make-bytes 64 pad))
    (let loop ([i 0])
      (when (< i (bytes-length short))
        (bytes-set! block i (bitwise-xor (bytes-ref short i) pad))
        (loop (+ i 1))))
    (let ([state (initial-state)])
      (compress! state (make-vector 64 0) block 0)
      state))
  (cons (keyed #x36) (keyed #x5c)))

(define (copy-state! to from)
  (let loop ([i 0])
    (when (< i 8)
      (vector-set! to i (vector-ref from i))
      (loop (+ i 1)))))

;;@doc
;; The HMAC-SHA256 of a message under a key, as 32 bytes.
;;
;; (hmac-sha256 key message) -> bytes?
;;
;; * key : (or/c bytes? string?)
;; * message : (or/c bytes? string?)
(define (hmac-sha256 key message)
  (define states (hmac-states (as-bytes "hmac-sha256" key)))
  (define input (as-bytes "hmac-sha256" message))
  (define w (make-vector 64 0))
  (define state (make-vector 8 0))
  (define inner (make-bytes 32 0))
  (define whole (* 64 (quotient (bytes-length input) 64)))
  (copy-state! state (car states))
  (let loop ([at 0])
    (when (< at whole)
      (compress! state w input at)
      (loop (+ at 64))))
  (finish! state w input whole 64)
  (state->bytes! state inner 0)
  (copy-state! state (cdr states))
  (finish! state w inner 0 64)
  (let ([out (make-bytes 32 0)])
    (state->bytes! state out 0)
    out))

;;@doc
;; PBKDF2 with HMAC-SHA256: a key of `length` bytes made from a password and
;; a salt by `iterations` rounds of hashing, so that trying a password costs
;; that much work.
;;
;; (pbkdf2-hmac-sha256 password salt iterations [length]) -> bytes?
;;
;; * password : (or/c bytes? string?)
;; * salt : (or/c bytes? string?)
;; * iterations : int? - at least 1
;; * length : int? = 32
(define (pbkdf2-hmac-sha256 password salt iterations [length 32])
  (unless (and (int? iterations) (>= iterations 1))
    (error "pbkdf2-hmac-sha256: iterations is a number, at least 1, found:" iterations))
  (unless (and (int? length) (>= length 1))
    (error "pbkdf2-hmac-sha256: length is a number, at least 1, found:" length))
  (define key (as-bytes "pbkdf2-hmac-sha256" password))
  (define salt-bytes (as-bytes "pbkdf2-hmac-sha256" salt))
  (define states (hmac-states key))
  (define w (make-vector 64 0))
  (define state (make-vector 8 0))
  ;; Every round after the first is the HMAC of 32 bytes: one block for each
  ;; of its two hashes, the 32 bytes, a 1 bit and the length of 64 + 32 bytes.
  (define block (make-bytes 64 0))
  (bytes-set! block 32 #x80)
  (length-bits! block 64 96)
  (define (round!)
    (copy-state! state (car states))
    (compress! state w block 0)
    (state->bytes! state block 0)
    (copy-state! state (cdr states))
    (compress! state w block 0)
    (state->bytes! state block 0))
  (define out (make-bytes length 0))
  (let part ([index 1] [made 0])
    (when (< made length)
      (let* ([counter (bytes (bitwise-and (arithmetic-shift index -24) 255)
                             (bitwise-and (arithmetic-shift index -16) 255)
                             (bitwise-and (arithmetic-shift index -8) 255)
                             (bitwise-and index 255))]
             [first (hmac-sha256 key (bytes-append salt-bytes counter))]
             [sum (bytes-copy first)])
        (bytes-copy! block 0 first 0 32)
        (let loop ([i 1])
          (when (< i iterations)
            (round!)
            (let mix ([j 0])
              (when (< j 32)
                (bytes-set! sum j (bitwise-xor (bytes-ref sum j) (bytes-ref block j)))
                (mix (+ j 1))))
            (loop (+ i 1))))
        (let ([take (min 32 (- length made))])
          (bytes-copy! out made sum 0 take)
          (part (+ index 1) (+ made take))))))
  out)
