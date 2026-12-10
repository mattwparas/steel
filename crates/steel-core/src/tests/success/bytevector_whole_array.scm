;; steel/typed-arrays: every element type, operation and kind of source
;; (bytevector, number, the destination itself, overlapping ranges in the
;; same bytevector) checked against a reference that does one element at a
;; time with the SRFI-4 accessors. The reference reads its sources as it
;; goes, so for overlapping ranges it gives the "in order from the first"
;; result the primitives promise. Arrays are 150 elements so the 64-element
;; blocks the primitives work in are crossed.
(require "srfi/4")
(require "steel/typed-arrays")

(define types '(u8 s8 u16 s16 u32 s32 u64 s64 f32 f64))
(define (float-type? t) (or (eq? t 'f32) (eq? t 'f64)))
(define (width t)
  (case t
    [(u8 s8) 1]
    [(u16 s16) 2]
    [(u32 s32 f32) 4]
    [else 8]))

(define (ref t bv i)
  (case t
    [(u8) (u8vector-ref bv i)]
    [(s8) (s8vector-ref bv i)]
    [(u16) (u16vector-ref bv i)]
    [(s16) (s16vector-ref bv i)]
    [(u32) (u32vector-ref bv i)]
    [(s32) (s32vector-ref bv i)]
    [(u64) (u64vector-ref bv i)]
    [(s64) (s64vector-ref bv i)]
    [(f32) (f32vector-ref bv i)]
    [else (f64vector-ref bv i)]))

(define (put! t bv i x)
  (case t
    [(u8) (u8vector-set! bv i x)]
    [(s8) (s8vector-set! bv i x)]
    [(u16) (u16vector-set! bv i x)]
    [(s16) (s16vector-set! bv i x)]
    [(u32) (u32vector-set! bv i x)]
    [(s32) (s32vector-set! bv i x)]
    [(u64) (u64vector-set! bv i x)]
    [(s64) (s64vector-set! bv i x)]
    [(f32) (f32vector-set! bv i x)]
    [else (f64vector-set! bv i x)]))

(define (low t)
  (if (memq t '(s8 s16 s32 s64)) (- (expt 2 (- (* 8 (width t)) 1))) 0))
(define (high t)
  (if (memq t '(s8 s16 s32 s64))
      (- (expt 2 (- (* 8 (width t)) 1)) 1)
      (- (expt 2 (* 8 (width t))) 1)))
(define (wrap t x)
  (+ (low t) (modulo (- x (low t)) (+ (- (high t) (low t)) 1))))
(define (clamp t x) (max (low t) (min (high t) x)))

(define scratch (make-bytes 8 0))
;; A real rounded to the nearest f32, done once
(define (round32 x)
  (f32vector-set! scratch 0 x)
  (f32vector-ref scratch 0))
;; An exact integer rounded once to a float of `bits` significant bits,
;; ties to even, as Rust's `as` does it
(define (round-int x bits)
  (let* ([m (abs x)]
         [e (let loop ([e 0]) (if (< m (expt 2 (+ e bits))) e (loop (+ e 1))))])
    (if (= e 0)
        (exact->inexact x)
        (let* ([p (expt 2 e)]
               [q (quotient m p)]
               [r (remainder m p)]
               [h (quotient p 2)]
               [q (if (or (> r h) (and (= r h) (odd? q))) (+ q 1) q)])
          (exact->inexact (* (if (< x 0) -1 1) q p))))))

;; A number as an element of type t, which is what a number source is
(define (as-type t x)
  (case t
    [(f32) (round32 x)]
    [(f64) (exact->inexact x)]
    [else x]))

(define seed 1)
(define (reseed! n) (set! seed n))
(define (draw)
  (set! seed (modulo (+ (* seed 1103515245) 12345) 2147483648))
  seed)
(define (below n) (modulo (+ (* (draw) 4611686018427387904) (* (draw) 2147483648) (draw)) n))

;; Random elements, never 0 so that any of them can be a divisor
(define (random-value t)
  (if (float-type? t)
      (let ([x (/ (- (below 2000001) 1000000) 997.0)]) (if (= x 0.0) 1.5 x))
      (let ([x (+ (low t) (below (+ (- (high t) (low t)) 1)))]) (if (= x 0) 1 x))))
(define (random-array t n)
  (let ([bv (make-bytes (* n (width t)) 0)])
    (let loop ([i 0])
      (when (< i n)
        (put! t bv i (random-value t))
        (loop (+ i 1))))
    bv))

(define (source-ref t s i) (if (bytes? s) (ref t s i) (as-type t s)))

(define (fail . what) (apply error "typed array result differs:" what))

;; Each shape builds (dest a b dest-start a-start b-start count) afresh
;; from the same seed, so the primitive and the reference get equal inputs
(define (shapes t)
  (list
   (list "apart" (lambda () (list (random-array t 150) (random-array t 150) (random-array t 150) 0 0 0 150)))
   (list "starts" (lambda () (list (random-array t 150) (random-array t 200) (random-array t 170) 7 20 3 131)))
   (list "b number" (lambda () (list (random-array t 150) (random-array t 150) (random-value t) 0 0 0 150)))
   (list "a number" (lambda () (list (random-array t 150) (random-value t) (random-array t 150) 0 0 0 150)))
   (list "both numbers" (lambda () (list (random-array t 150) (random-value t) (random-value t) 0 0 0 150)))
   (list "a is dest" (lambda () (let ([d (random-array t 150)]) (list d d (random-array t 150) 0 0 0 150))))
   (list "b is dest" (lambda () (let ([d (random-array t 150)]) (list d (random-array t 150) d 0 0 0 150))))
   (list "a is b" (lambda () (let ([s (random-array t 150)]) (list (random-array t 150) s s 0 0 0 150))))
   (list "a 3 behind dest" (lambda () (let ([d (random-array t 150)]) (list d d (random-array t 150) 10 7 0 140))))
   (list "a 70 behind dest" (lambda () (let ([d (random-array t 150)]) (list d d (random-array t 150) 70 0 0 80))))
   (list "a apart in dest" (lambda () (let ([d (random-array t 150)]) (list d d (random-array t 150) 100 0 0 50))))
   (list "a 5 ahead of dest" (lambda () (let ([d (random-array t 150)]) (list d d (random-array t 150) 0 5 0 140))))
   (list "a and b in dest" (lambda () (let ([d (random-array t 150)]) (list d d d 5 2 9 140))))))

(define (compare name t build run reference)
  (let ([x (begin (reseed! 7) (build))]
        [y (begin (reseed! 7) (build))])
    (apply run x)
    (apply reference y)
    (unless (equal? (car x) (car y))
      (fail name t (bytes->list (car x)) (bytes->list (car y))))))

(define (int-op op t x y)
  (wrap t (case op
            [(add) (+ x y)]
            [(sub) (- x y)]
            [(mul) (* x y)]
            [(div) (quotient x y)]
            [(min) (min x y)]
            [else (max x y)])))
(define (float-op op x y)
  (case op
    [(add) (+ x y)]
    [(sub) (- x y)]
    [(mul) (* x y)]
    [(div) (/ x y)]
    [(min) (min x y)]
    [else (max x y)]))
(define (op-name op)
  (case op
    [(add) bytevector-add!]
    [(sub) bytevector-sub!]
    [(mul) bytevector-mul!]
    [(div) bytevector-div!]
    [(min) bytevector-min!]
    [else bytevector-max!]))

(define (each-index count f)
  (let loop ([i 0])
    (when (< i count)
      (f i)
      (loop (+ i 1)))))

(define (binop-cases)
  (for-each
   (lambda (t)
     (for-each
      (lambda (op)
        (for-each
         (lambda (shape)
           (compare (list op (car shape)) t (cadr shape)
                    (lambda (d a b d0 a0 b0 count) ((op-name op) t d a b d0 a0 b0 count))
                    (lambda (d a b d0 a0 b0 count)
                      (each-index count
                                  (lambda (i)
                                    (let ([x (source-ref t a (+ a0 i))]
                                          [y (source-ref t b (+ b0 i))])
                                      (put! t d (+ d0 i)
                                            (if (float-type? t) (float-op op x y) (int-op op t x y)))))))))
         (shapes t))
        ;; The count left out: as many as every bytevector has
        (compare (list op "default count") t
                 (lambda () (list (random-array t 150) (random-array t 140) (random-value t)))
                 (lambda (d a b) ((op-name op) t d a b))
                 (lambda (d a b)
                   (each-index 140
                               (lambda (i)
                                 (let ([x (ref t a i)] [y (as-type t b)])
                                   (put! t d i (if (float-type? t) (float-op op x y) (int-op op t x y)))))))))
      '(add sub mul div min max)))
   types))

(define (scale-add-cases)
  (for-each
   (lambda (t)
     (for-each
      (lambda (shape)
        (let ([x (begin (reseed! 3) (random-value t))])
          (compare (list "scale-add" (car shape)) t (cadr shape)
                   (lambda (d a y d0 a0 y0 count) (bytevector-scale-add! t d a x y d0 a0 y0 count))
                   (lambda (d a y d0 a0 y0 count)
                     (each-index count
                                 (lambda (i)
                                   (let ([a (source-ref t a (+ a0 i))]
                                         [y (source-ref t y (+ y0 i))]
                                         [x (as-type t x)])
                                     (put! t d (+ d0 i)
                                           (case t
                                             [(f32) (+ (round32 (* a x)) y)]
                                             [(f64) (+ (* a x) y)]
                                             [else (wrap t (+ (* a x) y))])))))))))
      (shapes t)))
   types))

;; Reference conversion of one element
(define (cast from to x)
  (cond
    [(float-type? from)
     (cond
       [(float-type? to) x]
       [(nan? x) 0]
       ;; Clamped before `exact`, which saturates at 64-bit integers
       [(>= x (exact->inexact (+ (high to) 1))) (high to)]
       [(< x (exact->inexact (low to))) (low to)]
       [else (exact (truncate x))])]
    [(eq? to 'f32) (round-int x 24)]
    [(eq? to 'f64) (round-int x 53)]
    [else (clamp to x)]))

;; Float sources with values that have to be clamped, and NaN
(define (convert-source t n)
  (let ([bv (random-array t n)])
    (when (float-type? t)
      (put! t bv 0 +nan.0)
      (put! t bv 1 +inf.0)
      (put! t bv 2 -inf.0)
      (put! t bv 3 1e10)
      (put! t bv 4 -1e10)
      (put! t bv 5 300.75)
      (put! t bv 6 -2.5)
      (put! t bv 7 1e30))
    bv))

(define (convert-cases)
  (for-each
   (lambda (to)
     (for-each
      (lambda (from)
        (for-each
         (lambda (shape)
           (compare (list "convert" from (car shape)) to (cadr shape)
                    (lambda (d s d0 s0 count) (bytevector-convert! to d from s d0 s0 count))
                    (lambda (d s d0 s0 count)
                      (each-index count
                                  (lambda (i)
                                    (put! to d (+ d0 i) (cast from to (source-ref from s (+ s0 i)))))))))
         (list
          (list "apart" (lambda () (list (random-array to 150) (convert-source from 150) 0 0 150)))
          (list "starts" (lambda () (list (random-array to 150) (convert-source from 160) 9 4 130)))
          (list "number" (lambda () (list (random-array to 150) (random-value from) 0 0 150)))
          ;; The same bytevector read as two types, the source's bytes
          ;; starting behind, level with and ahead of the destination's
          (list "in place" (lambda () (let ([d (convert-source from 150)]) (list d d 0 0 (quotient (* 150 (min (width from) (width to))) (max (width from) (width to)))))))
          (list "source behind" (lambda () (let ([d (convert-source from 300)]) (list d d (quotient 40 (width to)) 0 30))))
          (list "source ahead" (lambda () (let ([d (convert-source from 300)]) (list d d 0 (quotient 40 (width from)) 30)))))))
      types))
   types))

;; The float sum as the primitive adds it: eight interleaved runs, then the
;; rest one by one
(define (lane-sum xs)
  (let* ([n (length xs)]
         [full (- n (modulo n 8))]
         [lanes (make-vector 8 0.0)])
    (let loop ([i 0] [xs xs] [tail 0.0])
      (cond
        [(null? xs)
         (let ([l (lambda (k) (vector-ref lanes k))])
           (+ (+ (+ (+ (l 0) (l 4)) (+ (l 1) (l 5))) (+ (+ (l 2) (l 6)) (+ (l 3) (l 7)))) tail))]
        [(< i full)
         (vector-set! lanes (modulo i 8) (+ (vector-ref lanes (modulo i 8)) (car xs)))
         (loop (+ i 1) (cdr xs) tail)]
        [else (loop (+ i 1) (cdr xs) (+ tail (car xs)))]))))

(define (elements t bv start end)
  (map (lambda (i) (ref t bv i)) (range start end)))

(define (check name t expected value)
  (unless (and (number? value) (= expected value) (eq? (exact? expected) (exact? value)))
    (fail name t expected value)))

(define (reduce-cases)
  (for-each
   (lambda (t)
     (reseed! 11)
     (for-each
      (lambda (bv-range)
        (let* ([bv (car bv-range)]
               [start (cadr bv-range)]
               [end (caddr bv-range)]
               [xs (elements t bv start end)])
          (check "sum" t (if (float-type? t) (lane-sum xs) (apply + xs)) (bytevector-sum t bv start end))
          (check "min" t (apply min xs) (bytevector-min t bv start end))
          (check "max" t (apply max xs) (bytevector-max t bv start end))))
      (list (list (random-array t 150) 0 150)
            (list (random-array t 150) 13 141)
            (list (random-array t 5) 0 5)))
     (let ([a (random-array t 150)] [b (random-array t 160)])
       (check "dot" t
              (let ([products (map * (elements t a 0 150) (elements t b 10 160))])
                (if (float-type? t) (lane-sum products) (apply + products)))
              (bytevector-dot t a b 0 10))
       (check "dot of itself" t
              (let ([xs (elements t a 0 150)])
                (if (float-type? t) (lane-sum (map * xs xs)) (apply + (map * xs xs))))
              (bytevector-dot t a a))))
   types))

(define (attempt thunk)
  (with-handler (lambda (e) (error-object-message e)) (thunk) 'no-error))

(define (fails-with name expected thunk)
  (let ([message (attempt thunk)])
    (unless (and (string? message) (string-contains? message expected))
      (fail name expected message))))

(define (other-cases)
  ;; Defaults and ranges of fill
  (let ([b (make-bytes 16 0)])
    (bytevector-fill! 'f32 b 1.5 1 3)
    (check "fill" 'f32 0.0 (f32vector-ref b 0))
    (check "fill" 'f32 1.5 (f32vector-ref b 1))
    (check "fill" 'f32 1.5 (f32vector-ref b 2))
    (check "fill" 'f32 0.0 (f32vector-ref b 3))
    (bytevector-fill! 's16 b -2)
    (check "fill" 's16 -2 (s16vector-ref b 7))
    (bytevector-fill! 'f64 b 3)
    (check "fill exact" 'f64 3.0 (f64vector-ref b 1)))
  ;; R6RS's form
  (let ([b (make-bytes 5 0)])
    (bytevector-fill! b 255)
    (unless (equal? b (bytes 255 255 255 255 255)) (fail "r6rs fill" b))
    (bytevector-fill! b -1)
    (unless (equal? b (bytes 255 255 255 255 255)) (fail "r6rs fill -1" b))
    (bytevector-fill! b 7 1 3)
    (unless (equal? b (bytes 255 7 7 255 255)) (fail "r6rs fill range" b)))
  ;; An integer rounded straight to f32, not through f64 first
  (let ([b (make-bytes 4 0)] [big (u64vector 4611686293305294849)])
    (bytevector-convert! 'f32 b 'u64 big)
    (check "u64 to f32" 'f32 4611686568183201792 (exact (f32vector-ref b 0))))
  ;; Sums and dots stay exact past 64 bits
  (let ([b (u64vector 18446744073709551615 18446744073709551615)])
    (check "u64 sum" 'u64 36893488147419103230 (bytevector-sum 'u64 b))
    (check "u64 dot" 'u64 680564733841876926852962238568698216450 (bytevector-dot 'u64 b b)))
  (check "empty sum" 'u8 0 (bytevector-sum 'u8 (bytes)))
  (check "empty float sum" 'f64 0.0 (bytevector-sum 'f64 (bytes)))
  ;; Partial elements at the end aren't counted
  (check "length in elements" 'u16 2 (bytevector-sum 'u16 (bytes 1 0 1 0 1)))

  (let ([b (u8vector 1 2 3)] [z (u8vector 4 0 6)])
    (fails-with "div by zero" "division by zero" (lambda () (bytevector-div! 'u8 b b z)))
    (fails-with "div by zero number" "division by zero" (lambda () (bytevector-div! 'u8 b b 0)))
    (unless (equal? b (u8vector 1 2 3)) (fail "div by zero wrote" b)))
  (fails-with "type" "expected an element type" (lambda () (bytevector-add! 'u7 (bytes 1) 1 1)))
  (fails-with "range" "index out of bounds: elements 2..5 of a bytevector of 4 u8 elements"
              (lambda () (bytevector-add! 'u8 (bytes 1 2 3 4) 1 1 2 0 0 3)))
  (fails-with "start past end" "index out of bounds"
              (lambda () (bytevector-add! 'u8 (bytes 1 2 3 4) (bytes 1) 1 0 2)))
  (fails-with "float into int" "expected an exact integer" (lambda () (bytevector-fill! 'u8 (bytes 1) 1.5)))
  (fails-with "too big" "does not fit a u8 element" (lambda () (bytevector-add! 'u8 (bytes 1) 1 256)))
  (fails-with "not a number" "expected a real number" (lambda () (bytevector-fill! 'f32 (bytes 1 2 3 4) "x")))
  (fails-with "too many" "too many arguments" (lambda () (bytevector-sum 'u8 (bytes 1) 0 1 1)))
  (fails-with "empty min" "no elements" (lambda () (bytevector-min 'u8 (bytes))))
  (fails-with "fill range" "index out of bounds" (lambda () (bytevector-fill! 'u16 (bytes 1 2 3) 0 0 2))))

;; Item 7: bitwise, one-argument, clamp, count and take

(define int-types '(u8 s8 u16 s16 u32 s32 u64 s64))
(define float-types '(f32 f64))

;; Steel's bitwise operations take fixnums, so 64-bit elements are done as
;; two 32-bit halves of their two's complement bits
(define (halves f x y)
  (let* ([m (expt 2 64)]
         [x (modulo x m)]
         [y (modulo y m)]
         [h (expt 2 32)])
    (+ (* h (f (quotient x h) (quotient y h))) (f (remainder x h) (remainder y h)))))
(define (bit-op op t x y)
  (wrap t (case op
            [(and) (halves bitwise-and x y)]
            [(or) (halves bitwise-ior x y)]
            [(xor) (halves bitwise-xor x y)]
            [else (arithmetic-shift x (max -200 (min 200 y)))])))
(define (bit-name op)
  (case op
    [(and) bytevector-and!]
    [(or) bytevector-or!]
    [(xor) bytevector-xor!]
    [else bytevector-shift!]))

;; Shift counts around the width, negative ones only where the type has them
(define (random-counts t n)
  (let* ([bits (* 8 (width t))]
         [low (if (eqv? (low t) 0) 0 (- (+ bits 2)))]
         [bv (make-bytes (* n (width t)) 0)])
    (each-index n (lambda (i) (put! t bv i (+ low (below (+ (- (+ bits 2) low) 1))))))
    bv))

(define (bitwise-cases)
  (for-each
   (lambda (t)
     (for-each
      (lambda (op)
        (for-each
         (lambda (shape)
           (compare (list op (car shape)) t (cadr shape)
                    (lambda (d a b d0 a0 b0 count) ((bit-name op) t d a b d0 a0 b0 count))
                    (lambda (d a b d0 a0 b0 count)
                      (each-index count
                                  (lambda (i)
                                    (put! t d (+ d0 i)
                                          (bit-op op t (source-ref t a (+ a0 i)) (source-ref t b (+ b0 i)))))))))
         (append
          (shapes t)
          (if (eq? op 'shift)
              (list
               (list "small counts" (lambda () (list (random-array t 150) (random-array t 150) (random-counts t 150) 0 0 0 150)))
               (list "counts, a is dest" (lambda () (let ([d (random-array t 150)]) (list d d (random-counts t 150) 10 7 0 140)))))
              '()))))
      '(and or xor shift))
     ;; A count as a number, of any size and sign
     (for-each
      (lambda (n)
        (compare (list "shift by" n) t
                 (lambda () (list (random-array t 150) (random-array t 150)))
                 (lambda (d a) (bytevector-shift! t d a n))
                 (lambda (d a) (each-index 150 (lambda (i) (put! t d i (bit-op 'shift t (ref t a i) n)))))))
      (list 0 1 3 -1 -5 7 -7 8 -8 15 -16 31 -32 63 -64 64 -65 1000 -1000 100000000000000000000 -100000000000000000000)))
   int-types))

(define (unary-ref op t x)
  (if (float-type? t)
      (let ([y (case op
                 [(abs) (abs x)]
                 [(negate) (- x)]
                 [(sqrt) (sqrt x)]
                 [(floor) (floor x)]
                 [(ceiling) (ceiling x)]
                 [(round) (round x)]
                 [else (truncate x)])])
        (if (eq? t 'f32) (round32 y) y))
      (wrap t (case op
                [(abs) (abs x)]
                [(negate) (- x)]
                [else (- -1 x)]))))
(define (unary-name op)
  (case op
    [(abs) bytevector-abs!]
    [(negate) bytevector-negate!]
    [(not) bytevector-not!]
    [(sqrt) bytevector-sqrt!]
    [(floor) bytevector-floor!]
    [(ceiling) bytevector-ceiling!]
    [(round) bytevector-round!]
    [else bytevector-truncate!]))

;; Floats that aren't negative, for sqrt, with halves for round
(define (unary-array t op n)
  (let ([bv (random-array t n)])
    (when (float-type? t)
      (each-index n (lambda (i)
                      (let ([x (ref t bv i)])
                        (put! t bv i (cond
                                       [(eq? op 'sqrt) (abs x)]
                                       [(= (modulo i 5) 0) (+ (truncate x) 0.5)]
                                       [else x]))))))
    bv))

(define (unary-cases)
  (for-each
   (lambda (t)
     (for-each
      (lambda (op)
        (for-each
         (lambda (shape)
           (compare (list op (car shape)) t (cadr shape)
                    (lambda (d a d0 a0 count) ((unary-name op) t d a d0 a0 count))
                    (lambda (d a d0 a0 count)
                      (each-index count
                                  (lambda (i) (put! t d (+ d0 i) (unary-ref op t (source-ref t a (+ a0 i))))))))
           (compare (list op (car shape) "default count") t
                    (lambda () (let ([x ((cadr shape))]) (list (car x) (cadr x))))
                    (lambda (d a) ((unary-name op) t d a))
                    (lambda (d a)
                      (each-index (if (bytes? a)
                                      (min (quotient (bytes-length d) (width t)) (quotient (bytes-length a) (width t)))
                                      (quotient (bytes-length d) (width t)))
                                  (lambda (i) (put! t d i (unary-ref op t (source-ref t a i))))))))
         (list
          (list "apart" (lambda () (list (random-array t 150) (unary-array t op 150) 0 0 150)))
          (list "starts" (lambda () (list (random-array t 150) (unary-array t op 170) 9 4 131)))
          (list "number" (lambda () (list (random-array t 150) (ref t (unary-array t op 1) 0) 0 0 150)))
          (list "in place" (lambda () (let ([d (unary-array t op 150)]) (list d d 0 0 150))))
          (list "source behind" (lambda () (let ([d (unary-array t op 150)]) (list d d 10 7 140))))
          (list "source ahead" (lambda () (let ([d (unary-array t op 150)]) (list d d 0 5 140))))
          ;; NaN, infinities, numbers too big to have a fraction, halves
          ;; and signed zeros, for the roundings
          (list "edges" (lambda ()
                          (let ([s (convert-source t 150)])
                            (when (and (float-type? t) (not (eq? op 'sqrt)))
                              (let loop ([i 8]
                                         [xs (list -0.0 0.0 0.5 -0.5 1.5 -1.5 2.5 -2.5 -0.3 0.3 8388607.5
                                                   -8388609.0 4503599627370495.5 -1e300)])
                                (unless (null? xs)
                                  (put! t s i (car xs))
                                  (loop (+ i 1) (cdr xs)))))
                            (list (random-array t 150) (if (eq? op 'sqrt) (unary-array t op 150) s) 0 0 150)))))))
      (if (float-type? t)
          '(abs negate sqrt floor ceiling round truncate)
          '(abs negate not))))
   types))

(define (clamp-cases)
  (for-each
   (lambda (t)
     (reseed! 5)
     (let* ([x (random-value t)]
            [y (random-value t)]
            [low (as-type t (min x y))]
            [high (as-type t (max x y))])
       (for-each
        (lambda (shape)
          (compare (list "clamp" (car shape)) t (cadr shape)
                   (lambda (d a d0 a0 count) (bytevector-clamp! t d a low high d0 a0 count))
                   (lambda (d a d0 a0 count)
                     (each-index count
                                 (lambda (i)
                                   (let ([v (source-ref t a (+ a0 i))])
                                     (put! t d (+ d0 i) (if (and (float-type? t) (nan? v)) low (min (max v low) high)))))))))
        (list
         (list "apart" (lambda () (list (random-array t 150) (convert-source t 150) 0 0 150)))
         (list "number" (lambda () (list (random-array t 150) (random-value t) 0 0 150)))
         (list "in place" (lambda () (let ([d (convert-source t 150)]) (list d d 0 0 150))))
         (list "source behind" (lambda () (let ([d (convert-source t 150)]) (list d d 10 7 140))))))))
   types))

(define (count-cases)
  (for-each
   (lambda (t)
     (reseed! 9)
     (let ([bv (make-bytes (* 300 (width t)) 0)])
       (each-index 300 (lambda (i) (put! t bv i (as-type t (- (below 5) 2)))))
       (when (float-type? t)
         (put! t bv 3 +nan.0)
         (put! t bv 4 -0.0))
       (for-each
        (lambda (v)
          (for-each
           (lambda (r)
             (let ([expected (length (filter (lambda (x) (= x v)) (elements t bv (car r) (cadr r))))])
               (check (list "count" v r) t expected (bytevector-count t bv v (car r) (cadr r)))))
           '((0 300) (17 251) (5 5) (0 1))))
        (if (float-type? t) (list -2.0 -1 0.0 1.0 2 +nan.0) (list -2 -1 0 1 2 3)))))
   (filter (lambda (t) (not (memq t '(u8 u16 u32 u64)))) types))
  ;; Unsigned, and more than one block of lanes
  (let ([big (make-bytes 300000 1)])
    (bytes-set! big 7 0)
    (check "count big" 'u8 299999 (bytevector-count 'u8 big 1))
    (check "count big" 'u16 149999 (bytevector-count 'u16 big 257))))

(define (take-cases)
  (for-each
   (lambda (t)
     (for-each
      (lambda (it)
        (for-each
         (lambda (shape)
           (compare (list "take" it (car shape)) t (cadr shape)
                    (lambda (d s x d0 x0 count) (bytevector-take! t d s it x d0 x0 count))
                    (lambda (d s x d0 x0 count)
                      (each-index count
                                  (lambda (i) (put! t d (+ d0 i) (ref t s (ref it x (+ x0 i)))))))))
         (let ([indexes (lambda (n limit)
                          (let ([bv (make-bytes (* n (width it)) 0)])
                            (each-index n (lambda (i) (put! it bv i (below (min limit (+ (high it) 1))))))
                            bv))])
           (list
            (list "apart" (lambda () (list (random-array t 150) (random-array t 40) (indexes 150 40) 0 0 150)))
            (list "starts" (lambda () (list (random-array t 150) (random-array t 40) (indexes 160 40) 9 4 131)))
            (list "src is dest" (lambda () (let ([d (random-array t 150)]) (list d d (indexes 150 150) 0 0 150))))))))
      '(u8 s16 u32 s64)))
   types)
  ;; The indexes in the destination's own bytes, read as they are written
  (let ([d (u8vector 3 0 1 2 9 9)] [table (u8vector 10 1 2 0)])
    (bytevector-take! 'u8 d table 'u8 d 0 0 4)
    (unless (equal? d (u8vector 0 10 1 2 9 9)) (fail "take in place" d))))

(define (item-7-errors)
  (fails-with "and float" "expected an integer element type" (lambda () (bytevector-and! 'f32 (bytes 0 0 0 0) 1.0 1.0)))
  (fails-with "shift float" "expected an integer element type" (lambda () (bytevector-shift! 'f64 (make-bytes 8 0) 1.0 1)))
  (fails-with "shift count" "expected an exact integer shift count" (lambda () (bytevector-shift! 'u8 (bytes 1) 1 1.0)))
  (fails-with "not float" "expected an integer element type" (lambda () (bytevector-not! 'f32 (bytes 0 0 0 0) 1.0)))
  (fails-with "sqrt int" "expected a float element type" (lambda () (bytevector-sqrt! 'u8 (bytes 4) 4)))
  (fails-with "clamp bounds" "the low bound is above the high one" (lambda () (bytevector-clamp! 'u8 (bytes 4) 4 5 3)))
  (fails-with "clamp nan" "the low bound is above the high one" (lambda () (bytevector-clamp! 'f32 (bytes 0 0 0 0) 1.0 +nan.0 3.0)))
  (fails-with "count fit" "does not fit a u8 element" (lambda () (bytevector-count 'u8 (bytes 4) 300)))
  (fails-with "take float index" "expected an integer index type" (lambda () (bytevector-take! 'u8 (bytes 0) (bytes 1) 'f32 (bytes 0 0 0 0))))
  (let ([d (bytes 7 7 7)])
    (fails-with "take range" "index 3 is outside a bytevector of 3 u8 elements"
                (lambda () (bytevector-take! 'u8 d (bytes 1 2 3) 'u8 (bytes 0 3 1))))
    (fails-with "take negative" "index -1 is outside" (lambda () (bytevector-take! 'u8 d (bytes 1 2 3) 's8 (s8vector 0 -1 1))))
    (unless (equal? d (bytes 7 7 7)) (fail "take wrote before the error" d)))
  (let ([b (f64vector -1.0)])
    (bytevector-sqrt! 'f64 b b)
    (unless (nan? (f64vector-ref b 0)) (fail "sqrt of -1" b))))

(binop-cases)
(scale-add-cases)
(convert-cases)
(reduce-cases)
(other-cases)
(bitwise-cases)
(unary-cases)
(clamp-cases)
(count-cases)
(take-cases)
(item-7-errors)
