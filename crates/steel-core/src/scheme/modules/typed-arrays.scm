;; Operations on a whole typed array in one call. A typed array is a
;; bytevector read as elements of one type, named by a symbol:
;; 'u8 's8 'u16 's16 'u32 's32 'u64 's64 'f32 'f64. These are the same
;; elements `f64vector-ref` and the rest read, in the machine's byte order.
;;
;; The rules every operation shares:
;;
;; - Indexes and counts are in elements.
;; - A source (`a`, `b`, `y`) is a bytevector or a number. A number stands
;;   for that value at every element.
;; - The destination may be a source, and ranges may overlap: elements are
;;   done in order from the first.
;; - The optional starts default to 0 and the count to as many elements as
;;   every bytevector has from its start. A range past the end is an error,
;;   not a shorter result.
;; - Integer results wrap round. Dividing an integer by zero is an error.
;;   Bitwise operations take integer types, and rounding and `sqrt` floats.
;;   A float stored in an integer array is an error; a whole number stored
;;   in a float array is converted.
;;
;; The work is done by ten primitives in Rust (`#%bytevector-binop!` and
;; the rest), written so that the compiler vectorises their loops. The
;; wrappers are case-lambdas so that a call without the optional arguments
;; is inlined to a plain call of the primitive.

(provide bytevector-fill!
         bytevector-add!
         bytevector-sub!
         bytevector-mul!
         bytevector-div!
         bytevector-min!
         bytevector-max!
         bytevector-and!
         bytevector-or!
         bytevector-xor!
         bytevector-shift!
         bytevector-abs!
         bytevector-negate!
         bytevector-not!
         bytevector-sqrt!
         bytevector-floor!
         bytevector-ceiling!
         bytevector-round!
         bytevector-truncate!
         bytevector-clamp!
         bytevector-scale-add!
         bytevector-sum
         bytevector-min
         bytevector-max
         bytevector-dot
         bytevector-count
         bytevector-convert!
         bytevector-take!)

;;@doc
;; Sets elements `start` to `end` of a typed array to `value`. Also takes
;; R6RS's form, `(bytevector-fill! bv fill)`, which sets every byte; `fill`
;; is then a byte from -128 to 255.
;;
;; (bytevector-fill! type bv value [start end]) -> void?
;; (bytevector-fill! bv fill) -> void?
;;
;; # Examples
;; ```scheme
;; (define b (make-bytes 16 0))
;; (bytevector-fill! 'f32 b 1.5 1 3) ;; elements 1 and 2 are 1.5
;; (bytevector-fill! b 255) ;; every byte is 255
;; ```
(define (#%r6rs-fill-type fill)
  (if (and (int? fill) (< fill 0)) 's8 'u8))

(define bytevector-fill!
  (case-lambda
    [(bv fill) (#%bytevector-fill! (#%r6rs-fill-type fill) bv fill)]
    [(type bv value) (#%bytevector-fill! type bv value)]
    [(first second . rest)
     (if (symbol? first)
         (apply #%bytevector-fill! first second rest)
         (apply #%bytevector-fill! (#%r6rs-fill-type second) first second rest))]))

;;@doc
;; `dest[i] = a[i] + b[i]`, with `a` and `b` bytevectors or numbers.
;;
;; (bytevector-add! type dest a b [dest-start a-start b-start count]) -> void?
;;
;; # Examples
;; ```scheme
;; (define position (f64vector 1.0 2.0))
;; (bytevector-add! 'f64 position position 0.5) ;; position => 1.5 2.5
;; ```
(define bytevector-add!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'add type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'add type dest a b rest)]))

;;@doc
;; `dest[i] = a[i] - b[i]`, as `bytevector-add!`.
;;
;; (bytevector-sub! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-sub!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'sub type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'sub type dest a b rest)]))

;;@doc
;; `dest[i] = a[i] * b[i]`, as `bytevector-add!`.
;;
;; (bytevector-mul! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-mul!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'mul type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'mul type dest a b rest)]))

;;@doc
;; `dest[i] = a[i] / b[i]`, as `bytevector-add!`. Integers divide toward
;; zero, and a zero divisor is an error, raised before anything is written.
;;
;; (bytevector-div! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-div!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'div type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'div type dest a b rest)]))

;;@doc
;; `dest[i]` is the lesser of `a[i]` and `b[i]`, as `bytevector-add!`. For
;; floats a NaN loses to a number.
;;
;; (bytevector-min! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-min!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'min type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'min type dest a b rest)]))

;;@doc
;; `dest[i]` is the greater of `a[i]` and `b[i]`, as `bytevector-add!`. For
;; floats a NaN loses to a number.
;;
;; (bytevector-max! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-max!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'max type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'max type dest a b rest)]))

;;@doc
;; `dest[i]` is the bitwise and of `a[i]` and `b[i]`, as `bytevector-add!`.
;; Integer types only.
;;
;; (bytevector-and! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-and!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'and type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'and type dest a b rest)]))

;;@doc
;; `dest[i]` is the bitwise or of `a[i]` and `b[i]`, as `bytevector-and!`.
;;
;; (bytevector-or! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-or!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'or type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'or type dest a b rest)]))

;;@doc
;; `dest[i]` is the bitwise exclusive or of `a[i]` and `b[i]`, as
;; `bytevector-and!`.
;;
;; (bytevector-xor! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-xor!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'xor type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'xor type dest a b rest)]))

;;@doc
;; `dest[i]` is `a[i]` shifted left by `b[i]` bits, or right by `-b[i]`, as
;; `bytevector-and!`. A right shift of a signed type keeps the sign, and a
;; shift by the width or more leaves 0 (or -1 for a negative number shifted
;; right). A number `b` is any exact integer; counts read from an unsigned
;; array can't be negative.
;;
;; # Examples
;; ```scheme
;; (define b (u8vector 1 2 128))
;; (bytevector-shift! 'u8 b b 1) ;; b => 2 4 0
;; (bytevector-shift! 'u8 b b -1) ;; b => 1 2 0
;; ```
;;
;; (bytevector-shift! type dest a b [dest-start a-start b-start count]) -> void?
(define bytevector-shift!
  (case-lambda
    [(type dest a b) (#%bytevector-binop! 'shift type dest a b)]
    [(type dest a b . rest) (apply #%bytevector-binop! 'shift type dest a b rest)]))

;;@doc
;; `dest[i]` is the absolute value of `a[i]`, with `a` a bytevector or a
;; number. Integers wrap: the least `'s8`, -128, stays -128.
;;
;; (bytevector-abs! type dest a [dest-start a-start count]) -> void?
(define bytevector-abs!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'abs type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'abs type dest a rest)]))

;;@doc
;; `dest[i] = -a[i]`, as `bytevector-abs!`. Integers wrap.
;;
;; (bytevector-negate! type dest a [dest-start a-start count]) -> void?
(define bytevector-negate!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'negate type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'negate type dest a rest)]))

;;@doc
;; `dest[i]` is the bitwise not of `a[i]`, as `bytevector-abs!`. Integer
;; types only.
;;
;; (bytevector-not! type dest a [dest-start a-start count]) -> void?
(define bytevector-not!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'not type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'not type dest a rest)]))

;;@doc
;; `dest[i]` is the square root of `a[i]`, as `bytevector-abs!`. Float types
;; only; a negative number gives NaN.
;;
;; (bytevector-sqrt! type dest a [dest-start a-start count]) -> void?
(define bytevector-sqrt!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'sqrt type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'sqrt type dest a rest)]))

;;@doc
;; `dest[i]` is `a[i]` rounded down, as `bytevector-sqrt!`.
;;
;; (bytevector-floor! type dest a [dest-start a-start count]) -> void?
(define bytevector-floor!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'floor type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'floor type dest a rest)]))

;;@doc
;; `dest[i]` is `a[i]` rounded up, as `bytevector-sqrt!`.
;;
;; (bytevector-ceiling! type dest a [dest-start a-start count]) -> void?
(define bytevector-ceiling!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'ceiling type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'ceiling type dest a rest)]))

;;@doc
;; `dest[i]` is `a[i]` rounded to the nearest whole number, ties to even as
;; `round` does, as `bytevector-sqrt!`.
;;
;; (bytevector-round! type dest a [dest-start a-start count]) -> void?
(define bytevector-round!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'round type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'round type dest a rest)]))

;;@doc
;; `dest[i]` is `a[i]` rounded toward zero, as `bytevector-sqrt!`.
;;
;; (bytevector-truncate! type dest a [dest-start a-start count]) -> void?
(define bytevector-truncate!
  (case-lambda
    [(type dest a) (#%bytevector-map! 'truncate type dest a)]
    [(type dest a . rest) (apply #%bytevector-map! 'truncate type dest a rest)]))

;;@doc
;; `dest[i]` is `a[i]` kept between the numbers `low` and `high`, with `a` a
;; bytevector or a number. For floats a NaN becomes `low`.
;;
;; (bytevector-clamp! type dest a low high [dest-start a-start count]) -> void?
;;
;; # Examples
;; ```scheme
;; (bytevector-clamp! 'f32 velocity velocity -4.0 4.0)
;; ```
(define bytevector-clamp!
  (case-lambda
    [(type dest a low high) (#%bytevector-clamp! type dest a low high)]
    [(type dest a low high . rest) (apply #%bytevector-clamp! type dest a low high rest)]))

;;@doc
;; `dest[i] = a[i] * x + y[i]`, with `x` a number and `a` and `y`
;; bytevectors or numbers. One pass for `position += velocity * dt`.
;;
;; (bytevector-scale-add! type dest a x y [dest-start a-start y-start count]) -> void?
;;
;; # Examples
;; ```scheme
;; (bytevector-scale-add! 'f32 position velocity dt position)
;; ```
(define bytevector-scale-add! #%bytevector-scale-add!)

;;@doc
;; The sum of elements `start` to `end`. An integer sum is exact. Floats
;; are added as f64, in eight interleaved runs that are then added
;; together, so the last bits can differ from adding one by one.
;;
;; (bytevector-sum type bv [start end]) -> number?
(define bytevector-sum
  (case-lambda
    [(type bv) (#%bytevector-reduce 'sum type bv)]
    [(type bv . rest) (apply #%bytevector-reduce 'sum type bv rest)]))

;;@doc
;; The least of elements `start` to `end`, of which there has to be one.
;; For floats a NaN loses to a number.
;;
;; (bytevector-min type bv [start end]) -> number?
(define bytevector-min
  (case-lambda
    [(type bv) (#%bytevector-reduce 'min type bv)]
    [(type bv . rest) (apply #%bytevector-reduce 'min type bv rest)]))

;;@doc
;; The greatest of elements `start` to `end`, of which there has to be one.
;; For floats a NaN loses to a number.
;;
;; (bytevector-max type bv [start end]) -> number?
(define bytevector-max
  (case-lambda
    [(type bv) (#%bytevector-reduce 'max type bv)]
    [(type bv . rest) (apply #%bytevector-reduce 'max type bv rest)]))

;;@doc
;; The sum of `a[i] * b[i]`, with `a` and `b` bytevectors. An integer result
;; is exact; floats are added as in `bytevector-sum`.
;;
;; (bytevector-dot type a b [a-start b-start count]) -> number?
(define bytevector-dot #%bytevector-dot)

;;@doc
;; Copies elements from one type to another, `dest[i] = src[i]`, with `src`
;; a bytevector or a number. Floats to integers truncate toward zero and
;; are clamped to the integer type's range (NaN gives 0); integers are
;; clamped too; integers and f64s round to the nearest float.
;;
;; (bytevector-convert! dest-type dest src-type src [dest-start src-start count]) -> void?
;;
;; # Examples
;; ```scheme
;; (bytevector-convert! 'u8 pixels 'f32 brightness) ;; 300.0 => 255, -2.5 => 0
;; ```
(define bytevector-convert! #%bytevector-convert!)

;;@doc
;; How many of elements `start` to `end` equal `value`. For floats a NaN
;; equals nothing and -0.0 equals 0.0.
;;
;; (bytevector-count type bv value [start end]) -> int?
;;
;; # Examples
;; ```scheme
;; (bytevector-count 'u8 cells 1) ;; how many cells are alive
;; ```
(define bytevector-count
  (case-lambda
    [(type bv value) (#%bytevector-count type bv value)]
    [(type bv value . rest) (apply #%bytevector-count type bv value rest)]))

;;@doc
;; `dest[i] = src[indexes[i]]`: elements of `src` looked up by the elements of
;; `indexes`, an array of `index-type`, which is an integer type. `src` is
;; read from its first element, and every index is checked before anything
;; is written. The count defaults to as many as both `dest` and `indexes`
;; have from their starts.
;;
;; (bytevector-take! type dest src index-type indexes [dest-start indexes-start count]) -> void?
;;
;; # Examples
;; ```scheme
;; ;; Recolour a picture of palette numbers through a 256-entry table
;; (bytevector-take! 'u8 screen table 'u8 picture)
;; ```
(define bytevector-take!
  (case-lambda
    [(type dest src index-type indexes) (#%bytevector-take! type dest src index-type indexes)]
    [(type dest src index-type indexes . rest)
     (apply #%bytevector-take! type dest src index-type indexes rest)]))
