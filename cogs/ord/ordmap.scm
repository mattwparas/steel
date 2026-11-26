;; A persistent ordered map, ported from `src/ord/map.rs`.
;;
;; Entries are kept sorted by key in a B+tree, so lookups, inserts and
;; removes are O(log n) and iteration is in key order. Every operation
;; returns a new map and leaves the one it was given unchanged; the two share
;; all of the tree that the operation did not touch.
;;
;; Keys are ordered by a three-way comparator `(compare a b)`, which returns a
;; negative integer, zero or a positive integer. Maps built without one use
;; `default-compare`.
;;
;; Not ported, because they only make sense for a value that is mutated in
;; place: `get_mut` and friends, the `entry` API, `clear`, and the iterator
;; types. The folds and `ordmap->list` stand in for the iterators.

(require "btree.scm")

(provide default-compare
         unbounded
         ordmap
         ordmap-by
         list->ordmap
         ordmap?
         ordmap-compare
         ordmap-empty?
         ordmap-length
         ordmap-ref
         ordmap-get
         ordmap-try-get
         ordmap-entry
         ordmap-contains?
         ordmap-min
         ordmap-max
         ordmap-prev
         ordmap-next
         ordmap-insert
         ordmap-remove
         ordmap-extract
         ordmap-update-with
         ordmap-update-with-key
         ordmap-alter
         ordmap-without-min
         ordmap-without-max
         ordmap-fold
         ordmap-fold-right
         ordmap-for-each
         ordmap->list
         ordmap-keys
         ordmap-values
         ordmap-range
         ordmap-union
         ordmap-union-with
         ordmap-union-with-key
         ordmap-unions
         ordmap-symmetric-difference
         ordmap-symmetric-difference-with-key
         ordmap-relative-complement
         ordmap-intersection
         ordmap-intersection-with
         ordmap-intersection-with-key
         ordmap-split
         ordmap-split-lookup
         ordmap-take
         ordmap-skip
         ordmap-diff
         ordmap=?
         ordmap-submap?
         ordmap-submap-by?
         ordmap-proper-submap?
         ordmap-proper-submap-by?
         ordmap-check-sane)

;;; Ordering

(define (type-rank x)
  (cond
    [(boolean? x) 0]
    [(number? x) 1]
    [(char? x) 2]
    [(string? x) 3]
    [(symbol? x) 4]
    [(null? x) 5]
    [(pair? x) 5]
    [(vector? x) 6]
    [else (error "default-compare: no ordering is defined for this value:" x)]))

(define (compare-strings a b)
  (cond
    [(string<? a b) -1]
    [(string>? a b) 1]
    [else 0]))

(define (compare-lists a b)
  (cond
    [(null? a) (if (null? b) 0 -1)]
    [(null? b) 1]
    [(not (pair? a)) (if (pair? b) 1 (default-compare a b))]
    [(not (pair? b)) -1]
    [else
     (let ([c (default-compare (car a) (car b))])
       (if (= c 0)
           (compare-lists (cdr a) (cdr b))
           c))]))

(define (compare-vectors a b)
  (let ([len-a (vector-length a)]
        [len-b (vector-length b)])
    (let loop ([i 0])
      (cond
        [(= i len-a) (if (= i len-b) 0 -1)]
        [(= i len-b) 1]
        [else
         (let ([c (default-compare (vector-ref a i) (vector-ref b i))])
           (if (= c 0)
               (loop (+ i 1))
               c))]))))

;; A total order over booleans, numbers, characters, strings, symbols, lists
;; and vectors. Values of the same kind compare the way you would expect, and
;; lists and vectors compare element by element. Values of different kinds
;; are ordered by kind, in the order just given.
(define (default-compare a b)
  (cond
    [(and (number? a) (number? b))
     (cond
       [(< a b) -1]
       [(> a b) 1]
       [else 0])]
    [(and (string? a) (string? b)) (compare-strings a b)]
    [else
     (let ([rank-a (type-rank a)]
           [rank-b (type-rank b)])
       (cond
         [(< rank-a rank-b) -1]
         [(> rank-a rank-b) 1]
         [(= rank-a 0) (if (eq? a b) 0 (if a 1 -1))]
         [(= rank-a 2) (- (char->integer a) (char->integer b))]
         [(= rank-a 4) (compare-strings (symbol->string a) (symbol->string b))]
         [(= rank-a 5) (compare-lists a b)]
         [else (compare-vectors a b)]))]))

;;; The map

(struct %ordmap (compare size root)
  #:printer (lambda (m printer)
              (simple-display "#<ordmap")
              (ordmap-for-each m
                               (lambda (k v)
                                 (simple-display " ")
                                 (printer (cons k v))))
              (simple-display ">")))

;; The struct is named `%ordmap` so that `ordmap` is free to be the
;; constructor that takes keys and values.
(define ordmap? %ordmap?)
(define ordmap-compare %ordmap-compare)
(define ordmap-size %ordmap-size)
(define ordmap-root %ordmap-root)

(define (empty-map compare)
  (%ordmap compare 0 empty-leaf))

;; Stands for "no entry" where #f could be a value.
(define missing (list 'missing))

;; Stands for "no bound" in `ordmap-range`; the default for each of its
;; keywords.
(define unbounded (list 'unbounded))

(define (insert-pairs m args)
  (cond
    [(null? args) m]
    [(null? (cdr args)) (error "ordmap: expected an even number of arguments, a value for each key")]
    [else (insert-pairs (ordmap-insert m (car args) (cadr args)) (cddr args))]))

;; Builds a map from alternating keys and values, ordered by
;; `default-compare`.
;;
;; (ordmap 3 'c 1 'a) => #<ordmap (1 . a) (3 . c)>
(define (ordmap . args)
  (insert-pairs (empty-map default-compare) args))

;; Like `ordmap`, with keys ordered by `compare`.
(define (ordmap-by compare . args)
  (insert-pairs (empty-map compare) args))

;; Builds a map from a list of `(key . value)` pairs. When a key appears more
;; than once, the last value wins.
(define (list->ordmap entries #:compare [compare default-compare])
  (let loop ([m (empty-map compare)] [entries entries])
    (if (null? entries)
        m
        (loop (ordmap-insert m (caar entries) (cdar entries)) (cdr entries)))))

;; Builds a map in O(n) from `count` entries that are already sorted by key
;; and have no duplicates.
(define (sorted->ordmap compare entries count)
  (if (= count 0)
      (empty-map compare)
      (%ordmap compare count (node-from-sorted entries count))))

;; Same, from a list in descending key order, which is what the folds below
;; accumulate.
(define (reversed->ordmap compare entries count)
  (sorted->ordmap compare (reverse entries) count))

(define (ordmap-empty? m)
  (= 0 (ordmap-size m)))

(define (ordmap-length m)
  (ordmap-size m))

;;; Lookup

;; The value for `key`. Raises an error when the key is not in the map.
(define (ordmap-ref m key)
  (let ([value (node-lookup (ordmap-root m) (ordmap-compare m) key missing)])
    (if (eq? value missing)
        (error "ordmap-ref: key not found:" key)
        value)))

;; The value for `key`, or `default` when the key is not in the map.
(define (ordmap-get m key default)
  (node-lookup (ordmap-root m) (ordmap-compare m) key default))

;; The value for `key`, or #f when the key is not in the map.
(define (ordmap-try-get m key)
  (node-lookup (ordmap-root m) (ordmap-compare m) key #f))

;; The stored `(key . value)` pair for `key`, or #f.
(define (ordmap-entry m key)
  (node-lookup-entry (ordmap-root m) (ordmap-compare m) key))

(define (ordmap-contains? m key)
  (not (eq? missing (node-lookup (ordmap-root m) (ordmap-compare m) key missing))))

;; The entry with the smallest key, as a `(key . value)` pair, or #f for an
;; empty map.
(define (ordmap-min m)
  (node-min (ordmap-root m)))

;; The entry with the largest key, or #f for an empty map.
(define (ordmap-max m)
  (node-max (ordmap-root m)))

;; The entry for `key` when there is one, and otherwise the entry with the
;; closest smaller key. #f when every key in the map is larger.
(define (ordmap-prev m key)
  (node-prev (ordmap-root m) (ordmap-compare m) key))

;; The entry for `key` when there is one, and otherwise the entry with the
;; closest larger key. #f when every key in the map is smaller.
(define (ordmap-next m key)
  (node-next (ordmap-root m) (ordmap-compare m) key))

;;; Updates

;; A map with `key` set to `value`.
(define (ordmap-insert m key value)
  (let* ([replaced (box #f)]
         [root (root-from-insert
                (node-insert (ordmap-root m) (ordmap-compare m) key value replaced))])
    (%ordmap (ordmap-compare m)
            (if (unbox replaced)
                (ordmap-size m)
                (+ 1 (ordmap-size m)))
            root)))

;; A map without `key`. Returns `m` itself when the key is not in it.
(define (ordmap-remove m key)
  (let* ([removed (box #f)]
         [root (node-remove (ordmap-root m) (ordmap-compare m) key removed)])
    (if (unbox removed)
        (%ordmap (ordmap-compare m) (- (ordmap-size m) 1) (root-from-remove root))
        m)))

;; Removes `key` and returns two values: the removed `(key . value)` pair and
;; the map without it. The pair is #f when the key is not in the map.
(define (ordmap-extract m key)
  (let* ([removed (box #f)]
         [root (node-remove (ordmap-root m) (ordmap-compare m) key removed)])
    (if (unbox removed)
        (values (unbox removed)
                (%ordmap (ordmap-compare m) (- (ordmap-size m) 1) (root-from-remove root)))
        (values #f m))))

;; Sets `key` to `value` when the key is new, and to `(f old-value value)`
;; when it is already in the map.
(define (ordmap-update-with m key value f)
  (ordmap-update-with-key m key value (lambda (k old new) (f old new))))

;; Like `ordmap-update-with`, with `(f key old-value value)`.
(define (ordmap-update-with-key m key value f)
  (let ([old (ordmap-get m key missing)])
    (ordmap-insert m
                   key
                   (if (eq? old missing)
                       value
                       (f key old value)))))

;; Updates the entry for `key` with `f`, which is called with `(Some value)`
;; when the key is in the map and `(None)` when it is not. It returns
;; `(Some value)` to set the entry, or `(None)` to remove it.
(define (ordmap-alter m key f)
  (let* ([old (ordmap-get m key missing)]
         [result (f (if (eq? old missing)
                        (None)
                        (Some old)))])
    (cond
      [(Some? result) (ordmap-insert m key (Some->value result))]
      [(eq? old missing) m]
      [else (ordmap-remove m key)])))

;; Returns two values: the entry with the smallest key, and the map without
;; it. The entry is #f for an empty map.
(define (ordmap-without-min m)
  (let ([entry (ordmap-min m)])
    (if entry
        (values entry (ordmap-remove m (car entry)))
        (values #f m))))

;; Returns two values: the entry with the largest key, and the map without it.
(define (ordmap-without-max m)
  (let ([entry (ordmap-max m)])
    (if entry
        (values entry (ordmap-remove m (car entry)))
        (values #f m))))

;;; Iteration

;; Calls `(f key value acc)` on every entry in ascending key order, and
;; returns the last result.
(define (ordmap-fold m f init)
  (node-fold (ordmap-root m) f init))

;; Like `ordmap-fold`, in descending key order.
(define (ordmap-fold-right m f init)
  (node-fold-right (ordmap-root m) f init))

;; Calls `(f key value)` on every entry in ascending key order.
(define (ordmap-for-each m f)
  (node-fold (ordmap-root m)
             (lambda (k v acc)
               (f k v)
               acc)
             #f)
  void)

;; The entries as a list of `(key . value)` pairs in ascending key order.
(define (ordmap->list m)
  (ordmap-fold-right m (lambda (k v acc) (cons (cons k v) acc)) '()))

(define (ordmap-keys m)
  (ordmap-fold-right m (lambda (k v acc) (cons k acc)) '()))

;; The values, in ascending order of their keys.
(define (ordmap-values m)
  (ordmap-fold-right m (lambda (k v acc) (cons v acc)) '()))

;; The entries whose keys fall in a range, as a list of `(key . value)` pairs
;; in ascending key order. `#:from` is an inclusive lower bound and `#:above`
;; an exclusive one; `#:to` is an inclusive upper bound and `#:below` an
;; exclusive one. A side with no bound given is unbounded.
;;
;; (ordmap-range m #:from 2 #:below 5) is the Rust `map.range(2..5)`.
(define (ordmap-range m
                      #:from [from unbounded]
                      #:above [above unbounded]
                      #:to [to unbounded]
                      #:below [below unbounded])
  (define-values (low low-kind)
    (cond
      [(not (eq? from unbounded)) (values from 'included)]
      [(not (eq? above unbounded)) (values above 'excluded)]
      [else (values #f 'unbounded)]))
  (define-values (high high-kind)
    (cond
      [(not (eq? to unbounded)) (values to 'included)]
      [(not (eq? below unbounded)) (values below 'excluded)]
      [else (values #f 'unbounded)]))
  (reverse (node-fold-range (ordmap-root m)
                            (ordmap-compare m)
                            low
                            low-kind
                            high
                            high-kind
                            (lambda (k v acc) (cons (cons k v) acc))
                            '())))

;;; Combining maps
;;
;; These take the ordering of the first map, and assume the second map is
;; ordered the same way.

;; Walks two maps in key order at once and builds a map from the entries the
;; three callbacks keep. Each callback returns the value to keep, or `missing`
;; to drop the key: `(left key value)` for a key only in `a`, `(right key
;; value)` for a key only in `b`, and `(both key a-value b-value)`.
(define (merge-maps a b left right both)
  (define compare (ordmap-compare a))
  (define (keep key value acc count next)
    (if (eq? value missing)
        (next acc count)
        (next (cons (cons key value) acc) (+ count 1))))
  (let loop ([ca (cursor-first (ordmap-root a))] [cb (cursor-first (ordmap-root b))] [acc '()] [count 0])
    (cond
      [(and (not ca) (not cb)) (reversed->ordmap compare acc count)]
      [(not cb)
       (keep (cursor-key ca)
             (left (cursor-key ca) (cursor-value ca))
             acc
             count
             (lambda (acc count) (loop (cursor-next ca) cb acc count)))]
      [(not ca)
       (keep (cursor-key cb)
             (right (cursor-key cb) (cursor-value cb))
             acc
             count
             (lambda (acc count) (loop ca (cursor-next cb) acc count)))]
      [else
       (let ([c (compare (cursor-key ca) (cursor-key cb))])
         (cond
           [(< c 0)
            (keep (cursor-key ca)
                  (left (cursor-key ca) (cursor-value ca))
                  acc
                  count
                  (lambda (acc count) (loop (cursor-next ca) cb acc count)))]
           [(> c 0)
            (keep (cursor-key cb)
                  (right (cursor-key cb) (cursor-value cb))
                  acc
                  count
                  (lambda (acc count) (loop ca (cursor-next cb) acc count)))]
           [else
            (keep (cursor-key ca)
                  (both (cursor-key ca) (cursor-value ca) (cursor-value cb))
                  acc
                  count
                  (lambda (acc count) (loop (cursor-next ca) (cursor-next cb) acc count)))]))])))

(define (keep-value key value)
  value)

(define (drop-value key value)
  missing)

;; The entries of both maps. For a key in both, the value from `a` is kept.
;;
;; The smaller map is inserted into the larger one, so the result shares most
;; of its structure with the larger map.
(define (ordmap-union a b)
  (if (>= (ordmap-size a) (ordmap-size b))
      (ordmap-fold b
                   (lambda (k v acc)
                     (if (ordmap-contains? acc k)
                         acc
                         (ordmap-insert acc k v)))
                   a)
      (ordmap-fold a (lambda (k v acc) (ordmap-insert acc k v)) b)))

;; The entries of both maps. For a key in both, the value is
;; `(f a-value b-value)`.
(define (ordmap-union-with a b f)
  (ordmap-union-with-key a b (lambda (k x y) (f x y))))

;; Like `ordmap-union-with`, with `(f key a-value b-value)`.
(define (ordmap-union-with-key a b f)
  (merge-maps a b keep-value keep-value f))

;; The union of a list of maps. Earlier maps win for keys in more than one.
(define (ordmap-unions maps)
  (if (null? maps)
      (ordmap)
      (let loop ([acc (car maps)] [maps (cdr maps)])
        (if (null? maps)
            acc
            (loop (ordmap-union acc (car maps)) (cdr maps))))))

;; The entries whose keys are in exactly one of the two maps.
(define (ordmap-symmetric-difference a b)
  (merge-maps a b keep-value keep-value (lambda (k x y) missing)))

;; Like `ordmap-symmetric-difference`, but a key in both maps is passed to
;; `(f key a-value b-value)`, which returns `(Some value)` to keep the key
;; with that value or `(None)` to drop it.
(define (ordmap-symmetric-difference-with-key a b f)
  (merge-maps a
              b
              keep-value
              keep-value
              (lambda (k x y)
                (let ([result (f k x y)])
                  (if (Some? result)
                      (Some->value result)
                      missing)))))

;; The entries of `a` whose keys are not in `b`.
(define (ordmap-relative-complement a b)
  (ordmap-fold b (lambda (k v acc) (ordmap-remove acc k)) a))

;; The entries of `a` whose keys are also in `b`, with the values from `a`.
(define (ordmap-intersection a b)
  (merge-maps a b drop-value drop-value (lambda (k x y) x)))

;; The keys in both maps, with the values `(f a-value b-value)`.
(define (ordmap-intersection-with a b f)
  (merge-maps a b drop-value drop-value (lambda (k x y) (f x y))))

;; The keys in both maps, with the values `(f key a-value b-value)`.
(define (ordmap-intersection-with-key a b f)
  (merge-maps a b drop-value drop-value f))

;;; Splitting

(define (range->ordmap m low low-kind high high-kind)
  (define count 0)
  (define entries
    (node-fold-range (ordmap-root m)
                     (ordmap-compare m)
                     low
                     low-kind
                     high
                     high-kind
                     (lambda (k v acc)
                       (set! count (+ count 1))
                       (cons (cons k v) acc))
                     '()))
  (reversed->ordmap (ordmap-compare m) entries count))

;; Returns two maps: the entries with keys below `key`, and those with keys
;; above it. An entry for `key` itself is in neither.
(define (ordmap-split m key)
  (values (range->ordmap m #f 'unbounded key 'excluded)
          (range->ordmap m key 'excluded #f 'unbounded)))

;; Like `ordmap-split`, with the `(key . value)` entry for `key`, or #f, as a
;; value in between the two maps.
(define (ordmap-split-lookup m key)
  (values (range->ordmap m #f 'unbounded key 'excluded)
          (ordmap-entry m key)
          (range->ordmap m key 'excluded #f 'unbounded)))

;; The `n` entries with the smallest keys.
(define (ordmap-take m n)
  (let ([n (max 0 (min n (ordmap-size m)))])
    (let loop ([c (cursor-first (ordmap-root m))] [i 0] [acc '()])
      (if (< i n)
          (loop (cursor-next c) (+ i 1) (cons (cons (cursor-key c) (cursor-value c)) acc))
          (reversed->ordmap (ordmap-compare m) acc n)))))

;; Everything but the `n` entries with the smallest keys.
(define (ordmap-skip m n)
  (define keep (- (ordmap-size m) (max 0 (min n (ordmap-size m)))))
  (define taken 0)
  (define entries
    (ordmap-fold-right m
                       (lambda (k v acc)
                         (if (< taken keep)
                             (begin
                               (set! taken (+ taken 1))
                               (cons (cons k v) acc))
                             acc))
                       '()))
  (sorted->ordmap (ordmap-compare m) entries keep))

;;; Comparing maps

;; The differences between two maps, in key order, as a list of
;;
;;   (add key value)                  the key is only in `b`
;;   (remove key value)               the key is only in `a`
;;   (update key a-value b-value)     the key is in both, with different values
;;
;; Values are compared with `value-equal?`. Subtrees that the two maps share
;; are skipped without being visited, so diffing a map against a slightly
;; changed copy of itself costs far less than visiting every entry.
(define (ordmap-diff a b #:value-equal? [value-equal? equal?])
  (define compare (ordmap-compare a))
  (let loop ([ca (cursor-first (ordmap-root a))] [cb (cursor-first (ordmap-root b))] [acc '()])
    (cond
      [(and (not ca) (not cb)) (reverse acc)]
      [(not cb) (loop (cursor-next ca) cb (cons (list 'remove (cursor-key ca) (cursor-value ca)) acc))]
      [(not ca) (loop ca (cursor-next cb) (cons (list 'add (cursor-key cb) (cursor-value cb)) acc))]
      [else
       (let ([c (compare (cursor-key ca) (cursor-key cb))])
         (cond
           [(< c 0)
            (loop (cursor-next ca) cb (cons (list 'remove (cursor-key ca) (cursor-value ca)) acc))]
           [(> c 0)
            (loop ca (cursor-next cb) (cons (list 'add (cursor-key cb) (cursor-value cb)) acc))]
           [else
            (let-values ([(next-a next-b) (cursors-advance-skipping-shared ca cb)])
              (loop next-a
                    next-b
                    (if (value-equal? (cursor-value ca) (cursor-value cb))
                        acc
                        (cons (list 'update (cursor-key ca) (cursor-value ca) (cursor-value cb))
                              acc))))]))])))

;; Whether two maps hold the same keys with the same values. Two equal maps
;; can be shaped differently inside, so `equal?` is not the right test.
(define (ordmap=? a b #:value-equal? [value-equal? equal?])
  (define compare (ordmap-compare a))
  (and (= (ordmap-size a) (ordmap-size b))
       (let loop ([ca (cursor-first (ordmap-root a))] [cb (cursor-first (ordmap-root b))])
         (cond
           [(and (not ca) (not cb)) #t]
           [(not (and ca cb)) #f]
           [(not (= 0 (compare (cursor-key ca) (cursor-key cb)))) #f]
           [(not (value-equal? (cursor-value ca) (cursor-value cb))) #f]
           [else
            (let-values ([(next-a next-b) (cursors-advance-skipping-shared ca cb)])
              (loop next-a next-b))]))))

;; Whether every key of `a` is also in `b`, with values for which
;; `(value-equal? a-value b-value)` holds.
(define (ordmap-submap-by? a b value-equal?)
  (define compare (ordmap-compare b))
  (define root (ordmap-root b))
  (and (<= (ordmap-size a) (ordmap-size b))
       (let loop ([c (cursor-first (ordmap-root a))])
         (or (not c)
             (let ([other (node-lookup root compare (cursor-key c) missing)])
               (and (not (eq? other missing))
                    (value-equal? (cursor-value c) other)
                    (loop (cursor-next c))))))))

;; Whether every entry of `a` is also in `b`.
(define (ordmap-submap? a b)
  (ordmap-submap-by? a b equal?))

;; Like `ordmap-submap-by?`, and `b` also has keys that `a` does not.
(define (ordmap-proper-submap-by? a b value-equal?)
  (and (< (ordmap-size a) (ordmap-size b)) (ordmap-submap-by? a b value-equal?)))

(define (ordmap-proper-submap? a b)
  (ordmap-proper-submap-by? a b equal?))

;; Checks the invariants of the tree, raising an error when one does not
;; hold. For tests.
(define (ordmap-check-sane m)
  (let ([count (node-check-sane (ordmap-root m) (ordmap-compare m) #t)])
    (unless (= count (ordmap-size m))
      (error "ord: invariant broken: size is" (ordmap-size m) "but the tree holds" count))
    #t))
