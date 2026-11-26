;; Tests for the ordered map and set.
;;
;; Run with `steel cogs/ord/tests.scm`. The script exits with an error when a
;; check fails.
;;
;; Three kinds of test:
;;   - examples carried over from the doc comments and unit tests in
;;     `src/ord/map.rs` and `src/ord/set.rs`;
;;   - the regression test for `OrdMap::diff` skipping entries after a run of
;;     shared nodes (upstream issue #161);
;;   - randomised runs that apply the same operations to a map and to a plain
;;     sorted association list, and compare the two after every step.

(require "steel/tests/unit-test.scm"
         "ordmap.scm"
         "ordset.scm")

;;; Helpers

;; A small linear congruential generator, so runs are repeatable.
(define rng-state 12345)

(define (seed! n)
  (set! rng-state n))

(define (rand n)
  (set! rng-state (modulo (+ (* rng-state 1103515245) 12345) 2147483648))
  (modulo (quotient rng-state 65536) n))

(define (range-list from to)
  (let loop ([i (- to 1)] [acc '()])
    (if (< i from)
        acc
        (loop (- i 1) (cons i acc)))))

;; What `display` prints for a value.
(define (shown x)
  (let ([port (open-output-string)])
    (display x port)
    (get-output-string port)))

;; The model: an association list kept sorted by integer key.
(define (model-insert model k v)
  (cond
    [(null? model) (list (cons k v))]
    [(< k (caar model)) (cons (cons k v) model)]
    [(= k (caar model)) (cons (cons k v) (cdr model))]
    [else (cons (car model) (model-insert (cdr model) k v))]))

(define (model-remove model k)
  (filter (lambda (entry) (not (= k (car entry)))) model))

(define (model-ref model k)
  (let ([entry (assoc k model)])
    (if entry
        (cdr entry)
        #f)))

(define (model-has? model k)
  (if (assoc k model) #t #f))

(define (last-or-false lst)
  (if (null? lst)
      #f
      (car (reverse lst))))

(define (first-or-false lst)
  (if (null? lst)
      #f
      (car lst)))

;; What `ordmap-diff` should return, worked out from two sorted association
;; lists.
(define (model-diff a b)
  (cond
    [(and (null? a) (null? b)) '()]
    [(null? b) (cons (list 'remove (caar a) (cdar a)) (model-diff (cdr a) b))]
    [(null? a) (cons (list 'add (caar b) (cdar b)) (model-diff a (cdr b)))]
    [(< (caar a) (caar b)) (cons (list 'remove (caar a) (cdar a)) (model-diff (cdr a) b))]
    [(> (caar a) (caar b)) (cons (list 'add (caar b) (cdar b)) (model-diff a (cdr b)))]
    [(equal? (cdar a) (cdar b)) (model-diff (cdr a) (cdr b))]
    [else (cons (list 'update (caar a) (cdar a) (cdar b)) (model-diff (cdr a) (cdr b)))]))

;; Runs `(step i)` for each `i` in a list and returns 'ok, or the first
;; result that is not 'ok. Keeps a long loop down to one line of test output.
(define (all-ok items step)
  (cond
    [(null? items) 'ok]
    [else
     (let ([result (step (car items))])
       (if (eq? result 'ok)
           (all-ok (cdr items) step)
           result))]))

(define (expect what expected found)
  (if (equal? expected found)
      'ok
      (list what 'expected expected 'found found)))

;; Checks several things in order and returns the first that is not 'ok.
(define (first-failure . results)
  (let loop ([results results])
    (cond
      [(null? results) 'ok]
      [(eq? (car results) 'ok) (loop (cdr results))]
      [else (car results)])))

(define (numbered n)
  (list->ordmap (map (lambda (i) (cons (* i 10) 0)) (range-list 0 n))))

;;; Examples from the Rust docs and unit tests

(define small (ordmap 1 'a 3 'c 5 'e))

(check-equal? "constructor sorts its entries" (ordmap->list (ordmap 3 'c 1 'a 2 'b)) '((1 . a) (2 . b) (3 . c)))
(check-equal? "empty map" (list (ordmap-empty? (ordmap)) (ordmap-length (ordmap)) (ordmap->list (ordmap))) '(#t 0 ()))
(check-equal? "length" (ordmap-length small) 3)
(check-equal? "ref" (ordmap-ref small 3) 'c)
(check-equal? "try-get on a missing key" (ordmap-try-get small 4) #f)
(check-equal? "get with a default" (ordmap-get small 4 'none) 'none)
(check-equal? "entry" (ordmap-entry small 5) '(5 . e))
(check-equal? "contains?" (list (ordmap-contains? small 1) (ordmap-contains? small 2)) '(#t #f))
(check-err? "ref on a missing key is an error" (ordmap-ref small 4) 'unreachable)
(check-equal? "a #f value is still a present key" (ordmap-contains? (ordmap 1 #f) 1) #t)

(check-equal? "min and max" (list (ordmap-min small) (ordmap-max small)) '((1 . a) (5 . e)))
(check-equal? "min and max of an empty map" (list (ordmap-min (ordmap)) (ordmap-max (ordmap))) '(#f #f))
(check-equal? "prev falls back to the closest smaller key" (ordmap-prev small 4) '(3 . c))
(check-equal? "prev returns an exact match" (ordmap-prev small 3) '(3 . c))
(check-equal? "prev below every key" (ordmap-prev small 0) #f)
(check-equal? "next falls back to the closest larger key" (ordmap-next small 4) '(5 . e))
(check-equal? "next returns an exact match" (ordmap-next small 5) '(5 . e))
(check-equal? "next above every key" (ordmap-next small 6) #f)

(check-equal? "insert replaces a value and keeps the length"
              (let ([m (ordmap-insert small 3 'z)]) (list (ordmap-ref m 3) (ordmap-length m)))
              '(z 3))
(check-equal? "insert leaves the original map alone"
              (begin
                (ordmap-insert small 9 'new)
                (ordmap->list small))
              '((1 . a) (3 . c) (5 . e)))
(check-equal? "remove" (ordmap->list (ordmap-remove small 3)) '((1 . a) (5 . e)))
(check-equal? "removing a missing key returns the same map" (eq? small (ordmap-remove small 4)) #t)
(check-equal? "extract"
              (call-with-values (lambda () (ordmap-extract small 3)) (lambda (entry m) (list entry (ordmap->list m))))
              '((3 . c) ((1 . a) (5 . e))))
(check-equal? "extract of a missing key"
              (call-with-values (lambda () (ordmap-extract small 4)) (lambda (entry m) (list entry (eq? m small))))
              '(#f #t))
(check-equal? "update-with on a new key" (ordmap-ref (ordmap-update-with (ordmap 1 10) 2 5 +) 2) 5)
(check-equal? "update-with on an existing key" (ordmap-ref (ordmap-update-with (ordmap 1 10) 1 5 +) 1) 15)
(check-equal? "update-with-key" (ordmap-ref (ordmap-update-with-key (ordmap 1 10) 1 5 list) 1) '(1 10 5))
(check-equal? "alter sets a new key"
              (ordmap->list (ordmap-alter small 2 (lambda (old) (Some 'b))))
              '((1 . a) (2 . b) (3 . c) (5 . e)))
(check-equal? "alter sees the current value"
              (ordmap-ref (ordmap-alter (ordmap 1 10) 1 (lambda (old) (Some (+ 1 (Some->value old))))) 1)
              11)
(check-equal? "alter removes a key" (ordmap->list (ordmap-alter small 3 (lambda (old) (None)))) '((1 . a) (5 . e)))
(check-equal? "alter leaves a missing key missing"
              (eq? small (ordmap-alter small 2 (lambda (old) (None))))
              #t)
(check-equal? "without-min"
              (call-with-values (lambda () (ordmap-without-min small)) (lambda (entry m) (list entry (ordmap-keys m))))
              '((1 . a) (3 5)))
(check-equal? "without-max"
              (call-with-values (lambda () (ordmap-without-max small)) (lambda (entry m) (list entry (ordmap-keys m))))
              '((5 . e) (1 3)))
(check-equal? "without-min of an empty map"
              (call-with-values (lambda () (ordmap-without-min (ordmap))) (lambda (entry m) (list entry (ordmap-length m))))
              '(#f 0))

(check-equal? "keys and values" (list (ordmap-keys small) (ordmap-values small)) '((1 3 5) (a c e)))
(check-equal? "fold runs in ascending order" (ordmap-fold small (lambda (k v acc) (cons k acc)) '()) '(5 3 1))
(check-equal? "fold-right runs in descending order" (ordmap-fold-right small (lambda (k v acc) (cons k acc)) '()) '(1 3 5))
(check-equal? "for-each"
              (let ([seen '()])
                (ordmap-for-each small (lambda (k v) (set! seen (cons v seen))))
                seen)
              '(e c a))

;; The `range` test: a map of 1..5 to k + 1.
(define counting (ordmap 1 2 2 3 3 4 4 5 5 6))
(check-equal? "range with no bounds" (ordmap-range counting) '((1 . 2) (2 . 3) (3 . 4) (4 . 5) (5 . 6)))
(check-equal? "range below" (ordmap-range counting #:below 4) '((1 . 2) (2 . 3) (3 . 4)))
(check-equal? "range to" (ordmap-range counting #:to 3) '((1 . 2) (2 . 3) (3 . 4)))
(check-equal? "range below past the end" (ordmap-range counting #:below 6) '((1 . 2) (2 . 3) (3 . 4) (4 . 5) (5 . 6)))
(check-equal? "range from" (ordmap-range counting #:from 4) '((4 . 5) (5 . 6)))
(check-equal? "range above" (ordmap-range counting #:above 4) '((5 . 6)))
(check-equal? "range from and below" (ordmap-range counting #:from 2 #:below 5) '((2 . 3) (3 . 4) (4 . 5)))
(check-equal? "range above and to" (ordmap-range counting #:above 2 #:to 5) '((3 . 4) (4 . 5) (5 . 6)))
(check-equal? "empty range" (ordmap-range counting #:from 3 #:below 3) '())
(check-equal? "range outside the keys" (ordmap-range counting #:from 10) '())

(define left (ordmap 1 'a 2 'b))
(define right (ordmap 2 'z 3 'c))
(check-equal? "union keeps the left value" (ordmap->list (ordmap-union left right)) '((1 . a) (2 . b) (3 . c)))
(check-equal? "union keeps the left value when the right map is larger"
              (ordmap->list (ordmap-union left (ordmap 2 'z 3 'c 4 'd)))
              '((1 . a) (2 . b) (3 . c) (4 . d)))
(check-equal? "union-with" (ordmap->list (ordmap-union-with (ordmap 1 1 2 2) (ordmap 2 10 3 3) +)) '((1 . 1) (2 . 12) (3 . 3)))
(check-equal? "union-with-key"
              (ordmap->list (ordmap-union-with-key (ordmap 1 1 2 2) (ordmap 2 10 3 3) list))
              '((1 . 1) (2 2 2 10) (3 . 3)))
(check-equal? "unions" (ordmap->list (ordmap-unions (list left right (ordmap 9 'i)))) '((1 . a) (2 . b) (3 . c) (9 . i)))
(check-equal? "unions of nothing" (ordmap-length (ordmap-unions '())) 0)
(check-equal? "symmetric-difference" (ordmap->list (ordmap-symmetric-difference left right)) '((1 . a) (3 . c)))
(check-equal? "symmetric-difference-with-key"
              (ordmap->list (ordmap-symmetric-difference-with-key (ordmap 1 1 2 2 3 3)
                                                                   (ordmap 2 2 3 30 4 4)
                                                                   (lambda (k a b)
                                                                     (if (= a b)
                                                                         (None)
                                                                         (Some (+ a b))))))
              '((1 . 1) (3 . 33) (4 . 4)))
(check-equal? "relative-complement" (ordmap->list (ordmap-relative-complement left right)) '((1 . a)))
(check-equal? "intersection keeps the left value" (ordmap->list (ordmap-intersection left right)) '((2 . b)))
(check-equal? "intersection-with" (ordmap->list (ordmap-intersection-with (ordmap 1 1 2 2) (ordmap 2 10 3 3) +)) '((2 . 12)))
(check-equal? "intersection-with-key"
              (ordmap->list (ordmap-intersection-with-key (ordmap 1 1 2 2) (ordmap 2 10 3 3) list))
              '((2 2 2 10)))

(check-equal? "split"
              (call-with-values (lambda () (ordmap-split counting 3)) (lambda (l r) (list (ordmap-keys l) (ordmap-keys r))))
              '((1 2) (4 5)))
(check-equal? "split on a missing key"
              (call-with-values (lambda () (ordmap-split (ordmap 1 1 3 3) 2))
                                (lambda (l r) (list (ordmap-keys l) (ordmap-keys r))))
              '((1) (3)))
(check-equal? "split-lookup"
              (call-with-values (lambda () (ordmap-split-lookup counting 3))
                                (lambda (l entry r) (list (ordmap-keys l) entry (ordmap-keys r))))
              '((1 2) (3 . 4) (4 5)))
(check-equal? "take" (ordmap-keys (ordmap-take counting 2)) '(1 2))
(check-equal? "take more than there is" (ordmap-keys (ordmap-take counting 99)) '(1 2 3 4 5))
(check-equal? "skip" (ordmap-keys (ordmap-skip counting 2)) '(3 4 5))
(check-equal? "skip more than there is" (ordmap-keys (ordmap-skip counting 99)) '())

(check-equal? "submap" (ordmap-submap? (ordmap 1 'a) left) #t)
(check-equal? "submap needs equal values" (ordmap-submap? (ordmap 1 'x) left) #f)
(check-equal? "submap-by" (ordmap-submap-by? (ordmap 1 'x) left (lambda (a b) #t)) #t)
(check-equal? "a map is a submap of itself, but not a proper one"
              (list (ordmap-submap? left left) (ordmap-proper-submap? left left))
              '(#t #f))
(check-equal? "proper submap" (ordmap-proper-submap? (ordmap 1 'a) left) #t)

(check-equal? "maps built in different orders are equal"
              (ordmap=? (list->ordmap (map (lambda (i) (cons i i)) (range-list 0 200)))
                        (list->ordmap (map (lambda (i) (cons i i)) (reverse (range-list 0 200)))))
              #t)
(check-equal? "maps with different values are not equal" (ordmap=? (ordmap 1 'a) (ordmap 1 'b)) #f)
(check-equal? "maps with different keys are not equal" (ordmap=? (ordmap 1 'a) (ordmap 2 'a)) #f)
(check-equal? "maps of different lengths are not equal" (ordmap=? (ordmap 1 'a) (ordmap 1 'a 2 'b)) #f)
(check-equal? "value-equal? is used by =?"
              (ordmap=? (ordmap 1 1.0) (ordmap 1 1) #:value-equal? =)
              #t)

(check-equal? "diff of small maps"
              (ordmap-diff (ordmap 1 'a 2 'b 3 'c) (ordmap 2 'z 3 'c 4 'd))
              '((remove 1 a) (update 2 b z) (add 4 d)))
(check-equal? "diff of a map with itself" (ordmap-diff counting counting) '())
(check-equal? "diff against an empty map" (ordmap-diff (ordmap) (ordmap 1 'a)) '((add 1 a)))

(check-equal? "list->ordmap keeps the last value for a repeated key"
              (ordmap->list (list->ordmap '((2 . a) (1 . b) (2 . c))))
              '((1 . b) (2 . c)))
(check-equal? "printing" (shown (ordmap 2 'b 1 'a)) "#<ordmap (1 . a) (2 . b)>")

;;; Orderings

(check-equal? "string keys" (ordmap-keys (ordmap "pear" 1 "apple" 2 "fig" 3)) '("apple" "fig" "pear"))
(check-equal? "symbol keys" (ordmap-keys (ordmap 'pear 1 'apple 2 'fig 3)) '(apple fig pear))
(check-equal? "character keys" (ordmap-keys (ordmap #\c 1 #\a 2 #\b 3)) '(#\a #\b #\c))
(check-equal? "list keys compare element by element"
              (ordmap-keys (ordmap '(1 2) 'a '(1) 'b '(0 9) 'c '(1 1 5) 'd))
              '((0 9) (1) (1 1 5) (1 2)))
(check-equal? "mixed numeric keys" (ordmap-keys (ordmap 2 'a 1.5 'b 1 'c)) '(1 1.5 2))
(check-equal? "keys of different kinds are ordered by kind"
              (ordmap-keys (ordmap 'sym 1 "str" 2 10 3 #t 4 #\c 5))
              '(#t 10 #\c "str" sym))
(check-equal? "default-compare is antisymmetric"
              (list (default-compare 1 2) (default-compare 2 1) (default-compare 2 2))
              '(-1 1 0))

(define (descending a b)
  (- b a))

(check-equal? "custom ordering" (ordmap-keys (ordmap-by descending 1 'a 3 'c 2 'b)) '(3 2 1))
(check-equal? "custom ordering is used by lookups"
              (let ([m (ordmap-by descending 1 'a 3 'c 2 'b)])
                (list (ordmap-ref m 2) (ordmap-min m) (ordmap-prev m 10) (ordmap-range m #:from 3 #:below 1)))
              '(b (3 . c) #f ((3 . c) (2 . b))))
(check-equal? "list->ordmap with a custom ordering"
              (ordmap-keys (list->ordmap '((1 . a) (2 . b)) #:compare descending))
              '(2 1))

;;; Diff against copies that share structure (upstream issue #161)
;;
;; An entry sitting right after a run of shared nodes must still be compared.
;; Every key of each map is updated, removed, and removed with a new key
;; inserted just above it, and each result is diffed against the original.

(define (diff-shared-structure n)
  (define a (numbered n))
  (define a-list (ordmap->list a))
  (define keys (ordmap-keys a))
  (first-failure
   (all-ok keys
           (lambda (k)
             (let ([b (ordmap-insert a k 1)])
               (first-failure (expect (list 'update k) (model-diff a-list (ordmap->list b)) (ordmap-diff a b))
                              (expect (list 'update-equal k) #f (ordmap=? a b))))))
   (all-ok keys
           (lambda (k)
             (let ([b (ordmap-remove a k)])
               (first-failure (expect (list 'remove k) (model-diff a-list (ordmap->list b)) (ordmap-diff a b))
                              (expect (list 'remove-equal k) #f (ordmap=? a b))))))
   (all-ok keys
           (lambda (k)
             (let ([b (ordmap-insert (ordmap-remove a k) (+ k 5) 7)])
               (first-failure (expect (list 'remove-insert k) (model-diff a-list (ordmap->list b)) (ordmap-diff a b))
                              (expect (list 'remove-insert-reversed k)
                                      (model-diff (ordmap->list b) a-list)
                                      (ordmap-diff b a))))))))

(check-equal? "diff with shared structure, 17 entries" (diff-shared-structure 17) 'ok)
(check-equal? "diff with shared structure, 40 entries" (diff-shared-structure 40) 'ok)
(check-equal? "diff with shared structure, 100 entries" (diff-shared-structure 100) 'ok)
(check-equal? "diff with shared structure, 700 entries" (diff-shared-structure 700) 'ok)

;;; Randomised runs against the model

;; Applies `steps` random inserts and removes, with keys below `key-space`,
;; to a map and to the model. After every step the tree's invariants are
;; checked and the map is compared with the model.
(define (random-ops seed steps key-space)
  (seed! seed)
  (let loop ([i 0] [m (ordmap)] [model '()])
    (if (= i steps)
        (list 'ok m model)
        (let* ([k (rand key-space)]
               [insert? (< (rand 3) 2)]
               [next-m (if insert?
                           (ordmap-insert m k i)
                           (ordmap-remove m k))]
               [next-model (if insert?
                               (model-insert model k i)
                               (model-remove model k))])
          (ordmap-check-sane next-m)
          (let ([result (first-failure (expect (list 'entries 'step i) next-model (ordmap->list next-m))
                                       (expect (list 'length 'step i) (length next-model) (ordmap-length next-m)))])
            (if (eq? result 'ok)
                (loop (+ i 1) next-m next-model)
                (list result m model)))))))

(check-equal? "random inserts and removes, dense keys" (car (random-ops 1 600 40)) 'ok)
(check-equal? "random inserts and removes, sparse keys" (car (random-ops 2 600 100000)) 'ok)
(check-equal? "random inserts and removes, medium keys" (car (random-ops 3 1500 300)) 'ok)

;; Compares every query against the model for one map.
(define (queries-agree m model key-space)
  (define keys (range-list -1 (+ key-space 1)))
  (first-failure
   (all-ok keys (lambda (k) (expect (list 'try-get k) (model-ref model k) (ordmap-try-get m k))))
   (all-ok keys (lambda (k) (expect (list 'contains? k) (model-has? model k) (ordmap-contains? m k))))
   (all-ok keys
           (lambda (k)
             (expect (list 'prev k)
                     (last-or-false (filter (lambda (entry) (<= (car entry) k)) model))
                     (ordmap-prev m k))))
   (all-ok keys
           (lambda (k)
             (expect (list 'next k)
                     (first-or-false (filter (lambda (entry) (>= (car entry) k)) model))
                     (ordmap-next m k))))
   (all-ok keys
           (lambda (k)
             (first-failure
              (expect (list 'range-from k) (filter (lambda (e) (>= (car e) k)) model) (ordmap-range m #:from k))
              (expect (list 'range-above k) (filter (lambda (e) (> (car e) k)) model) (ordmap-range m #:above k))
              (expect (list 'range-to k) (filter (lambda (e) (<= (car e) k)) model) (ordmap-range m #:to k))
              (expect (list 'range-below k) (filter (lambda (e) (< (car e) k)) model) (ordmap-range m #:below k))
              (expect (list 'range-window k)
                      (filter (lambda (e) (and (>= (car e) k) (< (car e) (+ k 7)))) model)
                      (ordmap-range m #:from k #:below (+ k 7)))
              (expect (list 'range-window-inclusive k)
                      (filter (lambda (e) (and (> (car e) k) (<= (car e) (+ k 7)))) model)
                      (ordmap-range m #:above k #:to (+ k 7))))))
   (all-ok keys
           (lambda (k)
             (call-with-values (lambda () (ordmap-split-lookup m k))
                               (lambda (l entry r)
                                 (ordmap-check-sane l)
                                 (ordmap-check-sane r)
                                 (first-failure
                                  (expect (list 'split-left k) (filter (lambda (e) (< (car e) k)) model) (ordmap->list l))
                                  (expect (list 'split-entry k) (if (assoc k model) (assoc k model) #f) entry)
                                  (expect (list 'split-right k)
                                          (filter (lambda (e) (> (car e) k)) model)
                                          (ordmap->list r)))))))
   (all-ok (range-list 0 (+ 2 (length model)))
           (lambda (n)
             (let ([taken (ordmap-take m n)]
                   [skipped (ordmap-skip m n)])
               (ordmap-check-sane taken)
               (ordmap-check-sane skipped)
               (first-failure (expect (list 'take n) (take model (min n (length model))) (ordmap->list taken))
                              (expect (list 'skip n) (drop model (min n (length model))) (ordmap->list skipped))))))
   (expect 'min (first-or-false model) (ordmap-min m))
   (expect 'max (last-or-false model) (ordmap-max m))
   (expect 'keys (map car model) (ordmap-keys m))
   (expect 'values (map cdr model) (ordmap-values m))))

(define (queries-after seed steps key-space)
  (let ([run (random-ops seed steps key-space)])
    (if (eq? (car run) 'ok)
        (queries-agree (cadr run) (caddr run) key-space)
        (car run))))

(check-equal? "queries agree with the model, one leaf" (queries-after 4 12 30) 'ok)
(check-equal? "queries agree with the model, two levels" (queries-after 5 400 150) 'ok)
(check-equal? "queries agree with the model, three levels" (queries-after 6 1500 420) 'ok)

;; Compares the operations that combine two maps against the model, for two
;; maps built from different random runs.
(define (combinations-agree seed-a seed-b steps key-space)
  (define run-a (random-ops seed-a steps key-space))
  (define run-b (random-ops seed-b steps key-space))
  (define a (cadr run-a))
  (define b (cadr run-b))
  (define model-a (caddr run-a))
  (define model-b (caddr run-b))
  (define (in-a? e)
    (model-has? model-a (car e)))
  (define (in-b? e)
    (model-has? model-b (car e)))
  (define (checked m)
    (ordmap-check-sane m)
    (ordmap->list m))
  (define union-model
    (foldl (lambda (e acc) (model-insert acc (car e) (cdr e))) model-b model-a))
  (first-failure
   (expect 'union union-model (checked (ordmap-union a b)))
   (expect 'union-flipped
           (foldl (lambda (e acc) (model-insert acc (car e) (cdr e))) model-a model-b)
           (checked (ordmap-union b a)))
   (expect 'union-with
           (map (lambda (e)
                  (if (and (in-a? e) (in-b? e))
                      (cons (car e) (+ (model-ref model-a (car e)) (model-ref model-b (car e))))
                      e))
                union-model)
           (checked (ordmap-union-with a b +)))
   (expect 'intersection (filter in-b? model-a) (checked (ordmap-intersection a b)))
   (expect 'intersection-with
           (map (lambda (e) (cons (car e) (- (cdr e) (model-ref model-b (car e))))) (filter in-b? model-a))
           (checked (ordmap-intersection-with a b -)))
   (expect 'relative-complement (filter (lambda (e) (not (in-b? e))) model-a) (checked (ordmap-relative-complement a b)))
   (expect 'symmetric-difference
           (filter (lambda (e) (not (and (in-a? e) (in-b? e)))) union-model)
           (checked (ordmap-symmetric-difference a b)))
   (expect 'diff (model-diff model-a model-b) (ordmap-diff a b))
   (expect 'diff-flipped (model-diff model-b model-a) (ordmap-diff b a))
   (expect 'equal (equal? model-a model-b) (ordmap=? a b))
   (expect 'submap #t (ordmap-submap? (ordmap-intersection a b) a))
   (expect 'submap-of-union #t (ordmap-submap? a (ordmap-union a b)))))

(check-equal? "combining maps agrees with the model, small" (combinations-agree 7 8 60 40) 'ok)
(check-equal? "combining maps agrees with the model, overlapping" (combinations-agree 9 10 700 500) 'ok)
(check-equal? "combining maps agrees with the model, lopsided"
              (let ([big (cadr (random-ops 11 900 2000))]
                    [little (cadr (random-ops 12 20 2000))])
                (first-failure (expect 'union-length
                                       (length (ordmap->list (ordmap-union big little)))
                                       (ordmap-length (ordmap-union big little)))
                               (expect 'union-order
                                       (ordmap->list (ordmap-union-with big little (lambda (x y) x)))
                                       (ordmap->list (ordmap-union big little)))
                               (expect 'union-flipped-order
                                       (ordmap->list (ordmap-union-with little big (lambda (x y) x)))
                                       (ordmap->list (ordmap-union little big)))))
              'ok)

;; A diff after a long run of edits to a copy, so that the two maps share
;; some subtrees and not others.
(define (diff-after-edits seed size edits)
  (seed! seed)
  (define a (list->ordmap (map (lambda (i) (cons (* i 3) i)) (range-list 0 size))))
  (let loop ([i 0] [b a])
    (if (< i edits)
        (let ([k (rand (* size 3))])
          (loop (+ i 1)
                (if (= 0 (rand 2))
                    (ordmap-insert b k (rand 5))
                    (ordmap-remove b k))))
        (first-failure (expect 'diff (model-diff (ordmap->list a) (ordmap->list b)) (ordmap-diff a b))
                       (expect 'diff-flipped (model-diff (ordmap->list b) (ordmap->list a)) (ordmap-diff b a))
                       (expect 'equal (equal? (ordmap->list a) (ordmap->list b)) (ordmap=? a b))))))

(check-equal? "diff after a few edits to a copy" (all-ok (range-list 0 40) (lambda (seed) (diff-after-edits seed 300 3))) 'ok)
(check-equal? "diff after many edits to a copy" (all-ok (range-list 0 10) (lambda (seed) (diff-after-edits seed 600 80))) 'ok)

;;; Larger trees

;; Grows a tree to three levels and shrinks it back to nothing, checking the
;; invariants along the way.
(define (grow-and-shrink count step)
  (define keys (map (lambda (i) (modulo (* i step) count)) (range-list 0 count)))
  (define full
    (foldl (lambda (k m) (ordmap-insert m k (* 2 k))) (ordmap) keys))
  (first-failure
   (expect 'length count (ordmap-length full))
   (expect 'sane #t (ordmap-check-sane full))
   (expect 'keys (range-list 0 count) (ordmap-keys full))
   (all-ok keys (lambda (k) (expect (list 'ref k) (* 2 k) (ordmap-ref full k))))
   (let loop ([m full] [keys keys] [i 0])
     (cond
       [(null? keys) (expect 'empty 0 (ordmap-length m))]
       [else
        (when (= 0 (modulo i 50))
          (ordmap-check-sane m))
        (loop (ordmap-remove m (car keys)) (cdr keys) (+ i 1))]))
   (expect 'original-untouched count (ordmap-length full))))

(check-equal? "grow and shrink, in order" (grow-and-shrink 5000 1) 'ok)
(check-equal? "grow and shrink, scattered" (grow-and-shrink 5000 7919) 'ok)
(check-equal? "grow and shrink, in reverse" (grow-and-shrink 3000 2999) 'ok)

;;; Sets

(define s (ordset 5 1 3 1 9 7))

(check-equal? "set constructor sorts and drops repeats" (ordset->list s) '(1 3 5 7 9))
(check-equal? "set length" (ordset-length s) 5)
(check-equal? "empty set" (list (ordset-empty? (ordset)) (ordset-empty? s)) '(#t #f))
(check-equal? "set contains?" (list (ordset-contains? s 3) (ordset-contains? s 4)) '(#t #f))
(check-equal? "set get" (list (ordset-get s 3) (ordset-get s 4)) '(3 #f))
(check-equal? "set min and max" (list (ordset-min s) (ordset-max s)) '(1 9))
(check-equal? "set min of an empty set" (ordset-min (ordset)) #f)
(check-equal? "set prev and next" (list (ordset-prev s 4) (ordset-next s 4) (ordset-prev s 0) (ordset-next s 10)) '(3 5 #f #f))
(check-equal? "set insert" (ordset->list (ordset-insert s 4)) '(1 3 4 5 7 9))
(check-equal? "set insert of a member" (ordset-length (ordset-insert s 5)) 5)
(check-equal? "set remove" (ordset->list (ordset-remove s 5)) '(1 3 7 9))
(check-equal? "set remove of a non-member returns the same set" (eq? s (ordset-remove s 4)) #t)
(check-equal? "set without-min"
              (call-with-values (lambda () (ordset-without-min s)) (lambda (x rest) (list x (ordset->list rest))))
              '(1 (3 5 7 9)))
(check-equal? "set without-max"
              (call-with-values (lambda () (ordset-without-max s)) (lambda (x rest) (list x (ordset->list rest))))
              '(9 (1 3 5 7)))
(check-equal? "set fold" (ordset-fold s + 0) 25)
(check-equal? "set fold-right" (ordset-fold-right s cons '()) '(1 3 5 7 9))
(check-equal? "set range" (ordset-range s #:from 3 #:below 9) '(3 5 7))
(check-equal? "set range, other bounds" (ordset-range s #:above 3 #:to 9) '(5 7 9))
(check-equal? "set range with no bounds" (ordset-range s) '(1 3 5 7 9))
(check-equal? "set union" (ordset->list (ordset-union s (ordset 2 3))) '(1 2 3 5 7 9))
(check-equal? "set unions" (ordset->list (ordset-unions (list (ordset 1) (ordset 3 2) (ordset 1 4)))) '(1 2 3 4))
(check-equal? "set intersection" (ordset->list (ordset-intersection s (ordset 3 4 5))) '(3 5))
(check-equal? "set relative-complement" (ordset->list (ordset-relative-complement s (ordset 3 4 5))) '(1 7 9))
(check-equal? "set symmetric-difference" (ordset->list (ordset-symmetric-difference s (ordset 3 4 5))) '(1 4 7 9))
(check-equal? "set split"
              (call-with-values (lambda () (ordset-split s 5)) (lambda (l r) (list (ordset->list l) (ordset->list r))))
              '((1 3) (7 9)))
(check-equal? "set split-member"
              (call-with-values (lambda () (ordset-split-member s 5))
                                (lambda (l member? r) (list (ordset->list l) member? (ordset->list r))))
              '((1 3) #t (7 9)))
(check-equal? "set split-member on a non-member"
              (call-with-values (lambda () (ordset-split-member s 4))
                                (lambda (l member? r) (list (ordset->list l) member? (ordset->list r))))
              '((1 3) #f (5 7 9)))
(check-equal? "set take and skip" (list (ordset->list (ordset-take s 2)) (ordset->list (ordset-skip s 2))) '((1 3) (5 7 9)))
(check-equal? "set diff" (ordset-diff s (ordset 1 3 4)) '((add 4) (remove 5) (remove 7) (remove 9)))
(check-equal? "set equality" (list (ordset=? s (ordset 9 7 5 3 1)) (ordset=? s (ordset 1 3))) '(#t #f))
(check-equal? "subset" (list (ordset-subset? (ordset 1 3) s) (ordset-subset? (ordset 1 2) s) (ordset-subset? s s)) '(#t #f #t))
(check-equal? "proper subset" (list (ordset-proper-subset? (ordset 1 3) s) (ordset-proper-subset? s s)) '(#t #f))
(check-equal? "set with a custom ordering" (ordset->list (ordset-by descending 1 3 2)) '(3 2 1))
(check-equal? "list->ordset" (ordset->list (list->ordset '("b" "a" "b"))) '("a" "b"))
(check-equal? "set printing" (shown (ordset 2 1)) "#<ordset 1 2>")
(check-equal? "a large set stays sane"
              (let ([big (list->ordset (map (lambda (i) (modulo (* i 7919) 3000)) (range-list 0 3000)))])
                (list (ordset-check-sane big) (ordset-length big) (ordset-min big) (ordset-max big)))
              '(#t 3000 0 2999))

;;; Result

(define stats (get-test-stats))

(displayln "Test result: " (hash-ref stats 'success-count) " passed; " (hash-ref stats 'failure-count) " failed")

(unless (= 0 (hash-ref stats 'failure-count))
  (error "failing tests:" (hash-ref stats 'failures)))
