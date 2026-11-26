;; A persistent ordered set, ported from `src/ord/set.rs`.
;;
;; Like the Rust version, a set is an ordered map from its members to a
;; placeholder value, so everything in `ordmap.scm` about ordering, sharing
;; and cost applies here too.

(require "ordmap.scm")

(provide ordset
         ordset-by
         list->ordset
         ordset?
         ordset-compare
         ordset-empty?
         ordset-length
         ordset-contains?
         ordset-get
         ordset-min
         ordset-max
         ordset-prev
         ordset-next
         ordset-insert
         ordset-remove
         ordset-without-min
         ordset-without-max
         ordset-fold
         ordset-fold-right
         ordset-for-each
         ordset->list
         ordset-range
         ordset-union
         ordset-unions
         ordset-symmetric-difference
         ordset-relative-complement
         ordset-intersection
         ordset-split
         ordset-split-member
         ordset-take
         ordset-skip
         ordset-diff
         ordset=?
         ordset-subset?
         ordset-proper-subset?
         ordset-check-sane)

(struct %ordset (map)
  #:printer (lambda (s printer)
              (simple-display "#<ordset")
              (ordset-for-each s
                               (lambda (x)
                                 (simple-display " ")
                                 (printer x)))
              (simple-display ">")))

;; The struct is named `%ordset` so that `ordset` is free to be the
;; constructor that takes the members.
(define ordset? %ordset?)
(define ordset-map %ordset-map)

(define (insert-all m items)
  (if (null? items)
      m
      (insert-all (ordmap-insert m (car items) #t) (cdr items))))

;; Builds a set of the arguments, ordered by `default-compare`.
;;
;; (ordset 3 1 2 1) => #<ordset 1 2 3>
(define (ordset . items)
  (%ordset (insert-all (ordmap) items)))

;; Like `ordset`, with members ordered by `compare`.
(define (ordset-by compare . items)
  (%ordset (insert-all (ordmap-by compare) items)))

(define (list->ordset items #:compare [compare default-compare])
  (%ordset (insert-all (ordmap-by compare) items)))

(define (ordset-compare s)
  (ordmap-compare (ordset-map s)))

(define (ordset-empty? s)
  (ordmap-empty? (ordset-map s)))

(define (ordset-length s)
  (ordmap-length (ordset-map s)))

(define (ordset-contains? s x)
  (ordmap-contains? (ordset-map s) x))

(define (entry-key entry)
  (and entry (car entry)))

;; The member that compares equal to `x`, or #f. Unlike `ordset-contains?`
;; this cannot tell a missing member from a member that is #f.
(define (ordset-get s x)
  (entry-key (ordmap-entry (ordset-map s) x)))

;; The smallest member, or #f for an empty set.
(define (ordset-min s)
  (entry-key (ordmap-min (ordset-map s))))

;; The largest member, or #f for an empty set.
(define (ordset-max s)
  (entry-key (ordmap-max (ordset-map s))))

;; `x` when it is a member, and otherwise the closest smaller member. #f when
;; every member is larger.
(define (ordset-prev s x)
  (entry-key (ordmap-prev (ordset-map s) x)))

;; `x` when it is a member, and otherwise the closest larger member. #f when
;; every member is smaller.
(define (ordset-next s x)
  (entry-key (ordmap-next (ordset-map s) x)))

;; A set that also has `x` in it.
(define (ordset-insert s x)
  (%ordset (ordmap-insert (ordset-map s) x #t)))

;; A set without `x`. Returns `s` itself when `x` is not a member.
(define (ordset-remove s x)
  (let ([m (ordmap-remove (ordset-map s) x)])
    (if (eq? m (ordset-map s))
        s
        (%ordset m))))

;; Returns two values: the smallest member, and the set without it. The
;; member is #f for an empty set.
(define (ordset-without-min s)
  (let-values ([(entry m) (ordmap-without-min (ordset-map s))])
    (values (entry-key entry) (%ordset m))))

;; Returns two values: the largest member, and the set without it.
(define (ordset-without-max s)
  (let-values ([(entry m) (ordmap-without-max (ordset-map s))])
    (values (entry-key entry) (%ordset m))))

;; Calls `(f member acc)` on every member in ascending order, and returns the
;; last result.
(define (ordset-fold s f init)
  (ordmap-fold (ordset-map s) (lambda (k v acc) (f k acc)) init))

;; Like `ordset-fold`, in descending order.
(define (ordset-fold-right s f init)
  (ordmap-fold-right (ordset-map s) (lambda (k v acc) (f k acc)) init))

;; Calls `(f member)` on every member in ascending order.
(define (ordset-for-each s f)
  (ordmap-for-each (ordset-map s) (lambda (k v) (f k))))

;; The members as a list, in ascending order.
(define (ordset->list s)
  (ordmap-keys (ordset-map s)))

;; The members that fall in a range, as a list in ascending order. The bounds
;; are the same keywords as `ordmap-range`: `#:from` and `#:to` are inclusive,
;; `#:above` and `#:below` exclusive.
(define (ordset-range s
                      #:from [from unbounded]
                      #:above [above unbounded]
                      #:to [to unbounded]
                      #:below [below unbounded])
  (map car (ordmap-range (ordset-map s) #:from from #:above above #:to to #:below below)))

;;; Combining sets
;;
;; These take the ordering of the first set, and assume the second set is
;; ordered the same way.

;; The members of either set.
(define (ordset-union a b)
  (%ordset (ordmap-union (ordset-map a) (ordset-map b))))

;; The union of a list of sets.
(define (ordset-unions sets)
  (if (null? sets)
      (ordset)
      (let loop ([acc (car sets)] [sets (cdr sets)])
        (if (null? sets)
            acc
            (loop (ordset-union acc (car sets)) (cdr sets))))))

;; The members of exactly one of the two sets.
(define (ordset-symmetric-difference a b)
  (%ordset (ordmap-symmetric-difference (ordset-map a) (ordset-map b))))

;; The members of `a` that are not in `b`.
(define (ordset-relative-complement a b)
  (%ordset (ordmap-relative-complement (ordset-map a) (ordset-map b))))

;; The members of both sets.
(define (ordset-intersection a b)
  (%ordset (ordmap-intersection (ordset-map a) (ordset-map b))))

;; Returns two sets: the members below `x`, and the members above it. `x`
;; itself is in neither.
(define (ordset-split s x)
  (let-values ([(left right) (ordmap-split (ordset-map s) x)])
    (values (%ordset left) (%ordset right))))

;; Like `ordset-split`, with whether `x` was a member as a value in between
;; the two sets.
(define (ordset-split-member s x)
  (let-values ([(left entry right) (ordmap-split-lookup (ordset-map s) x)])
    (values (%ordset left) (if entry #t #f) (%ordset right))))

;; The `n` smallest members.
(define (ordset-take s n)
  (%ordset (ordmap-take (ordset-map s) n)))

;; Everything but the `n` smallest members.
(define (ordset-skip s n)
  (%ordset (ordmap-skip (ordset-map s) n)))

;;; Comparing sets

;; The differences between two sets, in order, as a list of `(add member)`
;; for a member only in `b` and `(remove member)` for a member only in `a`.
;; Subtrees that the two sets share are skipped without being visited.
(define (ordset-diff a b)
  (map (lambda (item) (list (car item) (cadr item)))
       (ordmap-diff (ordset-map a) (ordset-map b))))

;; Whether two sets have the same members. Two equal sets can be shaped
;; differently inside, so `equal?` is not the right test.
(define (ordset=? a b)
  (ordmap=? (ordset-map a) (ordset-map b)))

;; Whether every member of `a` is also in `b`.
(define (ordset-subset? a b)
  (ordmap-submap? (ordset-map a) (ordset-map b)))

;; Like `ordset-subset?`, and `b` also has members that `a` does not.
(define (ordset-proper-subset? a b)
  (ordmap-proper-submap? (ordset-map a) (ordset-map b)))

;; Checks the invariants of the tree, raising an error when one does not
;; hold. For tests.
(define (ordset-check-sane s)
  (ordmap-check-sane (ordset-map s)))
