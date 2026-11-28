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

;; Defines `(name set ... arg ...)` as `(wrap (map-fn map ... arg ...))`,
;; where each `map` is the map of a `set`.
(define-syntax define-on-maps
  (syntax-rules ()
    [(_ name (set ...) (arg ...) wrap map-fn)
     (define (name set ... arg ...)
       (wrap (map-fn (ordset-map set) ... arg ...)))]))

;; Builds a set of the arguments, ordered by `default-compare`.
;;
;; (ordset 3 1 2 1) => #<ordset 1 2 3>
(define (ordset . items)
  (list->ordset items))

;; Like `ordset`, with members ordered by `compare`.
(define (ordset-by compare . items)
  (list->ordset items #:compare compare))

(define (list->ordset items #:compare [compare default-compare])
  (%ordset (insert-all (ordmap-by compare) items)))

(define-on-maps ordset-compare (s) () begin ordmap-compare)
(define-on-maps ordset-empty? (s) () begin ordmap-empty?)
(define-on-maps ordset-length (s) () begin ordmap-length)
(define-on-maps ordset-contains? (s) (x) begin ordmap-contains?)

(define (entry-key entry)
  (and entry (car entry)))

;; The member that compares equal to `x`, or #f. Unlike `ordset-contains?`
;; this cannot tell a missing member from a member that is #f.
(define-on-maps ordset-get (s) (x) entry-key ordmap-entry)

;; The smallest and the largest member, or #f for an empty set.
(define-on-maps ordset-min (s) () entry-key ordmap-min)
(define-on-maps ordset-max (s) () entry-key ordmap-max)

;; `x` when it is a member, and otherwise the closest smaller (or larger)
;; member. #f when there is none.
(define-on-maps ordset-prev (s) (x) entry-key ordmap-prev)
(define-on-maps ordset-next (s) (x) entry-key ordmap-next)

;; A set that also has `x` in it.
(define (ordset-insert s x)
  (%ordset (ordmap-insert (ordset-map s) x #t)))

;; A set without `x`. Returns `s` itself when `x` is not a member.
(define (ordset-remove s x)
  (let ([m (ordmap-remove (ordset-map s) x)])
    (if (eq? m (ordset-map s))
        s
        (%ordset m))))

(define (member-and-set entry m)
  (values (entry-key entry) (%ordset m)))

;; Returns two values: the smallest (or largest) member, and the set without
;; it. The member is #f for an empty set.
(define (ordset-without-min s)
  (call-with-values (lambda () (ordmap-without-min (ordset-map s))) member-and-set))

(define (ordset-without-max s)
  (call-with-values (lambda () (ordmap-without-max (ordset-map s))) member-and-set))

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
(define-on-maps ordset->list (s) () begin ordmap-keys)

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

;; The members of either set, of exactly one, of `a` and not `b`, and of both.
(define-on-maps ordset-union (a b) () %ordset ordmap-union)
(define-on-maps ordset-symmetric-difference (a b) () %ordset ordmap-symmetric-difference)
(define-on-maps ordset-relative-complement (a b) () %ordset ordmap-relative-complement)
(define-on-maps ordset-intersection (a b) () %ordset ordmap-intersection)

;; The union of a list of sets.
(define (ordset-unions sets)
  (%ordset (ordmap-unions (map ordset-map sets))))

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

;; The `n` smallest members, and everything but them.
(define-on-maps ordset-take (s) (n) %ordset ordmap-take)
(define-on-maps ordset-skip (s) (n) %ordset ordmap-skip)

;;; Comparing sets

;; The differences between two sets, in order, as a list of `(add member)`
;; for a member only in `b` and `(remove member)` for a member only in `a`.
;; Subtrees that the two sets share are skipped without being visited.
(define (ordset-diff a b)
  (map (lambda (item) (list (car item) (cadr item)))
       (ordmap-diff (ordset-map a) (ordset-map b))))

;; Whether two sets have the same members. Two equal sets can be shaped
;; differently inside, so `equal?` is not the right test.
(define-on-maps ordset=? (a b) () begin ordmap=?)

;; Whether every member of `a` is also in `b`, and whether `b` also has
;; members that `a` does not.
(define-on-maps ordset-subset? (a b) () begin ordmap-submap?)
(define-on-maps ordset-proper-subset? (a b) () begin ordmap-proper-submap?)

;; Checks the invariants of the tree, raising an error when one does not
;; hold. For tests.
(define-on-maps ordset-check-sane (s) () begin ordmap-check-sane)
