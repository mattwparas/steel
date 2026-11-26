;; A persistent B+tree, ported from `src/nodes/btree.rs`.
;;
;; The Rust version mutates nodes in place when it holds the only reference
;; (`make_mut`) and copies them otherwise. Here every operation copies the
;; path from the root to the node it changes, and everything off that path is
;; shared with the previous version of the tree.
;;
;; Keys are ordered by a three-way comparator `(cmp a b)`, which returns a
;; negative integer, zero or a positive integer, like `Ord::cmp`.

(provide NODE-SIZE
         empty-leaf
         leaf?
         branch?
         node-lookup
         node-lookup-entry
         node-insert
         root-from-insert
         node-remove
         root-from-remove
         node-min
         node-max
         node-prev
         node-next
         node-fold
         node-fold-right
         node-fold-range
         node-from-sorted
         node-check-sane
         node-height
         cursor-first
         cursor-next
         cursor-key
         cursor-value
         cursors-advance-skipping-shared)

;; Same values as `ORD_CHUNK_SIZE` and the constants derived from it.
(define NODE-SIZE 16)
(define MEDIAN (quotient NODE-SIZE 2))
(define THIRD (quotient NODE-SIZE 3))

;; A leaf holds its entries as two parallel immutable vectors, sorted by key.
(struct leaf (keys vals))

;; A branch holds `n` separator keys and `n + 1` children. Every key in
;; `children[i]` is >= `keys[i - 1]` and < `keys[i]`. A separator is not
;; necessarily a key that is still in the tree: removing the first key of a
;; leaf leaves the separator above it untouched.
(struct branch (keys children))

(define empty-leaf (leaf (immutable-vector) (immutable-vector)))

;;; Vector helpers

(define (vec-insert v i x)
  (immutable-vector-append (immutable-vector-push (immutable-vector-take v i) x)
                           (immutable-vector-drop v i)))

(define (vec-remove v i)
  (immutable-vector-append (immutable-vector-take v i) (immutable-vector-drop v (+ i 1))))

(define (vec-first v)
  (vector-ref v 0))

(define (vec-last v)
  (vector-ref v (- (vector-length v) 1)))

;; Binary search over a sorted vector of keys. Returns the index of `key` when
;; it is present, and otherwise `-(p + 1)` where `p` is where it would go.
(define (search keys cmp key)
  (let loop ([lo 0] [hi (vector-length keys)])
    (if (< lo hi)
        (let* ([mid (quotient (+ lo hi) 2)]
               [c (cmp (vector-ref keys mid) key)])
          (cond
            [(< c 0) (loop (+ mid 1) hi)]
            [(> c 0) (loop lo mid)]
            [else mid]))
        (- (+ lo 1)))))

(define (insertion-point i)
  (- (+ i 1)))

;; The index of the child of a branch that `key` belongs to.
(define (child-index keys cmp key)
  (let ([i (search keys cmp key)])
    (if (< i 0)
        (insertion-point i)
        (+ i 1))))

;;; Lookup

(define (node-lookup node cmp key default)
  (if (leaf? node)
      (let ([i (search (leaf-keys node) cmp key)])
        (if (< i 0)
            default
            (vector-ref (leaf-vals node) i)))
      (node-lookup (vector-ref (branch-children node) (child-index (branch-keys node) cmp key))
                   cmp
                   key
                   default)))

;; Like `node-lookup`, but returns the stored `(key . value)` pair, or #f.
(define (node-lookup-entry node cmp key)
  (if (leaf? node)
      (let ([i (search (leaf-keys node) cmp key)])
        (if (< i 0)
            #f
            (leaf-entry node i)))
      (node-lookup-entry (vector-ref (branch-children node)
                                     (child-index (branch-keys node) cmp key))
                         cmp
                         key)))

(define (leaf-entry node i)
  (cons (vector-ref (leaf-keys node) i) (vector-ref (leaf-vals node) i)))

(define (leaf-length node)
  (vector-length (leaf-keys node)))

(define (node-min node)
  (if (leaf? node)
      (if (= 0 (leaf-length node))
          #f
          (leaf-entry node 0))
      (node-min (vec-first (branch-children node)))))

(define (node-max node)
  (if (leaf? node)
      (if (= 0 (leaf-length node))
          #f
          (leaf-entry node (- (leaf-length node) 1)))
      (node-max (vec-last (branch-children node)))))

;; The entry with the largest key that is <= `key`, or #f.
(define (node-prev node cmp key)
  (if (leaf? node)
      (let ([i (search (leaf-keys node) cmp key)])
        (cond
          [(>= i 0) (leaf-entry node i)]
          [(> (insertion-point i) 0) (leaf-entry node (- (insertion-point i) 1))]
          [else #f]))
      (let* ([children (branch-children node)]
             [i (child-index (branch-keys node) cmp key)])
        (or (node-prev (vector-ref children i) cmp key)
            (and (> i 0) (node-max (vector-ref children (- i 1))))))))

;; The entry with the smallest key that is >= `key`, or #f.
(define (node-next node cmp key)
  (if (leaf? node)
      (let ([i (search (leaf-keys node) cmp key)])
        (cond
          [(>= i 0) (leaf-entry node i)]
          [(< (insertion-point i) (leaf-length node)) (leaf-entry node (insertion-point i))]
          [else #f]))
      (let* ([children (branch-children node)]
             [i (child-index (branch-keys node) cmp key)])
        (or (node-next (vector-ref children i) cmp key)
            (and (< (+ i 1) (vector-length children))
                 (node-min (vector-ref children (+ i 1))))))))

;;; Insert

;; What `node-insert` returns when the node it was given had to be split.
(struct split (left separator right))

;; Inserts `key` and `value`, replacing the entry for an equal key. Returns the
;; new node, or a `split` when the node was full. `replaced` is a box that is
;; set to the previous `(key . value)` entry when there was one.
(define (node-insert node cmp key value replaced)
  (if (leaf? node)
      (leaf-insert node cmp key value replaced)
      (branch-insert node cmp key value replaced)))

(define (leaf-insert node cmp key value replaced)
  (let* ([keys (leaf-keys node)]
         [vals (leaf-vals node)]
         [i (search keys cmp key)])
    (cond
      [(>= i 0)
       (set-box! replaced (leaf-entry node i))
       (leaf (immutable-vector-set keys i key) (immutable-vector-set vals i value))]
      [(>= (vector-length keys) NODE-SIZE)
       (split-leaf-insert keys vals (insertion-point i) key value)]
      [else
       (leaf (vec-insert keys (insertion-point i) key)
             (vec-insert vals (insertion-point i) value))])))

(define (split-leaf-insert keys vals i key value)
  (let ([left-keys (immutable-vector-take keys MEDIAN)]
        [left-vals (immutable-vector-take vals MEDIAN)]
        [right-keys (immutable-vector-drop keys MEDIAN)]
        [right-vals (immutable-vector-drop vals MEDIAN)])
    (if (< i MEDIAN)
        (split (leaf (vec-insert left-keys i key) (vec-insert left-vals i value))
               (vec-first right-keys)
               (leaf right-keys right-vals))
        (let ([right-keys (vec-insert right-keys (- i MEDIAN) key)])
          (split (leaf left-keys left-vals)
                 (vec-first right-keys)
                 (leaf right-keys (vec-insert right-vals (- i MEDIAN) value)))))))

(define (branch-insert node cmp key value replaced)
  (let* ([keys (branch-keys node)]
         [children (branch-children node)]
         [i (child-index keys cmp key)]
         [result (node-insert (vector-ref children i) cmp key value replaced)])
    (if (split? result)
        (let ([keys (vec-insert keys i (split-separator result))]
              [children (vec-insert (immutable-vector-set children i (split-left result))
                                    (+ i 1)
                                    (split-right result))])
          (if (> (vector-length keys) NODE-SIZE)
              (split-branch keys children)
              (branch keys children)))
        (branch keys (immutable-vector-set children i result)))))

;; Splits a branch that has one key too many. Both halves end up with `MEDIAN`
;; keys and the key between them moves up to the parent, which is the same
;; result as `split_branch_insert` in the Rust version.
(define (split-branch keys children)
  (split (branch (immutable-vector-take keys MEDIAN) (immutable-vector-take children (+ MEDIAN 1)))
         (vector-ref keys MEDIAN)
         (branch (immutable-vector-drop keys (+ MEDIAN 1))
                 (immutable-vector-drop children (+ MEDIAN 1)))))

;; Finishes an insert at the root: grows the tree by a level when the root
;; was split.
(define (root-from-insert result)
  (if (split? result)
      (branch (immutable-vector (split-separator result))
              (immutable-vector (split-left result) (split-right result)))
      result))

;;; Remove

;; Removes `key`. Returns `node` itself (`eq?`) when the key is not present.
;; `removed` is a box that is set to the removed `(key . value)` entry.
;;
;; The returned node may be underflowed; the caller rebalances it against its
;; siblings.
(define (node-remove node cmp key removed)
  (if (leaf? node)
      (let ([i (search (leaf-keys node) cmp key)])
        (if (< i 0)
            node
            (begin
              (set-box! removed (leaf-entry node i))
              (leaf (vec-remove (leaf-keys node) i) (vec-remove (leaf-vals node) i)))))
      (let* ([keys (branch-keys node)]
             [children (branch-children node)]
             [i (child-index keys cmp key)]
             [child (vector-ref children i)]
             [new-child (node-remove child cmp key removed)])
        (cond
          [(eq? child new-child) node]
          [(underflowed? new-child)
           (rebalance-children keys (immutable-vector-set children i new-child) i)]
          [else (branch keys (immutable-vector-set children i new-child))]))))

;; Leaves underflow below 1/3 full rather than 1/2, so that alternating
;; inserts and removes around a boundary don't keep merging and splitting.
(define (underflowed? node)
  (if (leaf? node)
      (< (leaf-length node) THIRD)
      (< (vector-length (branch-keys node)) MEDIAN)))

;; Finishes a remove at the root: drops a root branch that is down to a
;; single child.
(define (root-from-remove node)
  (if (and (branch? node) (= 1 (vector-length (branch-children node))))
      (vec-first (branch-children node))
      node))

(define (node-length node)
  (if (leaf? node)
      (leaf-length node)
      (vector-length (branch-keys node))))

;; Rebalances the underflowed child at `idx` against a neighbour, and returns
;; the new branch. Merging is preferred when two siblings fit in one node;
;; otherwise entries are moved over from a sibling when one of the pair is
;; under 1/3 full.
(define (rebalance-children keys children idx)
  (let* ([left-idx (max 0 (- idx 1))]
         [count (vector-length children)])
    (if (< count (+ left-idx 2))
        (branch keys children)
        (let* ([left (vector-ref children left-idx)]
               [mid (vector-ref children (+ left-idx 1))]
               [right (if (< (+ left-idx 2) count)
                          (vector-ref children (+ left-idx 2))
                          #f)]
               [left-len (node-length left)]
               [mid-len (node-length mid)]
               [right-len (if right (node-length right) 0)]
               ;; A merged branch also takes the separator between the two.
               [capacity (if (leaf? left) NODE-SIZE (- NODE-SIZE 1))])
          (cond
            [(<= (+ left-len mid-len) capacity) (merge-children keys children left-idx)]
            [(and right (<= (+ mid-len right-len) capacity))
             (merge-children keys children (+ left-idx 1))]
            [(< (min mid-len left-len) THIRD) (balance-children keys children left-idx)]
            [(and right (< (min mid-len right-len) THIRD))
             (balance-children keys children (+ left-idx 1))]
            [else (branch keys children)])))))

;; Merges `children[i]` and `children[i + 1]` into one node.
(define (merge-children keys children i)
  (let* ([left (vector-ref children i)]
         [right (vector-ref children (+ i 1))]
         [merged (if (leaf? left)
                     (leaf (immutable-vector-append (leaf-keys left) (leaf-keys right))
                           (immutable-vector-append (leaf-vals left) (leaf-vals right)))
                     (branch (immutable-vector-append (immutable-vector-push (branch-keys left)
                                                                             (vector-ref keys i))
                                                      (branch-keys right))
                             (immutable-vector-append (branch-children left)
                                                      (branch-children right))))])
    (branch (vec-remove keys i) (immutable-vector-set (vec-remove children (+ i 1)) i merged))))

;; Moves entries between `children[i]` and `children[i + 1]` so that they end
;; up with the same number of keys, give or take one.
(define (balance-children keys children i)
  (let* ([left (vector-ref children i)]
         [right (vector-ref children (+ i 1))]
         [left-len (node-length left)]
         [right-len (node-length right)]
         [n (quotient (abs (- left-len right-len)) 2)])
    (cond
      [(= n 0) (branch keys children)]
      [(leaf? left)
       (let-values ([(new-left new-right) (if (> left-len right-len)
                                              (leaves-move-right left right n)
                                              (leaves-move-left left right n))])
         (branch (immutable-vector-set keys i (vec-first (leaf-keys new-right)))
                 (immutable-vector-set (immutable-vector-set children i new-left)
                                       (+ i 1)
                                       new-right)))]
      [else
       (let-values ([(new-left separator new-right)
                     (if (> left-len right-len)
                         (branches-move-right left (vector-ref keys i) right n)
                         (branches-move-left left (vector-ref keys i) right n))])
         (branch (immutable-vector-set keys i separator)
                 (immutable-vector-set (immutable-vector-set children i new-left)
                                       (+ i 1)
                                       new-right)))])))

;; Moves the last `n` entries of `left` to the front of `right`.
(define (leaves-move-right left right n)
  (let ([keep (- (leaf-length left) n)])
    (values (leaf (immutable-vector-take (leaf-keys left) keep)
                  (immutable-vector-take (leaf-vals left) keep))
            (leaf (immutable-vector-append (immutable-vector-drop (leaf-keys left) keep)
                                           (leaf-keys right))
                  (immutable-vector-append (immutable-vector-drop (leaf-vals left) keep)
                                           (leaf-vals right))))))

;; Moves the first `n` entries of `right` to the back of `left`.
(define (leaves-move-left left right n)
  (values (leaf (immutable-vector-append (leaf-keys left) (immutable-vector-take (leaf-keys right) n))
                (immutable-vector-append (leaf-vals left)
                                         (immutable-vector-take (leaf-vals right) n)))
          (leaf (immutable-vector-drop (leaf-keys right) n)
                (immutable-vector-drop (leaf-vals right) n))))

;; Moves the last `n` children of `left` to the front of `right`. The
;; separator between the two rotates through the parent: the old one moves
;; down into `right`, and a key of `left` moves up to replace it.
(define (branches-move-right left separator right n)
  (let* ([left-keys (branch-keys left)]
         [keep (- (vector-length left-keys) n)])
    (values (branch (immutable-vector-take left-keys keep)
                    (immutable-vector-take (branch-children left) (+ keep 1)))
            (vector-ref left-keys keep)
            (branch (immutable-vector-append
                     (immutable-vector-push (immutable-vector-drop left-keys (+ keep 1)) separator)
                     (branch-keys right))
                    (immutable-vector-append (immutable-vector-drop (branch-children left)
                                                                    (+ keep 1))
                                             (branch-children right))))))

;; Moves the first `n` children of `right` to the back of `left`, rotating
;; the separator the other way.
(define (branches-move-left left separator right n)
  (let ([right-keys (branch-keys right)])
    (values (branch (immutable-vector-append (immutable-vector-push (branch-keys left) separator)
                                             (immutable-vector-take right-keys (- n 1)))
                    (immutable-vector-append (branch-children left)
                                             (immutable-vector-take (branch-children right) n)))
            (vector-ref right-keys (- n 1))
            (branch (immutable-vector-drop right-keys n)
                    (immutable-vector-drop (branch-children right) n)))))

;;; Folds

;; Calls `(f key value acc)` on every entry in ascending key order.
(define (node-fold node f acc)
  (if (leaf? node)
      (let ([keys (leaf-keys node)]
            [vals (leaf-vals node)])
        (let loop ([i 0] [acc acc])
          (if (< i (vector-length keys))
              (loop (+ i 1) (f (vector-ref keys i) (vector-ref vals i) acc))
              acc)))
      (let ([children (branch-children node)])
        (let loop ([i 0] [acc acc])
          (if (< i (vector-length children))
              (loop (+ i 1) (node-fold (vector-ref children i) f acc))
              acc)))))

;; Calls `(f key value acc)` on every entry in descending key order.
(define (node-fold-right node f acc)
  (if (leaf? node)
      (let ([keys (leaf-keys node)]
            [vals (leaf-vals node)])
        (let loop ([i (- (vector-length keys) 1)] [acc acc])
          (if (>= i 0)
              (loop (- i 1) (f (vector-ref keys i) (vector-ref vals i) acc))
              acc)))
      (let ([children (branch-children node)])
        (let loop ([i (- (vector-length children) 1)] [acc acc])
          (if (>= i 0)
              (loop (- i 1) (node-fold-right (vector-ref children i) f acc))
              acc)))))

;; Whether `key` is above a lower bound. `kind` is 'unbounded, 'included or
;; 'excluded.
(define (above-low? cmp key low kind)
  (cond
    [(eq? kind 'unbounded) #t]
    [(eq? kind 'included) (>= (cmp key low) 0)]
    [else (> (cmp key low) 0)]))

(define (below-high? cmp key high kind)
  (cond
    [(eq? kind 'unbounded) #t]
    [(eq? kind 'included) (<= (cmp key high) 0)]
    [else (< (cmp key high) 0)]))

;; Like `node-fold`, over the entries whose keys are within the bounds. Only
;; the subtrees that can hold a key in range are visited, and the bounds stop
;; being checked for subtrees that are entirely inside them.
(define (node-fold-range node cmp low low-kind high high-kind f acc)
  (cond
    [(and (eq? low-kind 'unbounded) (eq? high-kind 'unbounded)) (node-fold node f acc)]
    [(leaf? node)
     (let ([keys (leaf-keys node)]
           [vals (leaf-vals node)])
       (let loop ([i 0] [acc acc])
         (if (< i (vector-length keys))
             (let ([key (vector-ref keys i)])
               (cond
                 [(not (below-high? cmp key high high-kind)) acc]
                 [(above-low? cmp key low low-kind)
                  (loop (+ i 1) (f key (vector-ref vals i) acc))]
                 [else (loop (+ i 1) acc)]))
             acc)))]
    [else
     (let* ([keys (branch-keys node)]
            [children (branch-children node)]
            [first (if (eq? low-kind 'unbounded)
                       0
                       (child-index keys cmp low))]
            [last (if (eq? high-kind 'unbounded)
                      (- (vector-length children) 1)
                      (child-index keys cmp high))])
       (let loop ([i first] [acc acc])
         (if (<= i last)
             (loop (+ i 1)
                   (node-fold-range (vector-ref children i)
                                    cmp
                                    low
                                    (if (= i first) low-kind 'unbounded)
                                    high
                                    (if (= i last) high-kind 'unbounded)
                                    f
                                    acc))
             acc)))]))

;;; Bulk construction

;; Splits `count` items into `groups` runs whose sizes differ by at most one,
;; and returns the sizes as a list.
(define (even-sizes count groups)
  (let ([base (quotient count groups)]
        [extra (modulo count groups)])
    (let loop ([i 0] [sizes '()])
      (if (< i groups)
          (loop (+ i 1) (cons (if (< i extra) (+ base 1) base) sizes))
          (reverse sizes)))))

(define (ceiling-quotient a b)
  (quotient (+ a (- b 1)) b))

;; Takes the first `n` items of a list. Returns them as an immutable vector,
;; along with the rest of the list.
(define (take-vector lst n)
  (let loop ([i 0] [lst lst] [acc '()])
    (if (< i n)
        (loop (+ i 1) (cdr lst) (cons (car lst) acc))
        (values (list->vector (reverse acc)) lst))))

;; Builds a tree in O(n) from `count` entries, given as a list of
;; `(key . value)` pairs that is already sorted by key with no duplicates.
;; Returns the root, or #f for no entries.
(define (node-from-sorted entries count)
  (if (= count 0)
      #f
      (let loop ([level (build-leaves entries count)])
        (if (null? (cdr level))
            (cdar level)
            (loop (build-branches level))))))

;; Each level is built as a list of `(min-key . node)` pairs, since the
;; separator to the left of a node is the smallest key under it.
(define (build-leaves entries count)
  (let loop ([sizes (even-sizes count (ceiling-quotient count NODE-SIZE))] [entries entries] [acc '()])
    (if (null? sizes)
        (reverse acc)
        (let-values ([(chunk rest) (take-vector entries (car sizes))])
          (loop (cdr sizes)
                rest
                (cons (cons (car (vec-first chunk))
                            (leaf (vector-map-immutable car chunk)
                                  (vector-map-immutable cdr chunk)))
                      acc))))))

(define (build-branches level)
  (let* ([count (length level)]
         [sizes (even-sizes count (ceiling-quotient count (+ NODE-SIZE 1)))])
    (let loop ([sizes sizes] [level level] [acc '()])
      (if (null? sizes)
          (reverse acc)
          (let-values ([(chunk rest) (take-vector level (car sizes))])
            (loop (cdr sizes)
                  rest
                  (cons (cons (car (vec-first chunk))
                              (branch (immutable-vector-drop (vector-map-immutable car chunk) 1)
                                      (vector-map-immutable cdr chunk)))
                        acc)))))))

(define (vector-map-immutable f v)
  (let loop ([i (- (vector-length v) 1)] [acc '()])
    (if (>= i 0)
        (loop (- i 1) (cons (f (vector-ref v i)) acc))
        (list->vector acc))))

;;; Cursors

;; A position in a tree: an entry of a leaf, plus the path of
;; `(branch . child-index)` frames that leads to that leaf, innermost first.
;; Cursors are immutable; stepping one returns a new cursor, or #f at the end.
(struct cursor (leaf index stack))

(define (cursor-key c)
  (vector-ref (leaf-keys (cursor-leaf c)) (cursor-index c)))

(define (cursor-value c)
  (vector-ref (leaf-vals (cursor-leaf c)) (cursor-index c)))

;; A cursor on the first entry under `node`, which is reached through `stack`.
(define (descend-first node stack)
  (cond
    [(branch? node) (descend-first (vec-first (branch-children node)) (cons (cons node 0) stack))]
    [(= 0 (leaf-length node)) #f]
    [else (cursor node 0 stack)]))

(define (cursor-first root)
  (and root (descend-first root '())))

;; A cursor on the first entry after everything under the innermost frame's
;; current child.
(define (advance-stack stack)
  (if (null? stack)
      #f
      (let* ([node (caar stack)]
             [next (+ (cdar stack) 1)]
             [children (branch-children node)])
        (if (< next (vector-length children))
            (descend-first (vector-ref children next) (cons (cons node next) (cdr stack)))
            (advance-stack (cdr stack))))))

(define (cursor-next c)
  (let ([next (+ (cursor-index c) 1)])
    (if (< next (leaf-length (cursor-leaf c)))
        (cursor (cursor-leaf c) next (cursor-stack c))
        (advance-stack (cursor-stack c)))))

;; Drops the frames, innermost first, that the two stacks have in common: the
;; same branch at the same child index. Whatever is left to visit under those
;; branches is identical in both trees.
(define (drop-shared-frames a b)
  (if (and (pair? a)
           (pair? b)
           (eq? (caar a) (caar b))
           (= (cdar a) (cdar b)))
      (drop-shared-frames (cdr a) (cdr b))
      (values a b)))

;; Steps two cursors past their current entries, which the caller has found
;; to have equal keys, and then past any run of nodes that the two trees
;; share. Returns the two new cursors.
;;
;; Only whole shared subtrees are skipped. As soon as a cursor lands on an
;; entry of a leaf that is not shared, that entry has not been compared, so
;; both cursors stop there.
(define (cursors-advance-skipping-shared a b)
  (let loop ([a a] [b b] [compared #t])
    (cond
      [(not (and a b)) (values a b)]
      [(and (eq? (cursor-leaf a) (cursor-leaf b)) (= (cursor-index a) (cursor-index b)))
       (let-values ([(stack-a stack-b) (drop-shared-frames (cursor-stack a) (cursor-stack b))])
         (loop (advance-stack stack-a) (advance-stack stack-b) #f))]
      [compared (loop (cursor-next a) (cursor-next b) #f)]
      [else (values a b)])))

;;; Invariants

(define (node-height node)
  (if (leaf? node)
      0
      (+ 1 (node-height (vec-first (branch-children node))))))

(define (sorted-keys? keys cmp)
  (let loop ([i 1])
    (or (>= i (vector-length keys))
        (and (< (cmp (vector-ref keys (- i 1)) (vector-ref keys i)) 0) (loop (+ i 1))))))

(define (check condition message)
  (unless condition
    (error "ord: invariant broken:" message)))

;; Checks the invariants of the tree under `node`, raising an error when one
;; does not hold. Returns the number of entries.
(define (node-check-sane node cmp root?)
  (if (leaf? node)
      (begin
        (check (sorted-keys? (leaf-keys node) cmp) "leaf keys are not sorted")
        (check (= (leaf-length node) (vector-length (leaf-vals node)))
               "leaf keys and values differ in length")
        (check (<= (leaf-length node) NODE-SIZE) "leaf is over full")
        (check (>= (leaf-length node) (if root? 0 THIRD)) "leaf is under full")
        (leaf-length node))
      (let* ([keys (branch-keys node)]
             [children (branch-children node)]
             [height (node-height node)])
        ;; The Rust `check_sane` asks for `MEDIAN - 1` keys here, which is more
        ;; than its own rebalancing keeps: a branch is only topped up from a
        ;; sibling once it is below `THIRD`, so with 16-key nodes it can sit
        ;; at 5 or 6 keys. `THIRD` is the bound that actually holds.
        (check (>= (vector-length keys) (if root? 1 THIRD)) "branch is under full")
        (check (<= (vector-length keys) NODE-SIZE) "branch is over full")
        (check (= (+ (vector-length keys) 1) (vector-length children))
               "branch does not have one more child than it has keys")
        (check (sorted-keys? keys cmp) "branch keys are not sorted")
        (let loop ([i 0] [total 0])
          (if (< i (vector-length children))
              (let ([child (vector-ref children i)])
                (check (= (node-height child) (- height 1)) "children are not all at the same level")
                (when (> i 0)
                  (check (>= (cmp (car (node-min child)) (vector-ref keys (- i 1))) 0)
                         "child holds a key below its left separator"))
                (when (< i (vector-length keys))
                  (check (< (cmp (car (node-max child)) (vector-ref keys i)) 0)
                         "child holds a key at or above its right separator"))
                (loop (+ i 1) (+ total (node-check-sane child cmp #f))))
              total)))))
