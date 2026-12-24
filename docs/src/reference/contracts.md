# Contracts

Inspired by Racket's higher order contracts, `Steel` implements higher order contracts to enable design by contract, made easy with a `define/contract` macro for easier ergonomics. Racket makes use of a concept known as _blame_ which seeks to identify the violating party, and `Steel` names that party too (see [Who is blamed](#who-is-blamed)). Here are some examples:

```scheme
;; Simple flat contracts
(define/contract (test x y)
    (->/c even? even? odd?)
    (+ x y 1))

(test 2 2) ;; => 5

(define/contract (test-violation x y)
    (->/c even? even? odd?)
    (+ x y 1))

(test-violation 1 2) ;; contract violation

```

Contracts are implemented as _values_, so they are bound to functions. This enables the use of contract checking on functions themselves since functions can be passed around:

```scheme
;; Higher order contracts, check on application
(define/contract (higher-order func y)
    (->/c (->/c even? odd?) even? even?)
    (+ 1 (func y)))

(higher-order (lambda (x) (+ x 1)) 2) ;; => 4

(define/contract (higher-order-violation func y)
    (->/c (->/c even? odd?) even? even?)
    (+ 1 (func y)))

(higher-order-violation (lambda (x) (+ x 2)) 2) ;; contract violation
```

Contracts on functions do not get checked until they are applied, so a function returning a _contracted_ function won't cause a violation until that function is actually used:

```scheme
;; More higher order contracts, get checked on application
(define/contract (output)
    (->/c (->/c string? int?))
    (lambda (x) 10))

(define/contract (accept func)
    (->/c (->/c string? int?) string?)
    "cool cool cool")

(accept (output)) ;; => "cool cool cool"

;; different contracts on the argument
(define/contract (accept-violation func)
    (->/c (->/c string? string?) string?)
    (func "applesauce")
    "cool cool cool")

(accept-violation (output)) ;; contract violation

;; generates a function
(define/contract (generate-closure)
    (->/c (->/c string? int?))
    (lambda (x) 10))

;; calls generate-closure which should result in a contract violation
(define/contract (accept-violation)
    (->/c (->/c string? string?))
    (generate-closure))

((accept-violation) "test") ;; contract violation
```

Perhaps a more nuanced case:

```scheme
(define/contract (output)
    (->/c (->/c string? int?))
    (lambda (x) 10.2))

(define/contract (accept)
    (->/c (->/c string? number?))
    (output))


((accept) "test") ;; contract violation 10.2 satisfies number? but _not_ int?
```
## Contracts for what a value holds

These make a contract from contracts for the parts of a value:

| Contract | Accepts |
|---|---|
| `(listof c)` | a list whose elements all pass `c` |
| `(non-empty-listof c)` | the same, with at least one element |
| `(vectorof c)` | a vector whose elements all pass `c` |
| `(cons/c a d)` | a pair whose `car` passes `a` and whose `cdr` passes `d` |
| `(hashof k v)`, `(hash/c k v)` | a hash map whose keys pass `k` and values pass `v` |
| `(struct/c predicate c ...)` | a struct `predicate` accepts, whose fields pass each `c` in order |

`struct/c` takes the struct's predicate, where Racket's takes its name:

```scheme
(struct point (x y))

(define/contract (norm p)
  (->/c (struct/c point? number? number?) number?)
  (sqrt (+ (* (point-x p) (point-x p)) (* (point-y p) (point-y p)))))
```

Each of these looks at every element on every call.

A part can be the contract of a function, as in `(listof (->/c int? int?))`.
The value is then handed on as a new list, pair or hash map with each
function in it checked. `vectorof` and `struct/c` hand on the value they were
given, so they take only contracts that are tests.

## Telling a violation from other errors

A broken contract raises an error of its own kind. `contract-violation?`
says whether a value a handler was given is one, and `error-object-kind`
gives the kind of any error as a symbol:

```scheme
(with-handler (lambda (e) (if (contract-violation? e) 'broke-a-contract (error-object-kind e)))
              (norm "not a point"))
;; => broke-a-contract
```

## Dependent contracts

With `->i`, the contract on an argument or on the result can depend on the other
arguments. Each argument has a name, and a contract that uses other arguments
lists them first:

```scheme
(define/contract (vector-at v i)
    (->i ([v vector?]
          [i (v) (and/c int? (</c (vector-length v)))])
         [result any/c])
    (vector-ref v i))

(vector-at (vector 1 2 3) 2) ;; => 3
(vector-at (vector 1 2 3) 3) ;; contract violation, 3 is not less than 3
```

Arguments are checked in an order that lets each contract see the arguments it
names, so a contract can depend on an argument that comes later. A contract
that names no arguments is made once, and one that does is made again for each
call.

The result is written the same way, or as `any` to leave it unchecked. With
`any` and no `#:post`, the function is called in tail position.
`#:pre` and `#:post` are conditions on the call as a whole, and `#:post` can
also name the result. `#:rest` is a contract on the list of extra arguments:

```scheme
(define/contract (clamp low high x)
    (->i ([low number?] [high number?] [x number?])
         #:pre (low high) (<= low high)
         [result (low high) (and/c (>=/c low) (<=/c high))])
    (min high (max low x)))

(define/contract (sum-of-at-least n . xs)
    (->i ([n int?])
         #:rest [xs (n) (lambda (given) (>= (length given) n))]
         [result number?]
         #:post (xs result) (>= result (length xs)))
    (apply + xs))
```

### Optional and keyword arguments

An argument given by keyword has the keyword before it. Optional arguments go
in a second list:

```scheme
(define/contract (clamp-to x #:low low #:high [high 100])
    (->i ([x number?] #:low [low number?])
         (#:high [high (low) (>=/c low)])
         [result (low) (>=/c low)])
    (min high (max low x)))

(clamp-to 500 #:low 10)            ;; => 100
(clamp-to 500 #:low 10 #:high 2)   ;; contract violation, 2 is less than 10
```

An optional argument that a call leaves out is not checked, and the function
uses its own default. To a contract that depends on it, it is
`the-unsupplied-arg`, which `unsupplied-arg?` recognizes.

### Who is blamed

A violation names who broke the contract:

- the caller, written `the caller of name`, for a bad argument or a broken
  `#:pre`
- the function, for a bad result or a broken `#:post`
- the contract, written `the contract on name`, when one of its own
  expressions calls a function argument with something that argument's
  contract does not allow

When a function is passed as an argument, the two sides trade places: the
function it was passed to is blamed for calling it wrongly, and the caller who
passed it is blamed when it returns the wrong thing.

### Where a violation points

A violation is an error of kind `contract-violation`, which is
`ErrorKind::ContractViolation` from Rust. Its message says which argument or
result was refused, by which contract, and who is blamed. The module is
written as the path of its file:

```
contract violation: argument 1 is "x", which (>/c 0) refuses, blaming the caller of half in /home/me/main.scm
```

A message writes `->/c` as `->` and `->*/c` as `->*`.

It points at the call that broke the contract when that call is by name,
of a function a module provides with `contract/out` or defines with
`define/contract`. The caller is named with its module, as
`the caller of name in module`. This holds for a call in tail position too.

A contracted function used as a value, like one passed to `map` or `apply`,
has no one call to point at. Each module that uses it that way gets its own
copy, and a violation through the copy points at the contract, where it was
written, and blames that module.

These point at the contract and name the caller only as `the caller of name`:

- a call written in a module before the `define/contract` of the function
  it calls, when the compiler does not write the contract out (see below)
- a use in code that is in no module, like a string an embedder runs

A function given its contract by calling `bind/c` directly is no different
when a module binds it to a name, as in `(define f (bind/c contract g 'f))`.
One made anywhere else, like inside a function, points at the call of the
function that called `bind/c`.

The place of a call is never looked up while the program runs, so a
violation does not point at the wrong call.

## Checking contracts when compiling

A function a module provides with `contract/out`, or defines with
`define/contract`, has its calls checked when they are compiled. This
covers a contract made of builtin predicates, pure functions the module
defines, comparisons like `(</c n)`, `and/c`, `or/c` and `listof`, or an
`->i` of those without `#:rest`.

A function counts as pure when it assigns nothing, makes no closure, and
calls only builtins that can be run when compiling and other pure functions
of its module. Such a function is run on an argument that is a constant:

```scheme
(provide (contract/out pairs (->/c even-length? any/c)))
(define (even-length? xs) (and (list? xs) (even? (length xs))))

(pairs '(1 2 3))
;; this call always breaks the contract of pairs: argument 1 is (1 2 3),
;; which even-length? refuses
```

There is a limit on how much of it is run for one call. Past that the check
is left for the program.

Each call is compared with the contract where it is written, using the
arguments that are constants, the types of the others, and the lengths of
vectors, lists and strings made by a call that fixes them, like
`(vector 1 2 3)` or `(make-vector 4 0)`. Each check comes out as known to
pass, known to fail, or neither:

- A check known to fail makes the call one that always breaks its
  contract. It is left to raise when it runs, and can be reported, as
  below.
- When every check of the arguments is known to pass, the call goes to
  the function without them. The result is still checked.
- When some are, the call makes the others where it is written and then
  calls the function. This is done for up to three checks left; a call
  with more goes through the contract as usual.
- A call with nothing known is left alone. Its checks are inlined into
  the caller where the contract is small enough, and are decided there if
  constant folding or the types settle them: a value the caller already
  tested with `fixnum?` is not tested again.

A length is only used where nothing can have changed it. A vector bound to
a variable can be pushed to or popped from, so its length counts as known
only if the variable is passed on in one place, and that place is not in a
function that could run again.

A check settled by a length, or by running a function of the program, is
reported when it fails, but is not yet taken out when it passes.

By default a call that is known to break its contract is printed as a
warning. It still compiles, and raises when it runs. `STEEL_CHECK_CONTRACTS`
changes that: `error` (or `1`) stops the compile, and `off` prints nothing.
From Rust, `Engine::check_contracts_when_compiling` sets the same for one
engine, and `Engine::take_contract_warnings` returns what was warned about.

```scheme
;; lib.scm
(provide (contract/out half (->/c (>/c 0) fixnum?))
         (contract/out scaled (->i ([x number?] #:by [by number?]) [result number?])))
(define (half x) (quotient x 2))
(define (scaled x #:by by) (* x by))

;; main.scm
(require "lib.scm")
(define (unused) (half -4))
;; this call always breaks the contract of half: argument 1 is -4, which (>/c 0) refuses
(define (label s) (scaled (string-append s "!") #:by 2))
;; this call always breaks the contract of scaled: argument 1 is of type string, which number? refuses
```

With a contract that compares with a length:

```scheme
;; lib.scm
(provide (contract/out at (->i ([v vector?] [i (v) (</c (vector-length v))]) any)))
(define (at v i) (vector-ref v i))

;; main.scm
(require "lib.scm")
(define (third) (at (vector 1 2 3) 3))
;; this call always breaks the contract of at: argument 2 is 3, which
;; (</c (vector-length v)) refuses, and argument 1 is a vector of length 3
```

A contract also says something of the values around a call. Once a call
has returned, its arguments were what the contract accepts and its result
is too, and inside a function defined with `define/contract` the arguments
are what its contract accepts. This is used to find calls that break a
contract:

```scheme
;; lib.scm
(provide (contract/out count-of (->/c list? fixnum?))
         (contract/out shout (->/c string? string?)))
(define (count-of xs) (length xs))
(define (shout s) (string-upcase s))

;; main.scm
(require "lib.scm")
(define (label xs) (shout (count-of xs)))
;; this call always breaks the contract of shout: argument 1 is of type
;; int, which string? refuses
```

It is not yet used to take checks out. `STEEL_TRUST_CONTRACT_FACTS=1` does
that: a value one contract checked is not checked again by the next. Only
builtin type predicates count, `int?` among them, and a function that
calls itself is left out, since it calls itself without its contract.

Only functions defined in modules are checked this way. A name defined at
the top level can be defined again later.

Taking a check out because it was proven relies on the compiler being
right. `STEEL_VERIFY_CONTRACT_PROOFS=1` leaves every such check in, and
raises an error that names the compiler if one fails. Running a test suite
with it set is a way to find a mistake in the proofs.
`STEEL_DECIDE_CONTRACT_CHECKS=0` leaves every check in without that.
