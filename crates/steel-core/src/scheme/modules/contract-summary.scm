;; What a contract asks of a call, worked out from how it is written, for the
;; compiler to read. A combinator like `and/c` is known by how it is spelled,
;; so it is written out as `(#%means and/c 'and/c test)`, for the compiler to
;; check that the name means the contract module's where the contract is.
(provide #%function-contract-summary
         #%dependent-contract-summary
         #%contract-location)

(begin-for-syntax
  (define (#%spelled? stx name)
    (and (identifier? stx) (equal? (syntax-e stx) name)))

  (define (#%keyword-spelled? stx name)
    (let ([datum (syntax-e stx)]) (and (keyword? datum) (equal? (to-string datum) name))))

  ;; `test`, which holds when `combinator` is the contract module's `name`
  (define (#%meaning library combinator test)
    (with-syntax ([means (datum->syntax library '#%means)]
                  [combinator combinator]
                  [test test])
      #'(means combinator 'combinator test)))

  ;; The builtin a comparison contract like `(</c n)` calls, or #f
  (define (#%comparison-builtin combinator)
    (cond
      [(#%spelled? combinator '</c) '<]
      [(#%spelled? combinator '>/c) '>]
      [(#%spelled? combinator '<=/c) '<=]
      [(#%spelled? combinator '>=/c) '>=]
      [else #f]))

  ;; The test that `value` passes the contract written as `part`: syntax, or
  ;; #f for a contract that is not a test. `operands` is 'numbers when a
  ;; comparison can only be with a number written out, since the contract is
  ;; made once, and 'expressions when it is made for each call. `library`
  ;; gives the contract module's names their meaning.
  (define (#%part-test library part value operands)
    (let ([items (syntax->list part)])
      (cond
        [(#%spelled? part 'any/c) (#%meaning library part #'#t)]
        [(identifier? part)
         (with-syntax ([passes? (datum->syntax library '#%passes?)]
                       [predicate part]
                       [value value])
           #'(passes? predicate value))]
        [(not items) #f]
        [(and (= (length items) 3) (#%spelled? (car items) 'and/c))
         (let ([first (#%part-test library (cadr items) value operands)]
               [second (#%part-test library (caddr items) value operands)])
           (and first
                second
                (with-syntax ([first first]
                              [second second])
                  (#%meaning library (car items) #'(if first second #f)))))]
        [(and (= (length items) 3) (#%spelled? (car items) 'or/c))
         (let ([first (#%part-test library (cadr items) value operands)]
               [second (#%part-test library (caddr items) value operands)])
           (and first
                second
                (with-syntax ([first first]
                              [second second])
                  (#%meaning library (car items) #'(if first #t second)))))]
        [(and (= (length items) 2) (#%spelled? (car items) 'listof))
         (#%tests-of-parts library (car items) 'every '() (cdr items) value operands)]
        [(and (= (length items) 2) (#%spelled? (car items) 'vectorof))
         (#%tests-of-parts library (car items) 'every-element '() (cdr items) value operands)]
        [(and (= (length items) 3) (or (#%spelled? (car items) 'hashof) (#%spelled? (car items) 'hash/c)))
         (#%tests-of-parts library (car items) 'every-entry '() (cdr items) value operands)]
        [(and (= (length items) 3) (#%spelled? (car items) 'cons/c))
         (let* ([insides (generate-temporaries (cdr items))]
                [first (#%part-test library (cadr items) (car insides) operands)]
                [rest (#%part-test library (caddr items) (cadr insides) operands)])
           (and first
                rest
                (with-syntax ([pair? (datum->syntax library 'pair?)]
                              [car (datum->syntax library 'car)]
                              [cdr (datum->syntax library 'cdr)]
                              [(head tail) insides]
                              [first first]
                              [rest rest]
                              [value value])
                  (#%meaning library
                             (car items)
                             #'(if (pair? value)
                                   (if (let ([head (car value)]) first)
                                       (let ([tail (cdr value)]) rest)
                                       #f)
                                   #f)))))]
        ;; The predicate of the struct, then a test of each field
        [(and (>= (length items) 2) (#%spelled? (car items) 'struct/c) (identifier? (cadr items)))
         (let ([fields (with-syntax ([predicate (cadr items)])
                         (#%tests-of-parts library (car items) 'fields (list #''predicate) (cddr items) value operands))])
           (and fields
                (with-syntax ([passes? (datum->syntax library '#%passes?)]
                              [predicate (cadr items)]
                              [value value]
                              [fields fields])
                  #'(if (passes? predicate value) fields #f))))]
        [(and (= (length items) 2) (#%comparison-builtin (car items)))
         (and (or (equal? operands 'expressions) (number? (syntax-e (cadr items))))
              (with-syntax ([compare (datum->syntax library (#%comparison-builtin (car items)))]
                            [operand (cadr items)]
                            [value value])
                (#%meaning library (car items) #'(compare value operand))))]
        [else #f])))

  ;; The test a combinator makes of the tests of its `parts`, each of
  ;; something inside `value`: `(#%summary-part 'kind value noted ... (let
  ;; ([inside value]) test) ...)`, or #f when a part is not a test. Written
  ;; without a function of what is inside: one in the summary would be moved
  ;; out of it before the compiler reads it.
  (define (#%tests-of-parts library combinator kind noted parts value operands)
    (let* ([insides (generate-temporaries parts)]
           [tests (map (lambda (part inside) (#%part-test library part inside operands)) parts insides)])
      (and (#%every? (lambda (test) test) tests)
           (#%meaning library
                      combinator
                      (#%summary-part library
                                      kind
                                      (cons value
                                            (append noted
                                                    (map (lambda (inside test)
                                                           (with-syntax ([inside inside]
                                                                         [test test]
                                                                         [value value])
                                                             #'(let ([inside value]) test)))
                                                         insides
                                                         tests))))))))

  ;; One piece of a summary, `(#%summary-part 'kind piece ...)`
  (define (#%summary-part library kind pieces)
    (with-syntax ([part (datum->syntax library '#%summary-part)]
                  [kind kind]
                  [(piece ...) pieces])
      #'(part 'kind piece ...)))

  (define (#%all-but-last lst)
    (if (null? (cdr lst))
        '()
        (cons (car lst) (#%all-but-last (cdr lst)))))

  (define (#%every? pred lst)
    (or (null? lst) (and (pred (car lst)) (#%every? pred (cdr lst)))))

  (define (#%first-where pred lst)
    (cond
      [(null? lst) #f]
      [(pred (car lst)) (car lst)]
      [else (#%first-where pred (cdr lst))]))

  ;; What is asked of the argument at `position` of an `->/c` contract. A
  ;; part that is written as a call of something this does not know is
  ;; taken as the contract of a function: the compiler looks at the summary
  ;; that part has beside it.
  (define (#%function-argument-asked library part value position)
    (let ([test (#%part-test library part value 'numbers)])
      (with-syntax ([position position]
                    [part part])
        (cond
          [test
           (with-syntax ([test test])
             (#%summary-part library 'argument (list #'position #'test #''part)))]
          [(syntax->list part) (#%summary-part library 'wrapped (list #'position #''part))]
          [else #f]))))

  ;; What `(->/c part ... result)` asks of a call
  (define (#%function-summary library parts)
    (let* ([arguments (#%all-but-last parts)]
           [given (generate-temporaries arguments)]
           [output (car (generate-temporaries (list #'output)))]
           [asked (map (lambda (part value position)
                         (#%function-argument-asked library part value position))
                       arguments
                       given
                       (range 0 (length arguments)))]
           [result (#%part-test library (last parts) output 'numbers)])
      (and (not (member #f asked))
           result
           (with-syntax ([(given ...) given]
                         [output output]
                         [summary (#%summary-part
                                   library
                                   'function
                                   (append asked (list (#%summary-part library 'result (list result)))))])
             #'(lambda (given ... output) summary)))))

  ;; One argument of an `->i` contract as written: its name, the names its
  ;; contract uses or #f, the contract, the keyword it is given by or #f, and
  ;; whether it can be left out. #f for anything else.
  (define (#%dependent-argument part keyword optional?)
    (let ([items (syntax->list part)])
      (cond
        [(not items) #f]
        [(and (= (length items) 2) (identifier? (car items)))
         (list (car items) #f (cadr items) keyword optional?)]
        [(and (= (length items) 3) (identifier? (car items)) (syntax->list (cadr items)))
         (list (car items) (syntax->list (cadr items)) (caddr items) keyword optional?)]
        [else #f])))

  ;; The arguments in a list of them, where a keyword comes before the
  ;; argument it gives. #f when one is not an argument.
  (define (#%dependent-arguments parts optional?)
    (cond
      [(null? parts) '()]
      [(keyword? (syntax-e (car parts)))
       (and (pair? (cdr parts))
            (let ([argument (#%dependent-argument (cadr parts) (car parts) optional?)]
                  [rest (#%dependent-arguments (cddr parts) optional?)])
              (and argument rest (cons argument rest))))]
      [else
       (let ([argument (#%dependent-argument (car parts) #f optional?)]
             [rest (#%dependent-arguments (cdr parts) optional?)])
         (and argument rest (cons argument rest)))]))

  ;; `test` with each of `names` bound to the variable holding the value of
  ;; that name, by `variables`, pairs of a name and a variable. #f when a
  ;; name has no variable.
  (define (#%with-dependencies names test variables)
    (let ([holding (map (lambda (name) (assoc (syntax-e name) variables)) (or names '()))])
      (cond
        [(or (not names) (null? names)) test]
        [(member #f holding) #f]
        [else
         (with-syntax ([(name ...) names]
                       [(variable ...) (map cdr holding)]
                       [test test])
           #'(let ([name variable] ...) test))])))

  ;; The positions of `arguments` in an order where each comes after the
  ;; ones its contract uses. #f when there is none.
  (define (#%checking-order arguments checked)
    (define names (map (lambda (argument) (syntax-e (car argument))) arguments))
    (define (checked-already? name)
      (#%first-where (lambda (done) (equal? (list-ref names done) (syntax-e name))) checked))
    (define (ready? position)
      (and (not (member position checked))
           (#%every? checked-already? (or (cadr (list-ref arguments position)) '()))))
    (if (= (length checked) (length arguments))
        (reverse checked)
        (let ([next (#%first-where ready? (range 0 (length arguments)))])
          (and next (#%checking-order arguments (cons next checked))))))

  ;; The test of the argument at `position`, as a piece of a summary. #f
  ;; when its contract is not a test.
  (define (#%dependent-argument-asked library arguments position given variables)
    (let* ([argument (list-ref arguments position)]
           [value (list-ref given position)]
           [uses (cadr argument)]
           [test (#%part-test library (caddr argument) value (if uses 'expressions 'numbers))]
           [test (and test (#%with-dependencies uses test variables))])
      (and test
           (with-syntax ([position position]
                         [unsupplied? (datum->syntax library 'unsupplied-arg?)]
                         [value value]
                         [test test]
                         [written (caddr argument)])
             ;; One that can be left out is not checked when it was
             (#%summary-part library
                             'argument
                             (list #'position
                                   (if (list-ref argument 4)
                                       #'(if (unsupplied? value) #t test)
                                       #'test)
                                   #''written))))))

  ;; How the argument is given, as a piece of a summary
  (define (#%parameter-written library argument)
    (with-syntax ([optional? (list-ref argument 4)]
                  [#%keyword-argument (datum->syntax library '#%keyword-argument)])
      (#%summary-part library
                      'parameter
                      (list (if (list-ref argument 3)
                                (with-syntax ([keyword (list-ref argument 3)])
                                  #'(#%keyword-argument 'keyword keyword))
                                #'#f)
                            #'optional?))))

  ;; What an `->i` contract asks of a call. `pre` and `post` are each #f or
  ;; a list of the names used and an expression. `range` is #f or a list of
  ;; its name, the names its contract uses or #f, and the contract.
  (define (#%dependent-summary library arguments pre range post)
    (let* ([given (generate-temporaries (map car arguments))]
           [output (car (generate-temporaries (list #'output)))]
           [variables (map (lambda (argument variable) (cons (syntax-e (car argument)) variable))
                           arguments
                           given)]
           [order (#%checking-order arguments '())]
           [asked (and order
                       (map (lambda (position)
                              (#%dependent-argument-asked library arguments position given variables))
                            order))]
           [pre-test (or (not pre) (#%with-dependencies (car pre) (cadr pre) variables))]
           [range-test (or (not range)
                           (let ([test (#%part-test library
                                                    (caddr range)
                                                    output
                                                    (if (cadr range) 'expressions 'numbers))])
                             (and test (#%with-dependencies (cadr range) test variables))))]
           [with-result (if range
                            (cons (cons (syntax-e (car range)) output) variables)
                            variables)]
           [post-test (or (not post) (#%with-dependencies (car post) (cadr post) with-result))])
      (and asked
           (not (member #f asked))
           pre-test
           range-test
           post-test
           (with-syntax
               ([(given ...) given]
                [output output]
                [summary
                 (#%summary-part
                  library
                  'dependent
                  (append
                   (list (#%summary-part library
                                         'parameters
                                         (map (lambda (argument) (#%parameter-written library argument))
                                              arguments)))
                   asked
                   (if pre
                       (with-syntax ([written (cadr pre)])
                         (list (#%summary-part library 'precondition (list pre-test #''written))))
                       '())
                   (if range (list (#%summary-part library 'result (list range-test))) '())
                   (if post (list (#%summary-part library 'result (list post-test))) '())))])
             #'(lambda (given ... output) summary)))))

  ;; A `#:pre` or `#:post` condition as written: the names it uses and the
  ;; expression. #f for anything else.
  (define (#%dependent-condition names expression)
    (and (syntax->list names) (list (syntax->list names) expression)))

  ;; The range of an `->i` contract as written: #t for `any`, a list of its
  ;; name, the names its contract uses or #f, and the contract, or #f.
  (define (#%dependent-range range)
    (if (#%spelled? range 'any)
        #t
        (let ([argument (#%dependent-argument range #f #f)])
          (and argument (list (car argument) (cadr argument) (caddr argument))))))

  ;; What comes after the arguments of an `->i` contract, as a list of the
  ;; `#:pre` condition, the range and the `#:post` condition, each #f when
  ;; left out. #f when it is something else, which goes for a `#:rest`
  ;; argument.
  (define (#%after-arguments items)
    (let* ([pre? (and (>= (length items) 3) (#%keyword-spelled? (car items) "#:pre"))]
           [pre (and pre? (#%dependent-condition (cadr items) (caddr items)))]
           [items (if pre? (cdddr items) items)]
           [range (and (pair? items) (#%dependent-range (car items)))]
           [after (if (pair? items) (cdr items) '())]
           [post? (and (= (length after) 3) (#%keyword-spelled? (car after) "#:post"))]
           [post (and post? (#%dependent-condition (cadr after) (caddr after)))])
      (and (or (not pre?) pre)
           range
           (or (null? after) post)
           (list pre (if (equal? range #t) #f range) post))))

  ;; What `(->i (argument ...) ...)` asks of a call, given what follows
  ;; `->i`. #f when it can't be written out as tests.
  (define (#%dependent-contract-asked library items)
    (let* ([required (and (pair? items) (syntax->list (car items)))]
           [after (if (pair? items) (cdr items) '())]
           ;; The second list is the arguments that can be left out, unless it
           ;; is the range: the last thing, or the thing before `#:post`
           [range-next? (or (= (length after) 1)
                            (and (= (length after) 4) (#%keyword-spelled? (cadr after) "#:post")))]
           [optional (and (pair? after)
                          (not range-next?)
                          (not (keyword? (syntax-e (car after))))
                          (syntax->list (car after)))]
           [after (if optional (cdr after) after)]
           [required (and required (#%dependent-arguments required #f))]
           [optional (if optional (#%dependent-arguments optional #t) '())]
           [following (#%after-arguments after)])
      (and required
           optional
           following
           (#%dependent-summary library
                                (append required optional)
                                (car following)
                                (cadr following)
                                (caddr following))))))

;; What `(->/c part ... result)` asks of a call. `library` is any name
;; written in the contract module, which gives that module's names their
;; meaning.
(define-syntax (#%function-contract-asked stx)
  (syntax-case stx ()
    [(_ library part ...) (or (#%function-summary #'library (syntax->list #'(part ...))) #'#f)]))

;; What an `->i` contract asks of a call, given what follows `->i`.
(define-syntax (#%dependent-contract-written stx)
  (syntax-case stx ()
    [(_ library item ...)
     (or (#%dependent-contract-asked #'library (syntax->list #'(item ...))) #'#f)]))

;; Where `contract` is written, as the span a violation is reported at.
(define-syntax (#%contract-written-at stx)
  (syntax-case stx ()
    [(_ contract)
     (with-syntax ([span (datum->syntax stx (syntax-span #'contract))])
       #'(quote span))]))

;; What the module provides are syntax-rules macros over the procedural ones
(define-syntax #%function-contract-summary
  (syntax-rules ()
    [(_ . parts) (#%function-contract-asked . parts)]))

(define-syntax #%dependent-contract-summary
  (syntax-rules ()
    [(_ . parts) (#%dependent-contract-written . parts)]))

(define-syntax #%contract-location
  (syntax-rules ()
    [(_ contract) (#%contract-written-at contract)]))
