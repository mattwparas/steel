(require "chars.scm")

(provide header-name=?
         token?
         normalize-headers
         header-ref
         header-ref*
         header-tokens
         header-parts
         header-contains?
         header-set
         header-add
         header-default
         header-remove
         header-names
         headers->string
         parse-header-line)

;;@doc
;; Whether two header names are the same, ignoring case
(define (header-name=? left right)
  (string-ci=? left right))

(define (header-value->string value)
  (cond
    [(string? value) value]
    [(symbol? value) (symbol->string value)]
    [(number? value) (number->string value)]
    [else (error "http: a header value has to be a string, symbol or number, got:" value)]))

(define (token-char? char)
  (define code (char->integer char))
  (or (and (>= code 48) (<= code 57))
      (and (>= code 65) (<= code 90))
      (and (>= code 97) (<= code 122))
      (string-contains? "!#$%&'*+-.^_`|~" char)))

(define (token? str)
  (and (not (equal? str "")) (every-char? str token-char?)))

(define (field-value? value)
  (not
   (or (string-contains? value "\r") (string-contains? value "\n") (string-contains? value "\0"))))

(define (check-header name value)
  (unless (token? name)
    (error "http: not a usable header name:" name))
  (unless (field-value? value)
    (error "http: a header value cannot contain a newline or a nul:" value))
  (cons name value))

(define (normalize-headers headers)
  (cond
    [(hash? headers)
     (normalize-headers (map (lambda (key) (cons key (hash-get headers key)))
                             (hash-keys->list headers)))]
    [(list? headers)
     (map (lambda (entry)
            (cond
              [(and (list? entry) (equal? (length entry) 2))
               (check-header (header-value->string (car entry))
                             (header-value->string (list-ref entry 1)))]
              [(pair? entry)
               (check-header (header-value->string (car entry)) (header-value->string (cdr entry)))]
              [else (error "http: not a usable header:" entry)]))
          headers)]
    [else (error "http: headers have to be a list or a hashmap, got:" headers)]))

;;@doc
;; The first value held under `name`, or `default` when there is none
(define (header-ref headers name [default #f])
  (let loop ([rest headers])
    (cond
      [(empty? rest) default]
      [(header-name=? (car (car rest)) name) (cdr (car rest))]
      [else (loop (cdr rest))])))

;;@doc
;; Every value held under `name`
(define (header-ref* headers name)
  (let loop ([rest headers]
             [found '()])
    (cond
      [(empty? rest) (reverse found)]
      [(header-name=? (car (car rest)) name) (loop (cdr rest) (cons (cdr (car rest)) found))]
      [else (loop (cdr rest) found)])))

;; The trimmed comma separated parts of `value` consed onto `parts`, last first
(define (value-parts value parts)
  (if (string-contains? value ",")
      (foldl (lambda (part parts) (cons (trim part) parts)) parts (split-many value ","))
      (cons (trim value) parts)))

;; `header-parts`, last first
(define (header-parts-reversed headers name)
  (let loop ([rest headers]
             [parts '()])
    (cond
      [(empty? rest) parts]
      [(header-name=? (car (car rest)) name) (loop (cdr rest) (value-parts (cdr (car rest)) parts))]
      [else (loop (cdr rest) parts)])))

;;@doc
;; The comma separated parts of every value held under `name`, trimmed
(define (header-parts headers name)
  (reverse (header-parts-reversed headers name)))

;; Folding the reversed parts puts the tokens back in order
(define (header-tokens headers name)
  (foldl (lambda (part tokens)
           (if (equal? part "")
               tokens
               (cons (string-downcase part) tokens)))
         '()
         (header-parts-reversed headers name)))

;;@doc
;; Whether `name` is present
(define (header-contains? headers name)
  (let loop ([rest headers])
    (cond
      [(empty? rest) #f]
      [(header-name=? (car (car rest)) name) #t]
      [else (loop (cdr rest))])))

;;@doc
;; Removes every value held under `name`.
(define (header-remove headers name)
  (if (header-contains? headers name)
      (filter (lambda (entry) (not (header-name=? (car entry) name))) headers)
      headers))

;;@doc
;; Adds `name` at the end, keeping any value already there.
(define (header-add headers name value)
  (append headers (list (check-header name (header-value->string value)))))

;;@doc
;; Sets `name` at the end, removing any value already there.
(define (header-set headers name value)
  (header-add (header-remove headers name) name value))

;;@doc
;; Sets `name` only when it is not already present.
(define (header-default headers name value)
  (if (header-contains? headers name)
      headers
      (header-add headers name value)))

;;@doc
;; The header names, in order
(define (header-names headers)
  (map car headers))

(define (headers->string headers)
  (string-join (map (lambda (entry) (string-append (car entry) ": " (cdr entry) "\r\n")) headers)))

;;@doc
;; Parses one header line into a trimmed `(name . value)` pair, or `#false`.
(define (parse-header-line line)
  (define split (split-once line ":"))
  (if (and (list? split) (token? (car split)) (field-value? (list-ref split 1)))
      (cons (car split) (trim (list-ref split 1)))
      #f))
