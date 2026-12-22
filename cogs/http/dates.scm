(require-builtin steel/time)
(require "chars.scm")

(provide http-date
         parse-http-date
         current-http-date)

(define *day-names* (vector "Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))

(define *long-day-names*
  (vector "Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(define *month-names*
  (vector "Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (pad2 n)
  (if (< n 10)
      (string-append "0" (int->string n))
      (int->string n)))

;; The (year month day) of a count of days since 1970-01-01
(define (civil-from-days days)
  (let* ([z (+ days 719468)]
         [era (quotient (if (>= z 0)
                            z
                            (- z 146096))
                        146097)]
         [doe (- z (* era 146097))]
         [yoe (quotient (+ (- doe (quotient doe 1460)) (quotient doe 36524) (- (quotient doe 146096)))
                        365)]
         [doy (- doe (+ (* 365 yoe) (quotient yoe 4) (- (quotient yoe 100))))]
         [mp (quotient (+ (* 5 doy) 2) 153)]
         [day (+ (- doy (quotient (+ (* 153 mp) 2) 5)) 1)]
         [month (if (< mp 10)
                    (+ mp 3)
                    (- mp 9))]
         [year (+ yoe (* era 400) (if (<= month 2) 1 0))])
    (list year month day)))

;; The count of days since 1970-01-01 of a date
(define (days-from-civil year month day)
  (let* ([y (if (<= month 2)
                (- year 1)
                year)]
         [era (quotient (if (>= y 0)
                            y
                            (- y 399))
                        400)]
         [yoe (- y (* era 400))]
         [doy (+ (quotient (+ (* 153
                                 (if (> month 2)
                                     (- month 3)
                                     (+ month 9)))
                              2)
                           5)
                 (- day 1))]
         [doe (+ (* yoe 365) (quotient yoe 4) (- (quotient yoe 100)) doy)])
    (+ (* era 146097) doe -719468)))

(define (leap-year? year)
  (and (equal? (remainder year 4) 0)
       (or (not (equal? (remainder year 100) 0)) (equal? (remainder year 400) 0))))

(define (days-in-month year month)
  (cond
    [(equal? month 2) (if (leap-year? year) 29 28)]
    [(member month '(4 6 9 11)) 30]
    [else 31]))

;;@doc
;; Unix time `seconds`, from 1970 on, as an HTTP date, such as `Sun, 06 Nov 1994 08:49:37 GMT`
;;
;; (http-date seconds) -> string?
;;
;; * seconds : int?
(define (http-date seconds)
  (define days (quotient seconds 86400))
  (define of-day (- seconds (* days 86400)))
  (define date (civil-from-days days))
  (string-append (vector-ref *day-names* (modulo (+ days 4) 7))
                 ", "
                 (pad2 (list-ref date 2))
                 " "
                 (vector-ref *month-names* (- (list-ref date 1) 1))
                 " "
                 (int->string (car date))
                 " "
                 (pad2 (quotient of-day 3600))
                 ":"
                 (pad2 (quotient (remainder of-day 3600) 60))
                 ":"
                 (pad2 (remainder of-day 60))
                 " GMT"))

;; The last date made, as (seconds . text), since a busy server sends the
;; same one many times a second
(define *last-date* (box (cons -1 "")))

;;@doc
;; The current time as an HTTP date, for a `Date` header
;;
;; (current-http-date) -> string?
(define (current-http-date)
  (define now (current-second))
  (define last (unbox *last-date*))
  (if (equal? (car last) now)
      (cdr last)
      (let ([text (http-date now)])
        (set-box! *last-date* (cons now text))
        text)))

(define (number-in text low high)
  (and (digits? text)
       (let ([n (string->number text)])
         (and (>= n low) (<= n high) n))))

(define (index-in names name)
  (let loop ([at 0])
    (cond
      [(>= at (vector-length names)) #f]
      [(equal? (vector-ref names at) name) at]
      [else (loop (+ at 1))])))

(define (month-number name)
  (define at (index-in *month-names* name))
  (and at (+ at 1)))

;; A two digit year read as the latest year ending in those digits that is
;; not more than 50 years from now, as RFC 9110 says
(define (full-year two-digits)
  (define this-year (car (civil-from-days (quotient (current-second) 86400))))
  (define year (+ (* (quotient this-year 100) 100) two-digits))
  (if (> year (+ this-year 50))
      (- year 100)
      year))

;; The Unix time of a date from its parts, or #f when they don't make a date
(define (date-seconds year month day clock)
  (define times (split-many clock ":"))
  (and year
       month
       day
       (>= year 1970)
       (<= day (days-in-month year month))
       (equal? (length times) 3)
       (let ([hours (number-in (list-ref times 0) 0 23)]
             [minutes (number-in (list-ref times 1) 0 59)]
             [seconds (number-in (list-ref times 2) 0 60)])
         (and hours
              minutes
              seconds
              (+ (* (days-from-civil year month day) 86400) (* hours 3600) (* minutes 60) seconds)))))

;; Sun, 06 Nov 1994 08:49:37 GMT
(define (parse-imf-fixdate parts)
  (and (equal? (length parts) 6)
       (index-in *day-names* (list-ref parts 0))
       (equal? (list-ref parts 5) "GMT")
       (date-seconds (number-in (list-ref parts 3) 0 9999)
                     (month-number (list-ref parts 2))
                     (and (equal? (string-length (list-ref parts 1)) 2) (number-in (list-ref parts 1) 1 31))
                     (list-ref parts 4))))

;; Sunday, 06-Nov-94 08:49:37 GMT
(define (parse-rfc850-date parts)
  (and (equal? (length parts) 4)
       (index-in *long-day-names* (list-ref parts 0))
       (equal? (list-ref parts 3) "GMT")
       (let ([date (split-many (list-ref parts 1) "-")])
         (and (equal? (length date) 3)
              (equal? (string-length (list-ref date 2)) 2)
              (let ([year (number-in (list-ref date 2) 0 99)])
                (date-seconds (and year (full-year year))
                              (month-number (list-ref date 1))
                              (and (equal? (string-length (list-ref date 0)) 2)
                                   (number-in (list-ref date 0) 1 31))
                              (list-ref parts 2)))))))

;; Sun Nov  6 08:49:37 1994
(define (parse-asctime-date parts)
  (and (equal? (length parts) 5)
       (index-in *day-names* (list-ref parts 0))
       (date-seconds (number-in (list-ref parts 4) 0 9999)
                     (month-number (list-ref parts 1))
                     (number-in (list-ref parts 2) 1 31)
                     (list-ref parts 3))))

;;@doc
;; The Unix time of an HTTP date, or #f for anything that isn't one. It reads
;; the usual form, `Sun, 06 Nov 1994 08:49:37 GMT`, and the two older ones
;; HTTP still asks recipients to accept: `Sunday, 06-Nov-94 08:49:37 GMT` and
;; `Sun Nov  6 08:49:37 1994`.
;;
;; (parse-http-date text) -> (or/c int? #f)
;;
;; * text : string?
(define (parse-http-date text)
  (define words (filter (lambda (word) (not (equal? word ""))) (split-many (trim text) " ")))
  (cond
    [(null? words) #f]
    [(ends-with? (car words) ",")
     (let* ([day-name (substring (car words) 0 (- (string-length (car words)) 1))]
            [parts (cons day-name (cdr words))])
       (if (equal? (length parts) 6)
           (parse-imf-fixdate parts)
           (parse-rfc850-date parts)))]
    [else (parse-asctime-date words)]))
