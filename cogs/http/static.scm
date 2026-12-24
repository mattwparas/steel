(require-builtin steel/filesystem)
(require-builtin steel/time)
(require "chars.scm")
(require "url.scm")
(require "message.scm")
(require "dates.scm")

(provide static-files
         *content-types*
         content-type-for)

;;@doc
;; The `Content-Type` sent for each file extension, matched without regard to
;; case. A file with an extension not listed here is sent as
;; `application/octet-stream`.
(define *content-types*
  (list (cons "html" "text/html; charset=utf-8")
        (cons "htm" "text/html; charset=utf-8")
        (cons "css" "text/css; charset=utf-8")
        (cons "js" "text/javascript; charset=utf-8")
        (cons "mjs" "text/javascript; charset=utf-8")
        (cons "json" "application/json")
        (cons "map" "application/json")
        (cons "xml" "application/xml")
        (cons "rss" "application/rss+xml")
        (cons "atom" "application/atom+xml")
        (cons "txt" "text/plain; charset=utf-8")
        (cons "md" "text/markdown; charset=utf-8")
        (cons "csv" "text/csv; charset=utf-8")
        (cons "scm" "text/plain; charset=utf-8")
        (cons "svg" "image/svg+xml")
        (cons "png" "image/png")
        (cons "jpg" "image/jpeg")
        (cons "jpeg" "image/jpeg")
        (cons "gif" "image/gif")
        (cons "webp" "image/webp")
        (cons "avif" "image/avif")
        (cons "ico" "image/x-icon")
        (cons "woff" "font/woff")
        (cons "woff2" "font/woff2")
        (cons "ttf" "font/ttf")
        (cons "otf" "font/otf")
        (cons "wasm" "application/wasm")
        (cons "pdf" "application/pdf")
        (cons "zip" "application/zip")
        (cons "gz" "application/gzip")
        (cons "tgz" "application/gzip")
        (cons "tar" "application/x-tar")
        (cons "xz" "application/x-xz")
        (cons "zst" "application/zstd")
        (cons "mp3" "audio/mpeg")
        (cons "ogg" "audio/ogg")
        (cons "mp4" "video/mp4")
        (cons "webm" "video/webm")))

;; The extension of the last part of `path`, in lower case, or #f. A name
;; like `.profile` has none.
(define (file-extension path)
  (define parts (split-many (last (split-many path "/")) "."))
  (cond
    [(null? (cdr parts)) #f]
    [(and (equal? (car parts) "") (null? (cddr parts))) #f]
    [else (string-downcase (last parts))]))

;;@doc
;; The `Content-Type` for the file at `path`, looked up by its extension in
;; `types`, then in `*content-types*`.
;;
;; (content-type-for path [types]) -> string?
;;
;; * path : string?
;; * types : list? = '() - more (extension . type) pairs, checked first
(define (content-type-for path [types '()])
  (define ext (file-extension path))
  (define found (and ext (or (assoc ext types) (assoc ext *content-types*))))
  (if found
      (cdr found)
      "application/octet-stream"))

;; How long after 1970 the file behind `metadata` was last changed, or #f
;; for a time before then
(define (modified-since-epoch metadata)
  (with-handler (lambda (err) #f)
                (system-time-duration-since (fs-metadata-modified metadata) system-time/unix-epoch)))

(define *nul* (string (integer->char 0)))

;; The parts of a request path, decoded, or #f when a part could reach
;; outside the root: `..`, `.`, one holding a slash, a backslash or a NUL, or
;; one whose escapes aren't utf8.
;; Parts starting with a dot are refused too, unless `dotfiles` is set.
(define (path-parts raw dotfiles)
  (let loop ([parts (split-many raw "/")]
             [kept '()])
    (cond
      [(null? parts) (reverse kept)]
      [(equal? (car parts) "") (loop (cdr parts) kept)]
      [else
       ;; escapes that aren't utf8 can't name a file here
       (let ([part (with-handler (lambda (err) #f) (url-decode (car parts) #:form #f))])
         (if (or (not part)
                 (equal? part ".")
                 (equal? part "..")
                 (string-contains? part "/")
                 (string-contains? part "\\")
                 (string-contains? part *nul*)
                 (and (not dotfiles) (starts-with? part ".")))
             #f
             (loop (cdr parts) (cons part kept))))])))

;; A procedure that takes a path to the path with its links followed, when
;; that is still under `root`, else #f. Unless `dotfiles` is set, a link that
;; leads to a name starting with a dot, such as a `.git` directory, gives #f
;; too.
(define (path-resolver root dotfiles)
  (define prefix
    (if (ends-with? root "/")
        root
        (string-append root "/")))
  (lambda (path)
    (define real (with-handler (lambda (err) #f) (canonicalize-path path)))
    (cond
      [(not real) #f]
      [(equal? real root) real]
      [(not (starts-with? real prefix)) #f]
      [(and (not dotfiles)
            (any-passes? (lambda (part) (starts-with? part "."))
                  (split-many (substring real (string-length prefix) (string-length real)) "/")))
       #f]
      [else real])))

(define (metadata-of path)
  (with-handler (lambda (err) #f) (file-metadata path)))

(define (text-response status text [headers '()])
  (make-response status
                 #:headers (cons (cons "Content-Type" "text/plain; charset=utf-8") headers)
                 #:body text))

;; The entity tags listed in an If-None-Match or If-Range value
(define (listed-tags sent name)
  (map trim (apply append (map (lambda (value) (split-many value ",")) (request-header* sent name)))))

(define (weak-equal? a b)
  (define (strip-weak-mark tag)
    (if (starts-with? tag "W/")
        (substring tag 2 (string-length tag))
        tag))
  (equal? (strip-weak-mark a) (strip-weak-mark b)))

;; Whether the client already has this version of the file
(define (not-modified? sent etag modified)
  (define tags (listed-tags sent "If-None-Match"))
  (cond
    [(not (null? tags)) (or (member "*" tags) (any-passes? (lambda (tag) (weak-equal? tag etag)) tags))]
    [else
     (let* ([since (request-header sent "If-Modified-Since")]
            [at (and since (parse-http-date since))])
       (and at (<= modified at)))]))

(define (any-passes? ok? items)
  (cond
    [(null? items) #f]
    [(ok? (car items)) #t]
    [else (any-passes? ok? (cdr items))]))

;; What a Range header asks of a file of `size` bytes: a (start . length)
;; pair, 'unsatisfiable, or #f to send the whole file. Several ranges at once
;; are answered with the whole file.
(define (requested-range value size)
  (define split (split-once (trim value) "="))
  (cond
    [(not (list? split)) #f]
    [(not (equal? (string-downcase (trim (car split))) "bytes")) #f]
    [(string-contains? (list-ref split 1) ",") #f]
    [else
     (let ([bounds (split-once (trim (list-ref split 1)) "-")])
       (cond
         [(not (list? bounds)) #f]
         ;; -n: the last n bytes
         [(equal? (car bounds) "")
          (let ([wanted (and (digits? (list-ref bounds 1)) (string->number (list-ref bounds 1)))])
            (cond
              [(not wanted) #f]
              [(or (equal? wanted 0) (equal? size 0)) 'unsatisfiable]
              [else
               (let ([start (max 0 (- size wanted))])
                 (cons start (- size start)))]))]
         [(not (digits? (car bounds))) #f]
         [else
          (let ([start (string->number (car bounds))]
                [end (cond
                       [(equal? (list-ref bounds 1) "") (- size 1)]
                       [(digits? (list-ref bounds 1)) (string->number (list-ref bounds 1))]
                       [else 'bad])])
            (cond
              [(equal? end 'bad) #f]
              ;; a last byte before the first makes the header invalid, not
              ;; unsatisfiable
              [(and (not (equal? (list-ref bounds 1) "")) (< end start)) #f]
              [(>= start size) 'unsatisfiable]
              [else (cons start (- (+ (min end (- size 1)) 1) start))]))]))]))

;; Whether an If-Range condition lets a range be sent: it names this version
;; of the file by its entity tag, or by its exact modification date when that
;; is at least a second old, since a file changed twice within one second has
;; the same date both times
(define (range-allowed? sent etag last-modified modified)
  (define condition (request-header sent "If-Range"))
  (or (not condition)
      (equal? (trim condition) etag)
      (and (equal? (trim condition) last-modified) (< modified (- (current-second) 1)))))

;; Opens the file at `path`, found by `resolve`, or gives #f. Its links are
;; followed again once it is open, so a directory swapped for a link while it
;; was being opened is caught, unless it is swapped back in between.
(define (open-checked resolve path)
  (define port (with-handler (lambda (err) #f) (open-input-file path)))
  (cond
    [(not port) #f]
    [(equal? (resolve path) path) port]
    [else
     (close-input-port port)
     #f]))

;; Serves the file at `path`, found by `resolve`. Everything sent about it
;; comes from the file once it is open, so a file replaced while it is served
;; is either sent whole as the old version or as the new one.
(define (serve-path sent resolve path types cache-control missing)
  (define port (open-checked resolve path))
  (define metadata (and port (with-handler (lambda (err) #f) (file-metadata port))))
  (cond
    [(and metadata (fs-metadata-is-file? metadata))
     (serve-file sent path port metadata types cache-control)]
    [else
     (when port
       (close-input-port port))
     (missing sent)]))

(define (serve-file sent path port metadata types cache-control)
  (define size (fs-metadata-len metadata))
  (define since-epoch (modified-since-epoch metadata))
  ;; a date in the future is sent as now, which is as late as it can be true
  (define modified
    (min (if since-epoch
             (duration->seconds since-epoch)
             0)
         (current-second)))
  ;; nanoseconds, so two changes within one second get different tags
  (define etag
    (string-append "\""
                   (number->string size 16)
                   "-"
                   (number->string (if since-epoch
                                       (duration->nanos since-epoch)
                                       0)
                                   16)
                   "\""))
  (define last-modified (http-date modified))
  (define cache (if (procedure? cache-control)
                    (cache-control path)
                    cache-control))
  ;; what a 304 carries: the entity tag, which makes Last-Modified redundant
  (define validators
    (if cache
        (list (cons "Cache-Control" cache) (cons "ETag" etag))
        (list (cons "ETag" etag))))
  (define headers
    (append (list (cons "Content-Type" (content-type-for path types))
                  ;; browsers sniff html out of other types, which matters
                  ;; for files someone else wrote
                  (cons "X-Content-Type-Options" "nosniff")
                  (cons "Accept-Ranges" "bytes")
                  (cons "Last-Modified" last-modified))
            validators))
  (define range
    (and (equal? (request-method sent) "GET")
         (request-header sent "Range")
         (range-allowed? sent etag last-modified modified)
         (requested-range (request-header sent "Range") size)))
  (define fresh? (not-modified? sent etag modified))
  ;; only the responses with a body read the file
  (when (or fresh? (equal? range 'unsatisfiable))
    (close-input-port port))
  (cond
    [fresh? (make-response 304 #:headers validators)]
    [(equal? range 'unsatisfiable)
     (text-response 416
                    "Range Not Satisfiable\n"
                    (list (cons "Content-Range" (string-append "bytes */" (int->string size)))))]
    [range
     (make-response 206
                    #:headers (cons (cons "Content-Range"
                                          (string-append "bytes "
                                                         (int->string (car range))
                                                         "-"
                                                         (int->string (+ (car range) (cdr range) -1))
                                                         "/"
                                                         (int->string size)))
                                    headers)
                    #:body (file-body port #:start (car range) #:length (cdr range)))]
    [else (make-response 200 #:headers headers #:body (file-body port #:length size))]))

;; Where a request for a directory without its trailing slash is sent. It is
;; built from the checked `parts` rather than the request path, which could
;; start with `//` and so name another host.
(define (with-slash sent parts)
  (define query (url-query (request-url sent)))
  (string-append "/"
                 (string-join (map url-encode parts) "/")
                 "/"
                 (if query
                     (string-append "?" query)
                     "")))

;;@doc
;; A handler that serves the files under the directory `root`, for use with
;; `http-serve`. It answers GET and HEAD.
;;
;; A request path is decoded and looked up under `root`. Parts that could
;; reach outside it (`..`) are refused, and so are links that lead outside it.
;; Files and directories whose names start with a dot are hidden unless
;; `dotfiles` is set.
;;
;; A directory is answered with its `index` file. A request for a directory
;; without the trailing slash is redirected to the path with one, so relative
;; links in the index work.
;;
;; Each file is sent with an `ETag` and a `Last-Modified` date, and requests
;; that already have that version get a 304. A single byte range is answered
;; with a 206, so an interrupted download can pick up where it stopped.
;;
;; Requests it can't answer go to `fallback` when there is one: other methods,
;; and paths with no file. Without one, they get a 405 or a 404.
;;
;; Files are read on the thread serving the connection.
;;
;; (static-files root [#:index index] [#:fallback fallback]
;;               [#:cache-control cache-control] [#:dotfiles dotfiles]
;;               [#:content-types types]) -> procedure?
;;
;; * root : string?
;; * index : (or/c string? #f) = "index.html" - the file sent for a directory
;; * fallback : (or/c procedure? #f) = #f - a handler for what isn't a file here
;; * cache-control : (or/c string? procedure? #f) = #f - the `Cache-Control`
;;   value, or a procedure from the file's path to one (or #f for none)
;; * dotfiles : bool? = #f - serve names starting with a dot
;; * types : list? = '() - more (extension . content-type) pairs, checked
;;   before `*content-types*`
;;
;; # Examples
;;
;; ```scheme
;; (define server (http-listen "127.0.0.1:8080" #:read-timeout 30000 #:write-timeout 30000))
;; (http-serve server (static-files "public") #:async #t #:threads 4)
;; ```
(define (static-files root
                      #:index [index "index.html"]
                      #:fallback [fallback #f]
                      #:cache-control [cache-control #f]
                      #:dotfiles [dotfiles #f]
                      #:content-types [types '()])
  (unless (and (string? root) (is-dir? root))
    (error "static-files: the root has to be a directory, got:" root))
  (unless (or (not index) (string? index))
    (error "static-files: index is a file name or #false, got:" index))
  (unless (or (not fallback) (procedure? fallback))
    (error "static-files: fallback is a handler or #false, got:" fallback))
  (define real-root (canonicalize-path root))
  (define resolve (path-resolver real-root dotfiles))
  (define (missing sent)
    (if fallback
        (fallback sent)
        (text-response 404 "Not Found\n")))
  (lambda (sent)
    (define method (request-method sent))
    (cond
      [(not (or (equal? method "GET") (equal? method "HEAD")))
       (if fallback
           (fallback sent)
           (text-response 405 "Method Not Allowed\n" (list (cons "Allow" "GET, HEAD"))))]
      [else
       (let* ([raw (url-path (request-url sent))]
              [parts (path-parts raw dotfiles)]
              [found (and parts
                          (resolve (if (null? parts)
                                       real-root
                                       (string-append real-root "/" (string-join parts "/")))))]
              [metadata (and found (metadata-of found))])
         (cond
           [(not metadata) (missing sent)]
           ;; A slash after its name asks for a directory
           [(fs-metadata-is-file? metadata)
            (if (ends-with? raw "/")
                (missing sent)
                (serve-path sent resolve found types cache-control missing))]
           [(not (fs-metadata-is-dir? metadata)) (missing sent)]
           [(not (ends-with? raw "/"))
            (make-response 301 #:headers (list (cons "Location" (with-slash sent parts))))]
           [else
            ;; Opening anything but a file can wait forever
            (let* ([page (and index (resolve (string-append found "/" index)))]
                   [page-metadata (and page (metadata-of page))])
              (if (and page-metadata (fs-metadata-is-file? page-metadata))
                  (serve-path sent resolve page types cache-control missing)
                  (missing sent)))]))])))
