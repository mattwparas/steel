(provide #%suspend
         #%current-winders
         #%current-parameterization
         #%enter-dynamic-state!)

;; Switching between threads of Steel code on one OS thread, for
;; `steel/fibers` and `steel/coroutines`.
;;
;; Code that is put aside and carried on with later is a continuation. The
;; switch takes it with the raw `#%prim.call/cc`, not `call/cc`: a switch is
;; not leaving the code's `dynamic-wind`s, and it doesn't change its
;; `parameterize` bindings. Each side of a switch keeps its own of both, which
;; is what these save and put back.

;; Stops the code calling it. `leave` is called with the continuation that
;; carries this code on. It keeps the continuation somewhere and jumps to
;; other code. `#%suspend` returns once the continuation is called, with
;; what it was called with, and with this code's `dynamic-wind`s and
;; `parameterize` bindings as they were.
;;
;; `leave` can also return, to mark a place to jump back to: `#%suspend`
;; then returns what it returned, and again each time the continuation is
;; called.
(define (#%suspend leave)
  (let* ([winders (get-tls #%winders)]
         [parameterization (get-tls #%parameterization)]
         [value (#%prim.call/cc leave)])
    (set-tls! #%winders winders)
    (set-tls! #%parameterization parameterization)
    value))

;; The `dynamic-wind`s the code calling it is inside
(define (#%current-winders)
  (get-tls #%winders))

;; The `parameterize` bindings of the code calling it
(define (#%current-parameterization)
  (get-tls #%parameterization))

;; Makes what runs next run inside `winders` and with `parameterization`,
;; without running any `dynamic-wind` entry or exit. For starting code that
;; was not running before, and for the code a continuation jumped back to
;; without `#%suspend`.
(define (#%enter-dynamic-state! winders parameterization)
  (set-tls! #%winders winders)
  (set-tls! #%parameterization parameterization))
