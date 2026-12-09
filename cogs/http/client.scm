;; The client, reaching hosts over tcp unless told otherwise. All of it but
;; `tcp-connector` is in `client-core.scm`, which loads without `steel/tcp`.
(require "client-core.scm")
(require "tcp.scm")

(provide *http-version*
         *user-agent*
         *max-header-lines*
         *max-line-length*
         request?
         request-method
         request-url
         request-headers
         request-body
         request-version
         request-keep-alive?
         request-target
         request-header
         request-header*
         make-request
         response?
         response-version
         response-status
         response-reason
         response-headers
         response-body
         response-ok?
         response-text
         response-header
         response-header*
         response-keep-alive?
         make-response
         reason-phrase
         transport?
         transport-reader
         transport-writer
         transport-wait
         make-transport
         current-read-waiter
         tcp-connector
         set-default-http-connector!
         current-http-connector
         connection?
         connection-transport
         connection-origin
         http-connect
         http-close!
         call-with-http-connection
         http-write-request!
         http-read-response
         http-exchange
         http-send
         http-get
         http-head
         http-post
         http-put
         http-patch
         http-delete
         http-options)

(set-default-http-connector! tcp-connector)
