;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2014-2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Artanis is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License and GNU
;;  Lesser General Public License published by the Free Software
;;  Foundation, either version 3 of the License, or (at your option)
;;  any later version.

;;  Artanis is distributed in the hope that it will be useful,
;;  but WITHOUT ANY WARRANTY; without even the implied warranty of
;;  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;  GNU General Public License and GNU Lesser General Public License
;;  for more details.

;;  You should have received a copy of the GNU General Public License
;;  and GNU Lesser General Public License along with this program.
;;  If not, see <http://www.gnu.org/licenses/>.

(define-module (artanis page)
  #:use-module (artanis utils)
  #:use-module (artanis exception)
  #:use-module (artanis logger)
  #:use-module (artanis env)
  #:use-module (artanis config)
  #:use-module (artanis cookie)
  #:use-module (artanis lpc)
  #:use-module (artanis tpl)
  #:use-module (artanis tpl sxml)
  #:use-module (artanis db)
  #:use-module (artanis route)
  #:use-module ((artanis rate-limit) #:select (rc-rate-limited))
  #:use-module (artanis websocket)
  #:use-module (artanis server server-context)
  #:use-module (artanis security nss)
  #:use-module (srfi srfi-19)
  #:use-module (srfi srfi-13)
  #:use-module (web uri)
  #:use-module (web http)
  #:use-module (ice-9 match)
  #:use-module (ice-9 iconv)
  #:use-module (ice-9 futures)
  #:use-module ((rnrs) #:select (bytevector-length bytevector?))
  #:use-module ((web request) #:select (request-version))
  #:export (response-emit
            response-emit-stream
            response-emit-sse
            sse-event
            throw-auth-needed
            tpl->html
            redirect-to
            tpl->response
            reject-method
            server-handler
            init-hook
            emit-response-with-file
            static-page-emitter))

(define (rc-conn-recycle rc body)
  (and=> (rc-conn rc) DB-close))

(define (rc-lpc-recycle rc body)
  (and=> (rc-lpc rc) lpc-instance-recycle))

;; Give back what the request holds when the handler threw, so the
;; before-response hooks didn't run. The fields are cleared first, so nothing
;; is released twice even if a hook runs later. It must not throw itself: it
;; runs while another exception is on its way, which must not be masked.
(define (release-rc-resources! rc)
  (let ((conn (rc-conn rc)))
    (when conn
      (rc-conn! rc #f)
      (catch #t
        (lambda () (DB-close conn))
        (lambda args
          (format (current-error-port)
                  "[release-rc-resources!] failed to recycle the DB connection: ~a~%"
                  args)))))
  (let ((lpc (rc-lpc rc)))
    (when lpc
      (rc-lpc! rc #f)
      (catch #t
        (lambda () (lpc-instance-recycle lpc))
        (lambda args
          (format (current-error-port)
                  "[release-rc-resources!] failed to recycle the LPC instance: ~a~%"
                  args))))))

(define (print-request-info rq body)
  (let ((path (request-path rq))
        (method (request-method rq))
        (port (request-port rq)))
    (format (artanis-current-output) "[Client] ~a ~a ~a~%" method path port)))

(define (run-after-request-hooks rq body)
  (run-hook *after-request-hook* rq body))

(define (run-before-response-hooks rc body)
  (run-hook *before-response-hook* rc body))

(define (init-after-request-hook)
  (run-after-request! print-request-info))

(define (init-before-response-hook)
  (run-before-response! rc-conn-recycle)
  (run-before-response! rc-lpc-recycle))

(define (init-startup-hook)
  #t)

;; NOTE: If you want to add hook during initialization time, put them here.
(define (init-hook)
  (init-startup-hook)
  (init-after-request-hook)
  (init-before-response-hook))

;; CORS. server.origins is a whitelist of the browser origins allowed to call
;; us cross-origin (e.g. the sandboxed iframe / front-end dev server during
;; integration testing). A special entry "localhost" trusts any localhost /
;; 127.0.0.1 / [::1] origin regardless of port. Untrusted or absent-Origin
;; requests get no CORS headers, so the browser enforces same-origin policy
;; as usual. Credentials are allowed (the login session cookie), so the
;; origin is echoed back verbatim -- never "*", which a credentialed
;; response forbids.
(define (localhost-origin? origin)
  (let ((u (string->uri origin)))
    (and u
         (let ((host (uri-host u)))
           (and host
                (member host '("localhost" "127.0.0.1" "::1")))))))

(define (cors-origin req)
  (let ((origin (assq-ref (request-headers req) 'origin)))
    (and (string? origin)
         (let ((origins (get-conf '(server origins))))
           (and (or (member origin origins)
                    (and (member "localhost" origins)
                         (localhost-origin? origin)))
                origin)))))

(define (cors-headers req)
  (let ((origin (cors-origin req)))
    (if origin
        `((access-control-allow-origin . ,origin)
          (access-control-allow-credentials . "true"))
        '())))

;; A body-stream has no length: HTTP/1.1 sends it chunked, HTTP/1.0 ends it by
;; closing the connection (RFC 9112 6.3). nginx mustn't buffer it.
(define (body-framing-headers body req)
  (cond
   ((body-stream? body)
    `(,@(if (equal? (request-version req) '(1 . 1))
            '((transfer-encoding (chunked)))
            '((connection close)))
      ,@(if (get-conf '(server nginx))
            '((x-accel-buffering . "no"))
            '())))
   (else (list (gen-content-length body)))))

;; cache?: #f when handler isn't the one of the rule, e.g. for a request which
;; #:with-auth has refused: the cache would send the page itself.
(define* (handler-render handler rc #:key (cache? #t))
  (define (->bytevector body)
    (cond
     ((bytevector? body) body)
     ((string? body) (string->bytevector body (get-conf '(server charset))))
     ((not body) #vu8())
     (else body))) ; just let it be checked by http-write
  (define* (return-response body #:key (pre-headers (prepare-headers '()))
                            (status 200)
                            (mtime (generate-modify-time (current-time)))
                            (request-status 'ok))
    (run-before-response-hooks rc body)
    (let* ((reformed-body (->bytevector body))
           (headers `((server . ,(get-conf '(server info)))
                      (last-modified . ,mtime)
                      ,@(body-framing-headers reformed-body (rc-req rc))
                      ,@(cors-headers (rc-req rc))
                      ,@pre-headers
                      ,@(generate-cookies (rc-set-cookie rc))))
           (response (build-response #:code status #:headers headers)))
      (let ((type (assq-ref pre-headers 'content-type)))
        (and type (artanis-log 'client status (car type) #:request (rc-req rc))))
      ;; NOTE: For inner-server, sanitize-response will handle 'HEAD method
      ;;       though rc-method is 'GET when request-method is 'HEAD,
      ;;       sanitize-response only checks method from request.
      (if (is-guile-compatible-server-core? (get-conf '(server engine)))
          (values response reformed-body)
          (values response reformed-body
                  ;; NOTE: return the status while handling the request.
                  request-status))))
  (call-with-values
      (lambda ()
        ;; NOTE: The before-response hooks give back what the handler took
        ;;       for this request (the DB connection, the LPC instance), but
        ;;       they only run in return-response. When the handler throws (a
        ;;       404 or 403 it raises itself, or a bug), return-response is
        ;;       never reached, so release them here before the exception goes
        ;;       on to render the error page. Otherwise every such request
        ;;       leaks a connection, and with db.pool = fixed the pool runs dry
        ;;       and every later request waits forever.
        ;;       The handler doesn't unwind: the exception is raised again
        ;;       unchanged, so the error page and the backtrace are as before.
        ;;       And it's not dynamic-wind, which would release them each time
        ;;       the task is suspended (waiting for a runner, a DB connection).
        (with-exception-handler
         (lambda (e)
           (release-rc-resources! rc)
           (raise-exception e))
         (lambda ()
           (cond
            ((and cache? (has-cache-handler? (get-rule-uid rc)))
             => (lambda (cache)
                  (call-with-values
                      (lambda ()
                        (if (thunk? handler)
                            (handler)
                            (handler rc)))
                    (lambda* (body #:key pre-headers status mtime request-status)
                      ;; NOTE: A redirection or an error of the handler isn't
                      ;;       the page.
                      (if (and status (not (= status 200)))
                          (values body #:pre-headers pre-headers #:status status
                                  #:mtime mtime #:request-status request-status)
                          (cache rc body #:pre-headers pre-headers #:status status
                                 #:mtime mtime #:request-status request-status))))))
            (else
             (if (thunk? handler)
                 (handler)
                 (handler rc)))))))
    return-response))

(define (generate-http-options req)
  (define (http-options->methods digest)
    (let ((ml (hash-ref *http-options-table* digest)))
      (cond
       ((not ml)
        (get-conf '(server allowedmethods)))
       (else ml))))
  (let* ((path (request-path req))
         (digest (string->sha-1 path))
         (methods (http-options->methods digest))
         (cors (cors-origin req))
         (response (build-response
                    #:code 200
                    #:headers `((server . ,(get-conf '(server info)))
                                (allow ,@methods)
                                (content-length . 0)
                                ,@(if cors
                                      `((access-control-allow-origin . ,cors)
                                        (access-control-allow-credentials . "true")
                                        (access-control-allow-methods
                                         . ,(string-join
                                             (map symbol->string
                                                  (append methods '(OPTIONS)))
                                             ", "))
                                        (access-control-allow-headers
                                         . ,(or (assq-ref (request-headers req)
                                                          'access-control-request-headers)
                                                "Content-Type")))
                                      '())
                                ,@(prepare-headers '())))))
    (if (is-guile-compatible-server-core? (get-conf '(server engine)))
        (values response #vu8())
        (values response #vu8() 'ok))))

(define (work-with-request request body)
  ;;(DEBUG "work with request~%")
  (catch 'artanis-err
    (lambda ()
      (cond
       ((eq? 'OPTIONS (request-method request))
        (generate-http-options request))
       (else
        (let* ((rc (new-route-context request body))
               (handler (rc-handler rc))
               (with-auth (rc-oht-ref rc #:with-auth)))
          (cond
           ((and handler (rc-rate-limited rc))
            => (lambda (seconds)
                 (render-sys-page 'client 429 (rc-req rc)
                                  #:headers `((retry-after . ,seconds)))))
           (handler
            (if with-auth
                (with-auth
                 rc
                 (lambda (failed-rule)
                   (match failed-rule
                     ((? string? failed-rule)
                      (handler-render
                       (lambda ()
                         (redirect-to rc failed-rule))
                       rc
                       #:cache? #f))
                     ('status
                      (render-sys-page 'client 401 (rc-req rc)))
                     ((? procedure? generator)
                      (handler-render generator rc #:cache? #f))
                     (else
                      (throw 'artanis-err 500 work-with-request
                             "BUG: Wrong failed-rule ~a"
                             failed-rule))))
                 (lambda () (handler-render handler rc)))
                (handler-render handler rc)))
           (else
            (render-sys-page 'client 404 (rc-req rc))))))))
    (make-unstop-exception-handler (exception-from-client request))))

(define (response-emit-error status)
  (response-emit "" #:status status))

;; NOTE: last-modfied in #:headers will be ignored, it should be in #:mtime
(define* (response-emit body #:key (status 200)
                        (headers '())
                        (mtime (current-time))
                        (request-status 'ok))
  (DEBUG "Response emit headers: ~a~%" headers)
  (values body #:pre-headers (prepare-headers headers) #:status status
          #:mtime (generate-modify-time mtime)
          #:request-status request-status))

;; Send the body piece by piece as it's produced, e.g. the output of an LLM.
;; producer is called with send after the status and the headers have been
;; written: (send x) writes x, a string or a bytevector, to the client at
;; once. The response ends when producer returns.
;; send waits while the client doesn't read (backpressure), and throws if the
;; client has gone.
;; on-close is a thunk called once when the stream ends, however it ends:
;; producer returns or throws, the client has gone, server.writetimeout. It's
;; where to release what producer holds, e.g. the upstream connection.
;; NOTE: Don't release them with dynamic-wind in producer: each wait of the
;;       task (call-with-runner, a slow client) leaves the dynamic extent and
;;       runs its after thunk. And when the connection is dropped while the
;;       task waits, nothing in producer runs anymore.
;; NOTE: on-close is called in the server core, maybe out of the task, so it
;;       mustn't block nor wait (no call-with-runner), e.g. close a port.
;; NOTE: The status and the headers have been sent when producer runs, so an
;;       error in producer can't be an error page: the connection is closed
;;       before the end of the body, the client sees an incomplete response.
;; NOTE: Only for the Ragnarok server engine.
(define* (response-emit-stream producer #:key (status 200) (headers '())
                               (mtime (current-time)) (on-close #f))
  (response-emit (make-body-stream producer on-close)
                 #:status status #:headers headers #:mtime mtime))

;; Server-Sent Events (text/event-stream), see response-emit-stream. send
;; writes events made by sse-event, or comments starting with ":".
(define* (response-emit-sse producer #:key (status 200) (headers '())
                            (on-close #f))
  (response-emit-stream
   producer
   #:on-close on-close
   #:status status
   #:headers `((content-type . (text/event-stream))
               (cache-control . (no-cache))
               ,@headers)))

;; CRLF and CR are line breaks as well as LF in an event stream.
(define (normalize-newlines str)
  (let ((len (string-length str)))
    (call-with-output-string
      (lambda (port)
        (let lp ((i 0))
          (when (< i len)
            (let ((c (string-ref str i)))
              (cond
               ((not (char=? c #\return)) (write-char c port) (lp (1+ i)))
               ((and (< (1+ i) len) (char=? #\newline (string-ref str (1+ i))))
                (write-char #\newline port)
                (lp (+ i 2)))
               (else (write-char #\newline port) (lp (1+ i)))))))))))

;; An event of Server-Sent Events, see the HTML Standard 9.2.
;; data may have several lines.
(define* (sse-event data #:key (event #f) (id #f) (retry #f))
  (define (field name value)
    (when (string-any (lambda (c) (memv c '(#\newline #\return))) value)
      (throw 'artanis-err 500 sse-event
             "The ~a of an event can't have a line break: ~s" name value))
    (string-append name ": " value "\n"))
  (string-append
   (if event (field "event" event) "")
   (if id (field "id" id) "")
   (if retry (field "retry" (number->string retry)) "")
   (string-concatenate
    (map (lambda (line) (string-append "data: " line "\n"))
         (string-split (normalize-newlines data) #\newline)))
   "\n"))

(define (throw-auth-needed)
  (response-emit
   ""
   #:status 401
   #:headers '((WWW-Authenticate . "Basic realm=\"Secure Area\""))))

(define (server-handler request request-body . _)
  ;; ENHANCE: could put some stat hook here
  (run-after-request-hooks request request-body)
  (work-with-request request request-body))

(define-syntax-rule (tpl->response sxml/file ...)
  (let ((html (tpl->html sxml/file ...)))
    (if html
        (response-emit html)
        (response-emit "" #:status 404))))

(define* (tpl->html sxml/file #:optional (env (current-module)) (escape? #f))
  (cond
   ((string? sxml/file) ; it's tpl filename
    (tpl-render-from-file sxml/file env))
   ((list? sxml/file) ; it's sxml tpl
    (call-with-output-string (lambda (port) (sxml->xml sxml/file port escape?))))
   (else #f))) ; wrong param causes 404

;; Use `URL scheme' in case users need to redirect to HTTPS or others.
(define* (redirect-to rc path #:key (status 302) (type '(text/html))
                      (headers '()))
  (define-syntax-rule (->real-path p)
    (format #f "~a/~a" (current-myhost) (string-trim path #\/)))
  ;; NOTE: We have to use absolute URL for redirecting, although relative URL is also
  ;;       supported RFC7231: https://tools.ietf.org/html/rfc7231#section-7.1.2
  ;;       If we use relative URL, then it works fine locally, or publicly without
  ;;       any CDN.
  ;;       However, when you deploy with a CDN, the redirecting will be problematic
  ;;       unless you add redirecting rules in CDN configuration. This is not cool.
  ;;       No mention adding rules usually cost much money.
  ;;       Besides, there're lot of issues if you use relative URL.
  ;;       So let's make it easier, GNU Artanis will always redirect to absolute
  ;;       URL for you.
  (response-emit
   ""
   #:status status
   #:headers `((location . ,(cond
                             ((string? path) (string->uri (->real-path path)))
                             ((uri? path) path)
                             (else (throw 'artanis-err 500 redirect-to
                                          "Invalid path ~a, should be string or uri" path))))
               (content-type . ,type)
               ,@headers)))

(define (reject-method method)
  (throw 'artanis-err 405 reject-method "Method is not allowed" method))

;; proc must return the content-in-bytevector
(define (generate-response-with-file filename file-sender)
  (let* ((st (stat filename))
         ;; NOTE: we use ctime for last-modified time
         (mtime (make-time time-utc (stat:ctime st) (stat:ctimensec st)))
         (mime (guess-mime filename)))
    (values mtime 200 file-sender mime)))

;; emit static file with no cache(ETag)
(define* (emit-response-with-file filename out #:optional (headers '()))
  (define (send-with-artanis)
    (when (not (file-exists? filename))
      (throw 'artanis-err 404 emit-response-with-file
             "Static file `~a' doesn't exist!" filename))
    (call-with-values
        (lambda ()
          (cond
           ((or (not (get-conf '(server sendfile)))
                (is-guile-compatible-server-core? (get-conf '(server engine))))
            (generate-response-with-file
             filename
             ;; FIXME: For now, guile compatable server-core doesn't provide good method to
             ;;        support sendfile, so we read then send it. This is OK for small files,
             ;;        but bad for larger files.
             (cond
              ((get-conf '(server mmapped))
               (let ((bv (file->bytevector filename)))
                 (register-mmapped-file! (port->fdes out) bv)
                 (DEBUG "Register mmaped file for ~a~%" (port->fdes out))
                 bv))
              (else
               (bv-cat filename #f)))))
           (else
            (let* ((in (open-input-file filename))
                   (size (stat:size (stat filename))))
              (generate-response-with-file
               filename
               (make-file-sender
              size
              (lambda ()
                (catch #t
                  (lambda ()
                    ;; NOTE: In Linux, non-blocking for regular file (not a socket) is
                    ;;       basically unsupported!!! So we have to find a way to make sure
                    ;;       the regular file reading is non-blocking, or the whole Ragnarok
                    ;;       will be blocked.
                    ;; TODO: use splice to make a real non-blocking version.
                    ;; TODO: support trunked length requesting for continously downloading.
                    (sendfile out in size)
                    (force-output out)
                    ;;(DEBUG "File `~a' sent over!" filename)
                    (close in))
                  (lambda e
                    (close in)
                    (apply throw e))))))))))
      (lambda (mtime status body mime)
        (cond
         ((= status 200)
          (response-emit body #:status status
                         #:headers `((content-type . ,(list mime))
                                     ,@headers)
                         #:mtime mtime
                         #:request-status 'downloading))
         (else (response-emit body #:status status))))))

  ;; The name of the file for Nginx, its location /internal/ is the directory
  ;; pub: for a file below pub it's the path from there, otherwise the last
  ;; part of the name. Nginx decodes it, and takes what comes after "?" as a
  ;; query string, so it must be encoded.
  (define (name-for-nginx)
    (let ((pub (static-filename "")))
      (encode-and-join-uri-path
       (if (string-prefix? pub filename)
           (filter (lambda (step) (not (string-null? step)))
                   (string-split (substring filename (string-length pub)) #\/))
           (list (basename filename))))))

  (define (send-with-nginx)
    ;; NOTE: We let nginx to check the file existence.
    (response-emit
     ""
     #:status 200
     #:headers `((x-accel-redirect . ,(format #f "/~a/~a"
                                              (or (getenv "NGINX_INTERNAL_DIR")
                                                  "internal")
                                              (name-for-nginx)))
                 ;; Nginx keeps the type that we give.
                 (content-type . ,(list (guess-mime filename)))
                 ,@headers)))

  ;; Start from here
  (if (get-conf '(server nginx))
      (send-with-nginx)
      (send-with-artanis)))

;; When you don't want to use cache, use static-page-emitter.
(define* (static-page-emitter rc #:key (dir #f))
  (let ((path (decode-static-path (rc-path rc))))
    (when (not path)
      (throw 'artanis-err 404 static-page-emitter
             "Invalid path of a static file ~s" (rc-path rc)))
    (emit-response-with-file (if dir
                                 (format #f "~a/~a" dir path)
                                 (static-filename path))
                             (request-port (rc-req rc)))))
