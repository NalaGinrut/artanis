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

;; -----------------------------------------------------------------------
;; This module implemented option-handler-table which is used to deal with
;; flexible rule options.

(define-module (artanis oht)
  #:use-module (artanis utils)
  #:use-module (artanis config)
  #:use-module (artanis env)
  #:use-module (artanis ssql)
  #:use-module (artanis fprm)
  #:use-module (artanis sql-mapping)
  #:use-module (artanis db)
  #:use-module (artanis cookie)
  #:use-module (artanis session)
  #:use-module (artanis cache)
  #:use-module (artanis route)
  #:use-module (artanis env)
  #:use-module (artanis mime)
  #:use-module (artanis upload)
  #:use-module (artanis websocket)
  #:use-module (artanis third-party json)
  #:use-module (artanis third-party csv)
  #:use-module (artanis server scheduler)
  #:use-module (artanis security nss)
  #:use-module (artanis security passwd)
  #:use-module (artanis irregex)
  #:use-module (artanis lpc)
  #:use-module (artanis i18n)
  #:use-module (artanis rate-limit)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-26)
  #:use-module (srfi srfi-11) ; for let-values
  #:use-module (web uri)
  #:use-module (web request)
  #:export (define-handler

             get
             post
             put
             patch
             page-options
             page-delete

             plugin-enable!
             :sql-mapping
             :str
             :conn
             :raw-sql
             :cookies
             :cache
             :cookies-set!
             :cookies-ref
             :cookies-update!
             :cookies-remove!
             :cookies-setattr!
             :cookies-check
             :cookies-value
             :mime
             :auth
             :session
             :from-post
             :lpc
             :i18n))

(define (http-options-add! method rule)
  (let* ((digest (string->sha-1 rule))
         (ml (hash-ref *http-options-table* digest '(OPTIONS HEAD))))
    (when (not (memq method ml))
      (hash-set! *http-options-table* digest (cons method ml)))))

;; static?: it's the rule for the files in pub, see find-rule-key.
(define* (define-handler method raw-rule opts-and-handler #:key (static? #f))
  (let* ((rule (string-trim-right raw-rule #\/))
         (keys (rule->keys rule))
         (path-regexp (compile-rule rule))
         (opts (oah->opts opts-and-handler))
         (handler (oah->handler opts-and-handler)))
    (http-options-add! method rule)
    (add-rule! method rule path-regexp static?)
    (hash-set! *handlers-table*
               (cons method path-regexp)
               (make-handler-context handler keys (generate-rule-uid raw-rule)
                                     (new-oht opts #:rule rule #:keys keys)))))

(define (get rule . opts-and-handler) (define-handler 'GET rule opts-and-handler))
(define (post rule . opts-and-handler) (define-handler 'POST rule opts-and-handler))
(define (put rule . opts-and-handler) (define-handler 'PUT rule opts-and-handler))
(define (patch rule . opts-and-handler) (define-handler 'PATCH rule opts-and-handler))
(define (page-options rule . opts-and-handler) (define-handler 'OPTIONS rule opts-and-handler))
;; NOTE: delete method is rarely used, and this name will override the list deletion in Scheme.
;;       So my vote is changing its name, feel free to let me know if it's improper.
(define (page-delete rule . opts-and-handler) (define-handler 'DELETE rule opts-and-handler))

;; NOTE: we banned "\" in the path to avoid SQL-injection!!!
(define *rule-regexp* (string->irregex ":[^\\/]+"))
(define *path-keys-regexp* (string->irregex ":([^\\/\\.]+)"))

(define (compile-rule rule)
  (string-append "^"
                 (irregex-replace/all *rule-regexp* rule "([^\\/\\?]+)")
                 "$"))

;; parse rule-string and generate the regexp to parse keys from path-string
(define (rule->keys rule)
  (map (lambda (m) (irregex-match-substring m 1))
       (artanis-list-matches *path-keys-regexp* rule)))

;; NOTE:
;; 1. The situation to throw exception:
;;    a. The keyword is invalid.
;;    b. The rule didn't initialize the oht keyword.
;; 2. Otherwise, we return `values', because we need to support the
;;    hooks, and there'd be a proc to receive multi-args when there's
;;    no such short-cut.
(define-syntax-rule (=> opt rc args ...)
  (let* ((oht (rc-oht rc))
         (h (and oht (hash-ref oht opt))))
    (cond
     (h (h rc args ...))
     (else (throw 'artanis-err 500 'oht-ref
                  "The opt ~a isn't initialized for ~a"
                  opt (rc-path rc))))))

(define-syntax-rule (auth-enabled? rc)
  (or (hash-ref (rc-oht rc) #:auth) (hash-ref (rc-oht rc) #:with-auth)))
;; --------------------------------------------------------------
;; oht handlers

;; for #:str
(define (str-maker fmt rule keys)
  (let ((tpl (make-db-string-template fmt)))
    (lambda (rc . kargs)
      (and tpl (apply tpl `(,@(alist->kblist (rc-bt rc)) ,@kargs))))))

;; returns a queried conn, users have to get result by themselves.
;; for #:conn
(define (conn-maker yes? rule keys)
  (and yes?
       (case-lambda
        ((rc) (DB-open rc))
        ((rc sql)
         (let ((conn (DB-open rc)))
           (DB-query conn sql)
           conn)))))

(define (raw-sql-maker sql rule keys)
  (lambda (rc mode)
    (let ((r (DB-query (DB-open rc) sql)))
      (match mode
        ('all (DB-get-all-rows r))
        ('top (DB-get-top-row r))
        ((? positive? n) (DB-get-n-rows r n))
        (else (throw 'artanis-err 500 raw-sql-maker
                     "Invalid mode `~a'!" mode))))))

;; for #:cache
(define (cache-maker pattern rule keys)
  (define-syntax-rule (try-public rc) (if (auth-enabled? rc) 'private 'public))
  ;; #t, (public maxage) or (private maxage)
  (define (cache-opts rc opts)
    (match opts
      (#t (list (try-public rc)))
      (('public . maxage) (cons (try-public rc) maxage))
      (else opts)))
  (register-cache-handler!
   (generate-rule-uid rule)
   (match pattern
     (('static maxage ...)
      (lambda* (rc body #:key pre-headers status mtime request-status)
        (let ((path (decode-static-path (rc-path rc))))
          (when (not path)
            (throw 'artanis-err 404 cache-maker
                   "Invalid path of a static file ~s" (rc-path rc)))
          (try-to-cache-static-file rc (static-filename path)
                                    (try-public rc) (->maxage maxage)))))
     (((? string? file) maxage ...)
      (lambda* (rc body #:key pre-headers status mtime request-status)
        (try-to-cache-static-file rc file (try-public rc) (->maxage maxage))))
     (('public (? string? file) maxage ...)
      (lambda* (rc body #:key pre-headers status mtime request-status)
        (try-to-cache-static-file rc file (try-public rc) (->maxage maxage))))
     (('private (? string? file) maxage ...)
      (lambda* (rc body #:key pre-headers status mtime request-status)
        (try-to-cache-static-file rc file 'private (->maxage maxage))))
     ((or (? boolean? opts) (? list? opts))
      (lambda* (rc body #:key (pre-headers '()) status mtime request-status)
        (try-to-cache-body rc body #:cache-opts (cache-opts rc opts)
                           #:headers pre-headers)))
     (else (throw 'artanis-err 500 cache-maker
                  "Invalid pattern!" pattern))))
  (lambda (rc . args)
    (format (artanis-current-output)
            "You don't have to call :cache explicitly!")))

;; for #:cookies
;; NOTE: Support cookies customization, which let users define special cookies.
;;       Like crypto cookies.
(define (cookies-maker mode rule keys)
  (define* (cookies-handler names #:optional (maker new-cookie) (cset! cookie-set!)
                            (cref cookie-ref) (setattr cookie-modify))
    ;; NOTE: The handler is made once for the rule, but the cookie objects
    ;;       belong to one request: they hold what is set for its client.
    (define cookies-of-rc (make-weak-key-hash-table))
    (define (get-cookies rc)
      (if (null? names)
          '()
          (or (hashq-ref cookies-of-rc rc)
              (let ((ckl (map (lambda (ck) (cons ck (maker))) names)))
                (hashq-set! cookies-of-rc rc ckl)
                ckl))))
    (define (cget rc ck)
      (or (assoc-ref (get-cookies rc) ck)
          (throw 'artanis-err 500 cookies-maker "Undefined cookie name ~a" ck)))
    ;; It's also called before the response, a cookie is sent only once.
    (define (update rc)
      (let ((old (rc-set-cookie rc)))
        (rc-set-cookie!
         rc
         (append old (filter (lambda (c) (not (memq c old)))
                             (map cdr (get-cookies rc)))))))
    (lambda (rc op)
      (case op
        ((set) (lambda (ck k v) (cset! (cget rc ck) k v)))
        ((ref) (lambda (ck k) (cref (cget rc ck) k)))
        ((setattr) (lambda (ck . kargs) (apply setattr (cget rc ck) kargs)))
        ((check) (cut cookie-has-key? (rc-cookie rc) <>))
        ((value) (cut get-value-from-cookie-name (rc-cookie rc) <>))
        ((update) update)
        (else (throw 'artanis-err 500 cookies-maker
                     "Invalid operation ~a!" op)))))
  (match mode
    (#t (cookies-handler '()))
    (((or 'new 'names) names ...) (cookies-handler names))
    (('custom (names ...) maker setter getter modifier)
     (cookies-handler names maker setter getter modifier))
    (else (throw 'artanis-err 500 cookies-maker
                 "Invalid mode while init! ~a" mode))))

;; for #:mime
(define (mime-maker type rule keys)
  (define headers `((content-type . (,(mime-guess type)))))
  (define-syntax-rule (-> func the-args) (values (apply func the-args) #:pre-headers headers))
  (define gen-mime
    (case type
      ((json jsonp) (lambda (args) (-> ->json-string args)))
      ((xml) (lambda (args) (-> sxml->xml-string args)))
      ((csv) (lambda (args) (-> sxml->csv-string args)))
      ((sxml) (lambda (args) (-> object->string args)))
      (else (throw 'artanis-err 500 mime-maker "Invalid type: ~a!" type))))
  (lambda (rc . args) (gen-mime args)))

;; for #:session
(define (session-maker mode rule keys)
  (define* (%spawn rc #:key (idname "sid") (proc session-spawn)
                   (path "/") domain (expires (get-conf '(cookie expires))) secure (http-only #t))
    (call-with-values
        (lambda () (proc rc #:expires expires))
      (lambda (sid session)
        (let ((cookie (new-cookie #:npv `((,idname . ,sid))
                                  #:path "/" #:domain domain
                                  #:expires expires #:secure secure
                                  #:http-only http-only)))
          (and cookie (rc-set-cookie! rc (list cookie)))
          sid))))
  (define spawn-handler
    (match mode
      ((or #t 'spawn) %spawn)
      (`(spawn ,sid) (cut %spawn <> #:idname sid <...>))
      (`(spawn ,sid ,proc) (cut %spawn <> #:idname sid #:proc proc <...>))
      (else (throw 'artanis-err 500 session-maker "Invalid config mode: ~a" mode))))
  (define (check-it rc idname)
    (let* ((sid (get-sid-from-client-cookie rc idname))
           (session (session-restore (or sid ""))))
      (case session
        ((expired)
         (:cookies-remove! rc idname)
         #f)
        ((not-found) #f)
        (else
         (if (get-conf '(session hijackcheck))
             (and (session-from-correct-client? session rc) session)
             session)))))
  (lambda (rc cmd . args)
    (match cmd
      ('check (check-it rc "sid"))
      (`(check ,sid) (check-it rc sid))
      ('check-and-spawn
       (or (check-it rc "sid") (apply spawn-handler rc args)))
      (`(check-and-spawn ,sid)
       (or (check-it rc sid) (apply spawn-handler rc args)))
      ('spawn (apply spawn-handler rc args))
      ('get (session-restore (get-sid-from-client-cookie rc "sid")))
      (`(get ,sid) (session-restore (get-sid-from-client-cookie rc sid)))
      ('drop
       (session-destroy! (get-sid-from-client-cookie rc "sid"))
       (:cookies-remove! rc "sid"))
      (`(drop ,sid)
       (session-destroy! (get-sid-from-client-cookie rc sid))
       (:cookies-remove! rc sid))
      (else (throw 'artanis-err 500 session-maker "Invalid call cmd: ~a" cmd)))))

;; for #:from-post
(define (from-post-maker mode rule keys)
  (define* (post->qstr-table rc #:optional (safe? #f))
    (if (rc-body rc)
        (generate-kv-from-post-qstr (rc-body rc) #:no-evil? safe?)
        '()))
  (define (default-success-ret size-list filename-list)
    (call-with-output-string
     (lambda (port)
       (for-each (lambda (s f)
                   ;; The name is whatever the client sent.
                   (format port "<p>Upload succeeded! ~a: ~a bytes!</p>"
                           (escape-html f) s))
                 size-list filename-list))))
  (define (default-no-file-ret) "<p>No uploaded files!</p>")
  (define* (store-the-bv rc #:key (uid 33) (gid 33) (path (get-conf '(upload path)))
                         (mode #o664) (path-mode #o775) (sync #f) (simple-ret? #t)
                         (need-mfd? #f)
                         ;; NOTE: One may use these two things for returning
                         ;;       customized result, like JSON or XML.
                         (success-ret default-success-ret)
                         (no-file-ret "No uploaded files!"))
    (match (store-uploaded-files rc #:path path #:sync sync #:simple-ret? simple-ret?
                                 #:mode mode #:uid uid #:gid gid #:path-mode path-mode
                                 #:need-mfd? need-mfd?)
      ('success 'success)
      ((? is-mfds? mfds) mfds)
      (`(success ,slist ,flist) (success-ret slist flist))
      (`(success ,mfds ,slist ,flist) (success-ret mfds slist flist))
      ('none (no-file-ret))
      (else
       (throw 'artanis-err 500 store-the-bv
              "Impossible status! please report bug!"))))
  (define (post-ref plst key) (and=> (assoc-ref plst key) car))
  (define (return-json-mapping j)
    (let ((jt (if (bytevector? j)
                  (json-string->scm (utf8->string j))
                  (throw 'artanis-err 400 return-json-mapping
                         "Invalid body type ~a~%" (detect-type-name j)))))
      (lambda (k)
        (hash-ref jt k))))
  (define (post-handler rc)
    (match mode
      ((or #t 'query-string 'qstr) (post->qstr-table rc))
      ('json (return-json-mapping (rc-body rc)))
      ('qstr-safe (post->qstr-table rc 'safe))
      ((or 'bv 'bytevector) (rc-body rc))
      ;; Get mfds and handle it by yourself
      ;; You may rename the uploaded files, get the key-value from the body
      ;; or anything you want from mfd.
      (('get-mfds-op rest ...)
       (apply get-mfds-op-from-post rc rest))
      ;; upload operation, indeed
      (('store rest ...)
       (handle-upload (lambda () (apply store-the-bv rc rest))))
      (else (throw 'artanis-err 500 post-handler "Invalid mode `~a'!" mode))))
  (define (get-values-from-post pl . keys)
    (apply
     values
     (map
      (lambda (k) (post-ref pl k))
      keys)))
  (lambda (rc . cmd)
    (match cmd
      (`(get ,key) (post-ref (post-handler rc) key))
      ('(get) (post-handler rc))
      (('get-vals keys ...) (apply get-values-from-post (post-handler rc) keys))
      ('(store) (post-handler rc))
      ('(get-mfds-op) (post-handler rc))
      (else (throw 'artanis-err 500 from-post-maker "Invalid cmd `~a'!" cmd)))))

;; for #:websocket
;;
;; The route handler is called once for each connection, with the rc of the
;; handshake, and returns the dispatcher of the connection, see
;; (artanis websocket connection).
;; Options can follow 'raw and '(proto name):
;;   #:overflow reject|close   see ws-send, the default is reject.
;;   #:msgrate n    messages per second a peer may send on a connection, the
;;                  default is websocket.msgrate, 0 means no limit.
;;   #:pingrate n   pings per second a peer may send on a connection, the
;;                  default is websocket.pingrate, 0 means no limit.
;; e.g. #:websocket '(raw #:overflow close #:msgrate 10)
(define (websocket-maker mode rule keys)
  (define regexp (compile-rule rule))
  (define (bad-options opts)
    (throw 'artanis-err 500 websocket-maker
           "Invalid WebSocket options `~a' for `~a'" opts rule))
  ;; The keyword arguments of websocket-rule-add! from the options.
  (define (options opts)
    (let lp ((rest opts) (acc '()))
      (match rest
        (() acc)
        (((and k (or #:overflow #:msgrate #:pingrate)) v . rest)
         (if (memq k acc)
             (bad-options opts)
             (lp rest (append acc (list k v)))))
        (else (bad-options opts)))))
  (define (add! protocol opts)
    (apply websocket-rule-add! rule regexp protocol (options opts)))
  (define (not-implemented what)
    (throw 'artanis-err 500 websocket-maker
           "#:websocket ~a of `~a' isn't implemented yet" what rule))
  (match mode
    ('send-only
     ;; NOTE: It was for sending messages to named-pipes without a handshake.
     ;;       Messages are published to topics from anywhere now, see
     ;;       ws-publish in (artanis websocket topic).
     (not-implemented "'send-only"))
    ((or #t 'raw)
     (add! 'raw '()))
    (('raw . opts)
     (add! 'raw opts))
    (('proto (? symbol? proto) . opts)
     ;; NOTE: The messages are decoded and encoded with the application
     ;;       protocol, see (artanis websocket protocol).
     ;; NOTE: By default, we accept only one protocol for each URL-remapping,
     ;;       if you have several protocols to service, please use different
     ;;       URL-remapping.
     (add! proto opts))
    (('redirect (? string? ip/usk))
     ;; TODO: A tunnel from the WebSocket connection to a service port on the
     ;;       server, e.g. to expose a TCP service on the web.
     ;; NOTE: ip/usk means ip or unix-socket, the pattern should be this:
     ;;       ^ip://(?:[0-9]{1,3}\\.){3}[0-9]{1,3}(:[0-9]{1,5})?$
     ;;       ^unix://[a-zA-Z-_0-9]+\\.socket$
     ;;       The target must come from the server, never from the client,
     ;;       and the route must be authenticated.
     ;; NOTE: Equivalent to transparent proxy.
     (not-implemented "'redirect"))
    (('proxy (? symbol? proto))
     ;; TODO: A proxy with a certain protocol handler. Different from the
     ;;       regular proxy design, the proxy in Artanis doesn't need a listen
     ;;       port, since it's always 80/443. The client visits the related
     ;;       URL to establish a WebSocket channel, then the rest is the same
     ;;       with a regular proxy.
     (not-implemented "'proxy"))
    (else (throw 'artanis-err 500 websocket-maker "Invalid type `~a'!" mode)))
  ;; There's no :websocket command, messages are passed to the dispatcher.
  (lambda (rc) mode))

;; for #:timeout
;; The idle timeout of the connections of this route, in seconds. 0 means no
;; timeout. The default is websocket.timeout.
;; NOTE: Only WebSocket routes use it for now. It's registered by rule, so the
;;       order of #:timeout and #:websocket doesn't matter.
(define (timeout-maker seconds rule keys)
  (when (not (and (integer? seconds) (exact? seconds) (>= seconds 0)))
    (throw 'artanis-err 500 timeout-maker
           "Invalid #:timeout `~a' for `~a', expect a non-negative integer"
           seconds rule))
  (websocket-rule-timeout-set! rule seconds)
  (lambda (rc) seconds))

;; for #:rate-limit
;; (key capacity period): capacity requests per period seconds for each key,
;; a request over it is answered with 429 Too Many Requests and Retry-After.
;; On a WebSocket route, it's the rate of the handshakes. key is:
;;   ip        the IP of the client, see remote-info;
;;   session   the session of the client if it's valid (the route must have
;;             #:session or #:with-auth), otherwise the IP, so a client can't
;;             get a new limit by sending a made-up session id;
;;   (lambda (rc) ...)  returns the key, e.g. the user, #f for the IP.
;;             NOTE: It's called before #:with-auth, a key from the client
;;                   must be checked, otherwise a client may make up keys.
;; e.g. #:rate-limit '(ip 10 1)
;; NOTE: It's checked before #:with-auth, so it's cheap to reject a flood.
;;       But the request has been read, see upload.size.
(define (rate-limit-maker mode rule keys)
  (define (ip-key rc) (cons 'ip (remote-info (rc-req rc))))
  (define (session-key rc)
    (let ((session (rc-oht-ref rc #:session))
          (sid (get-sid-from-client-cookie rc)))
      (if (and session sid (session rc 'check))
          (cons 'sid sid)
          (ip-key rc))))
  (define (custom-key proc)
    (lambda (rc)
      (let ((k (proc rc)))
        (if k (cons 'key k) (ip-key rc)))))
  (match mode
    (((and key (or 'ip 'session (? procedure?)))
      (? (lambda (c) (and (integer? c) (exact? c) (> c 0))) capacity)
      (? (lambda (p) (and (real? p) (> p 0))) period))
     (let ((limiter (make-rate-limiter capacity period))
           (key-of (match key
                     ('ip ip-key)
                     ('session session-key)
                     (proc (custom-key proc)))))
       (lambda (rc)
         (rate-limiter-take! limiter (key-of rc)))))
    (else
     (throw 'artanis-err 500 rate-limit-maker
            "Invalid #:rate-limit `~a' for `~a', expect (key capacity period)"
            mode rule))))

;; for #:lpc
;; Local Persistent Cache
(define (lpc-maker mode rule keys)
  (define (gen-lpc-handler rc cmd)
    (let ((lpc (rc-lpc rc)))
      (match cmd
        (`(set ,key ,val) (lpc-set! lpc key val))
        (((or 'ref 'get) key) (lpc-ref lpc key))
        ('(impl) (lpc-impl lpc))
        (else (throw 'artanis-err 500 gen-lpc-handler "Invalid cmd `~a'!" cmd)))))
  (when (not (get-conf '(db lpc)))
    (throw 'artanis-err 500 lpc-maker
           "LPC is not enabled! Please set `(db lpc)' in your config file."))
  (match mode
    (#t
     (lambda (rc . cmd)
       (when (not (rc-lpc rc))
         (let ((lpc (or (get-lpc-instance!) ((new-lpc)))))
           (rc-lpc! rc lpc)))
       (gen-lpc-handler rc cmd)))
    (('backend backend . args)
     (lambda (rc . cmd)
       (when (not (rc-lpc rc))
         (let ((lpc (or (get-lpc-instance!)
                        (apply (new-lpc #:backend backend) args))))
           (rc-lpc! rc lpc)))
       (gen-lpc-handler rc cmd)))
    (else (throw 'artanis-err 500 lpc-maker "Invalid pattern `~a'!" mode))))

;; for #:with-auth
;; NOTE: There's no :with-auth since it'll be triggerd by Artanis
;;       automatically.
(define (with-auth-maker mode rule keys)
  (define (auth-action rc thunk failed-handler failed-url)
    (if ((rc-oht-ref rc #:session) rc 'check)
        (thunk)
        (failed-handler failed-url)))
  (lambda (rc failed-handler thunk)
    (parameterize ((current-rc rc))
      (match mode
        (#t
         (auth-action rc thunk failed-handler "/login"))
        ((? string? failed-url)
         (auth-action rc thunk failed-handler failed-url))
        ('status
         (auth-action rc thunk failed-handler 'status))
        ((? procedure? generator)
         (auth-action rc thunk failed-handler generator))
        (`(token ,name ,checker)
         (let ((token (get-header rc name)))
           (if (checker token)
               (thunk)
               (failed-handler 'status))))
        (('custom checker custom-failed-handler custom-failed-method)
         (if (checker rc)
             (thunk)
             (failed-handler
              (lambda ()
                (custom-failed-handler custom-failed-method)))))
        (else (throw 'artanis-err 500 with-auth-maker
                     "Invalid mode `~a'" mode))))))

(define (auth-maker val rule keys)
  ;; NOTE: DB-open keeps the connection in rc, it goes back into the pool when
  ;;       the request is over.
  (define (->passwd rc passwd-field sql params)
    (let ((ret (DB-get-top-row (DB-query (DB-open rc) sql #:params params))))
      (and ret (assoc-ref ret passwd-field))))
  (define (post-ref post-data key)
    (let ((ret (assoc-ref (or post-data '()) key)))
      (if ret
          (car ret)
          "")))
  ;; "user:passwd" in base64 -> (user . passwd), #f if it's something else.
  ;; NOTE: The password may have ":" in it, the user can't (RFC 7617).
  (define (->credentials str)
    (let* ((text (false-if-exception (nss:base64-decode str)))
           (i (and (string? text) (string-index text #\:))))
      (and i (cons (substring text 0 i) (substring text (1+ i))))))
  (define (basic-checker rc p sql passwd-field)
    (let ((pw-encoded-hash (->passwd rc passwd-field sql #f)))
      (and pw-encoded-hash
           (artanis-passwd-verify pw-encoded-hash p))))
  (define (init-post rc)
    (and (rc-body rc)
         (generate-kv-from-post-qstr
          (rc-body rc)
          #:no-evil? (get-conf '(db encodeparams)))))
  (define* (gen-result rc mode sql params post-data
                       #:key (checker #f) (passwd-field "passwd"))
    (define (table-checker)
      (let ((pw-encoded-hash (->passwd rc passwd-field sql params)))
        (cond
         ((not pw-encoded-hash)
          (DEBUG "No such a user, SQL: ~a~%" sql)
          #f)
         (else
          (artanis-passwd-verify pw-encoded-hash
                                 (post-ref post-data passwd-field))))))
    (define (run-checker)
      (and (if checker (checker) (table-checker))
           (and=> (rc-oht-ref rc #:session)
                  (lambda (h) (h rc 'spawn)))))
    (case mode
      ((table) (run-checker))
      ((basic)
       (match (get-header rc 'authorization)
         (`(basic . ,(= ->credentials (u . p)))
          (if checker
              (checker rc u p)
              (basic-checker rc p (sql u) passwd-field)))
         (else #f)))
      (else (throw 'artanis-err 500 auth-maker
                   "Fatal BUG! Invalid mode! Shouldn't be here!" mode))))
  (match val
    (`(table ,table ,username-field ,passwd-field)
     (lambda (rc . kargs)
       (let* ((post-data (init-post rc))
              (username (post-ref post-data username-field))
              (passwd (post-ref post-data passwd-field)))
         (let-values (((sql params) (->sql select `(,passwd-field)
                                           from table
                                           (where
                                            (string->keyword username-field)
                                            username))))
           (gen-result rc 'table sql params post-data
                       #:passwd-field passwd-field)))))
    (`(basic ,checker)
     (lambda (rc)
       (gen-result rc 'basic #f #f #f #:checker checker)))
    (('post username passwd checker)
     (lambda* (rc #:optional (mode #t))
       (when (not (rc-oht-ref rc #:from-post))
         (init-oht! (rc-oht rc) #:from-post mode rule keys))
       (let ((post-handler (rc-oht-ref rc #:from-post)))
         (when (not post-handler)
           (throw 'artanis-err 500 auth-maker
                  "BUG: #:from-post should already be initialized but it seems not!"))
         (let-values (((user pw) (apply post-handler rc
                                        `(get-vals ,username ,passwd))))
           (and (checker user pw)
                (and=> (rc-oht-ref rc #:session)
                       (lambda (h) (h rc 'spawn))))))))
    (else (throw 'artanis-err 500 auth-maker "Wrong pattern ~a" val))))

(define (i18n-maker val rule keys)
  (define-syntax-rule (from-url rc field)
    (parameterize ((current-lang (params rc field)))
      (make-i18n-handler)))
  (define-syntax-rule (from-cookie rc key)
    (let ((lang ((=> #:cookies rc 'value) key)))
      (parameterize ((current-lang lang))
        (make-i18n-handler))))
  (define-syntax-rule (from-header rc)
    (let ((lang (match (get-header rc 'accept-language)
                  (((_ . lang) . rest) lang)
                  (else ""))))
      (parameterize ((current-lang (http-lang-tag->gnu-locale lang)))
        (make-i18n-handler))))
  (lambda (rc)
    (match val
      (('set lang) (parameterize ((current-lang lang))
                     (make-i18n-handler)))
      ((? string? field) (from-url rc field))
      (`(cookie ,name) (from-cookie rc name))
      ('header (from-header rc))
      (else (throw 'artanis-err 500 i18n-maker "Invalid cmd `~a'!" val)))))

;; -------------------------------------------------------------------

;; NOTE: these short-cut-maker should never be exported!
;; ((handler arg rule keys) rc . args)
;; NOTE: If the keyword wasn't specified while defining the url-remap,
;;       the handler should return #f.
;; CONVENTION:
;; 1. When a var is arounded with ${..}, and there's ":" as its prefix,
;;    say, ${:xxx}, it means "to get xxx from rule key".
;; 2. Arounded with ${..}, and there's "@" as its prefix, say, ${@xxx},
;;    it means "to get xxx from body" (POST way).
(oh-define!
 `( ;; a short way for sql-mapping from the bindings in rule
   ;; e.g #:sql-mapping "select * from table where id=${:id}"
   (#:sql-mapping . ,sql-mapping-maker)

   ;; generate a string from the bindings in rule
   ;; e.g (get "/get/:who" #:str "hello ${:who}" ...)
   (#:str . ,str-maker)

   ;; short-cut for authentication
   ;; #:auth accepts these values:
   ;; 1. SQL as string template.
   ;; 2. (table-name username-field passwd-field crypto-proc)
   ;; 3. (table-name crypto-proc), so passwd field will be "passwd" in default.
   ;; e.g (get "/auth"
   ;; (get "/auth" #:auth `(blog "myuser" "mypasswd" ,string->md5)
   ;;     (lambda (rc)
   ;;      (if (:auth rc)
   ;;          (redirect-to rc "/dashboard")
   ;;          (redirect-to rc "/login?auth_failed=true"))))
   ;; or (get "/auth" #:auth `(blog ,string->md5)
   ;;     (lambda (rc)
   ;;      (if (:auth rc)
   ;;          (redirect-to rc "/dashboard")
   ;;          (redirect-to rc "/login?auth_failed=true"))))
   (#:auth . ,auth-maker)

   ;; Auto connection
   ;; request a connection from connection-pool, and close automatically.
   ;; NOTE: if you use #:sql-mapping short-cut, there's already a connect picked
   ;;       from pool, so #:sql-mapping implies #:conn is set to #t.
   ;; TODO: add recycling step after rule handler returning.
   ;; e.g (get "/show-all" #:conn #t
   ;;      (lambda (rc)
   ;;       (:conn rc "select * from articles")))
   (#:conn . ,conn-maker)

   ;; Raw simple sql query
   ;; NOTE: Raw sql is a const string of valid SQL.
   ;; E.g: (get "/sqltest"
   ;;       #:raw-sql "select * from Persons where name='nala'"
   ;;       (lambda (rc)
   ;;        (:raw-sql rc 'all)))
   ;; It's used for a quick query, but you can't modify/specify query on the fly.
   ;; Usage:
   ;;  :raw-sql procedure accepts three modes:
   ;; 1. 'all for getting all results.
   ;; 2. certain number n for getting top n results.
   ;; 3. 'top for getting the top result.
   (#:raw-sql . ,raw-sql-maker)

   ;; Web caching
   ;; The default value is #f.
   ;; This is useful for web caching.
   ;; values:
   ;; * #t: will store the md5 of this page content,
   ;;       and compare it with Etag.
   ;; * #f: won't store md5, and won't do any caching work.
   ;;       Etag would be ignored. If the current rule is for dynamic page,
   ;;       you have to set it to #f.
   ;; * filename: You may use (cache-file rc) to return the static file,
   ;;             it's the same function like emit-response-with-file.
   ;;             The difference is to cache it in memory.
   ;; * Caveats:
   ;; 1. #t will generate the dynamic page and get md5 for it anyway, the
   ;;    only advantage would be saving the bandwidth (return 304).
   ;; 2. Whether to use #:cache is depending on you.
   ;; NOTE: this option will be disabled automatically for some reasons:
   ;; 1. when #:auth was used in the same rule.
   ;; 2. when there's any HTTP header to stop the caching.
   (#:cache . ,cache-maker)

   ;; short-cut to set cookies
   ;; NOTE: you don't have to use :cookies-update! to sync cookies in rc,
   ;;       there's a hook for that before response.
   ;; e.g (get "/" #:cookies '(ca cb)
   ;;      (lambda (rc)
   ;;       (:cookies-set! rc 'ca "sid" "1231231")
   ;;       "ok"))
   (#:cookies . ,cookies-maker)

   ;; Convert to certain MIME type
   ;; There're three types: json/csv/xml/sxml
   ;; NOTE: Only used at the end of the handler (to replace response-emit)
   ;; e.g (get "/json" #:mime 'json
   ;;       (lambda (rc)
   ;;         (let ((j '(("name" "nala") ("age" "15"))))
   ;;           (:mime j))))
   ;; e.g (get "/csv" #:mime 'csv
   ;;       (lambda (rc)
   ;;         (:mime '((a 1) (b 2)))))
   ;; ==> "a,1\nb,2\n"
   ;; e.g (get "/xml" #:mime 'xml
   ;;       (lambda (rc)
   ;;         (:mime '((a 1) (b 2)))))
   ;; ==> "<a>1</a><b>2</b>"
   ;; e.g (get "/sxml" #:mime 'sxml
   ;;       (lambda (rc)
   ;;         (:mime '((a 1) (b 2)))))
   ;; ==> "((a 1) (b 2))"
   (#:mime . ,mime-maker)

   ;; Spawn sessions
   (#:session . ,session-maker)

   ;; Get data from POST
   (#:from-post . ,from-post-maker)

   ;; Establish websocket channel
   ;; Each time developers set #:websocket and specifed a protocol, say, `myproto',
   ;; Artanis will check if the file app/protocols/myproto.scm exists, then load
   ;; the protocol initialize function in `myproto' which will also add `myproto'
   ;; into *proto-table*. Then ragnarok will take charge of it to call the correct
   ;; handlers.
   ;; There're 3 cases:
   ;; 1. Regular protocol handling over websocket
   ;;    The initializer will create an instance for the protocol.
   ;; 2. Redirect to another address (IP or UNIX socket)
   ;;    The initializer will create a binding pair in redirect table:
   ;;    src port and des port.
   ;;    In this case, there's no protocol handling in Artanis. The protocol handler
   ;;    is in remote (could be a host machine, or a process in current OS).
   ;; 3. Proxy mode:
   ;;    Different from reguar proxy, the proxy in Artanis runs over websocket, and
   ;;    there's no extra listenning port, only 80/443.
   ;;    In this case, there're 2 situations:
   ;;    a. transparent proxy
   ;;       No protocol handling at all, just redirecting the data without cooking.
   ;;    b. cooked proxy
   ;;       There's a bound protocol instance for it.
   (#:websocket . ,websocket-maker)

   ;; The idle timeout of the connection, in seconds, see timeout-maker.
   (#:timeout . ,timeout-maker)

   ;; Limit the rate of requests, see rate-limit-maker.
   (#:rate-limit . ,rate-limit-maker)

   ;; Apply an instance of Local Persistent Cache
   ;; This is useful when you want to store some key-value stuffs.
   ;; There're 2 cases:
   ;; 1. #t
   ;;    Initialize lpc with default configuration, the backend is Redis, write-able.
   ;; 2. (backend . args)
   ;;    Specify the avalailable backend, and the args as the configuare options.
   (#:lpc . ,lpc-maker)

   ;; Auto-check authenticated session
   ;; There're 2 modes:
   ;; 1. #t
   ;;    If failed then redirect to default /login?login_failed=true
   ;; 2. failed-url
   ;;    Specify the redirecting URL if failed
   ;; NOTE:
   ;; 1. #:with-auth must be cooperated with #:session
   ;;    If you use #:with-auth without #:session, then it throws
   ;;    an exception.
   (#:with-auth . ,with-auth-maker)

   ;; Register i18n lang field
   ;; NOTE: The lang must be full language name, like "en_US", not "en"
   ;; Modes:
   ;; 1. string, e.g:
   ;;    (get "/index/:lang" #:i18n "lang" ...)
   ;;    This means the lang field will be fetched from (params rc "lang")
   ;;    NOTE: URL i18n is recommended for the sessionless services, like the
   ;;          page view for common visitors.
   ;; 2. `(cookie ,name)
   ;;    (get "/index" #:i18n `(cookie ,name) ...)
   ;;    This means the lang field will be fetched from cookie named `name'.
   ;;    NOTE: The #:cookies mode will be automatically enabled.
   ;;    NOTE: Cookies i18n is recommended for the implementation of services
   ;;          with session configure like CMS dashboard. However, you need
   ;;          to set a controller to set the i18n cookie.
   ;; 3. HTTP header "Accept-Language"
   ;;    NOTE: Only the first lang will be used, if client sends multiple.
   ;;    (get "/index" #:i18n 'header ...)
   ;;    NOTE: Header i18n is recommended for the services with sessionless
   ;;          services like Web API, when you want to unify the URL without
   ;;          adding extra lang field.
   (#:i18n . ,i18n-maker)))

(define-macro (meta-handler-register what)
  `(define-syntax-rule (,(symbol-append ': what) ?rc args ...)
     (=> ,(symbol->keyword what) ?rc args ...)))

(define-syntax-rule (plugin-enable! name handler init ...)
  (begin
    (define-syntax-rule (call-plugin-init p)
      (when (not (null? p)) ((car p))))
    (call-plugin-init (list init ...))
    (oh-set! (symbol->keyword 'name) handler)
    (module-define! (resolve-module '(conf plugins))
                    (symbol-append ': 'name)
                    (lambda (rc . args)
                      (let* ((opt (symbol->keyword 'name))
                             (oht (rc-oht rc))
                             (h (and oht (hash-ref oht opt))))
                        (cond
                         (h (apply h rc args))
                         (else
                          (throw 'artanis-err 500 'plugin-enable!
                                 "BUG: ~a wasn't initialized!" opt))))))
    (module-export! (resolve-module '(conf plugins))
                    (list (symbol-append ': 'name)))))

;; register all the meta handler
(meta-handler-register sql-mapping)
(meta-handler-register str)
(meta-handler-register conn)
(meta-handler-register raw-sql)
(meta-handler-register cookies)
(meta-handler-register cache)
(meta-handler-register mime)
(meta-handler-register auth)
(meta-handler-register session)
(meta-handler-register from-post)
(meta-handler-register lpc)
(meta-handler-register i18n)

(define-syntax-rule (:cookies-set! rc ck k v)
  ((:cookies rc 'set) ck k v))
(define-syntax-rule (:cookies-ref rc ck k)
  ((:cookies rc 'ref) ck k))
(define-syntax-rule (:cookies-setattr! rc ck kargs ...)
  ((:cookies rc 'setattr) ck kargs ...))
(define-syntax-rule (:cookies-check rc name)
  ((:cookies rc 'check) name))
(define-syntax-rule (:cookies-value rc name)
  ((:cookies rc 'value) name))
(define-syntax-rule (:cookies-update! rc)
  ((:cookies rc 'update) rc))
(run-before-response!
 (lambda (rc body)
   (when (and=> (rc-oht rc) (lambda (ht) (hash-ref ht #:cookies)))
     ;; Call update iff the cookies is initialized
     (:cookies-update! rc))))
(define (:cookies-remove! rc k)
  (rc-set-cookie!
   rc
   `(,@(rc-set-cookie rc) ,(new-cookie #:npv `((,k . #f)) #:expires #t))))

(define (init-oht! oht key . args)
  (hash-set! oht key (apply (oh-ref key) args)))

;; return #f when there's no opt specified
(define* (new-oht opts #:key (rule 'no-rules) (keys 'no-keys))
  (let ((oht (make-hash-table)))
    (match opts
      ((() ()) #f)
      (else
       (apply
        for-each
        (lambda (k v)
          (let ((h (oh-ref k)))
            (cond
             ((or h (eq? k #:handler))
              ;; #:handler is user customed handler
              (cond
               ((or (eq? k #:auth) (eq? k #:with-auth))
                ;; 1. If #:session and #:with-auth are not initialized
                ;;    simultaneously, then init it with default option
                ;; 2. Both require #:cookies
                (when (not (hash-ref oht #:cookies))
                  (init-oht! oht #:cookies #t rule keys))
                (init-oht! oht #:session #t rule keys))
               ((or (eq? k #:session) (eq? k #:i18n))
                ;; #:session requires #:cookies
                (when (not (hash-ref oht #:cookies))
                  (init-oht! oht #:cookies #t rule keys))))
              ;; init the handler
              (hash-set! oht k (h v rule keys)))
             (else #f))))
        opts)
       oht))))
