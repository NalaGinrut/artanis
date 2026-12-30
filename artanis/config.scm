;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2013-2026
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

(define-module (artanis config)
  #:use-module (artanis version)
  #:use-module (artanis irregex)
  #:use-module (artanis env)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 match)
  #:use-module (ice-9 format)
  #:export (init-config
            conf-set!
            get-conf
            current-conf-file
            init-database-config
            current-myhost
            default-conf-values))

(define server-info artanis-version)

(define (conf-set! k v)
  (hash-set! *conf-hash-table* k v))
(define (get-conf k)
  (hash-ref *conf-hash-table* k))

;; NOTE: These default values will NOT be parsed, so please make sure they're the final
;;       proper values. E.g, if you expect (->list "") to get '() while parsing config file,
;;       you MUST specify '() here. Since it's default value, and it is not going to call
;;       `->list' anywhere.
(define (default-conf-values)
  `(;; for DB namespace
    ((db enable)
     #f
     "Whether to use a database, if disabled, the database won't be initialized
in the beginning, which saves memory and boot time.
Some users may want to use GNU Artanis without configuring any databases, if
that's your case please set it to `false' to avoid unintended errors.
db.enable = <boolean>")

    ((db dbd)
     mysql
     "What database server should be used, depends on the database installed
on your machine.
NOTE: If you use MariaDB then you should set it to mysql.
db.dbd = mysql | postgresql | sqlite3")

    ((db proto)
     tcp
     "The protocol for connecting the databse. If you use tcp, a socket port
must be specified in the address. And if you choose socketfile, then you should
specify the unix socket file managed by database server.
db.proto = tcp | socketfile")

    ((db addr)
     "127.0.0.1:3306"
     "The address of the database server.
For example, MariaDB by default uses localhost:3306.
db.addr = <string>")

    ((db socketfile)
     #f
     "If you configured the database server to connect to a unix socket file,
then you should fill this field with the file name.
db.socketfile = <string>")

    ((db username)
     "root"
     "User name to connect to the database server.
db.username = <string>")

    ((db passwd)
     ""
     "Password of the user to connect to the database server.
db.passwd = <string>")

    ((db name)
     ,(or (current-appname) "artanis")
     "The database name.
db.name = <string>")

    ((db engine)
     InnoDB
     "The engine of the database server.
NOTE: for sqlite3, you must leave this field blank, as `db.engine = '
If you remove this item, the default value InnoDB will be used.
db.engine = <string>")

    ((db poolsize)
     64
     "The size of DB connection pool. If the specified size is less then required,
then the task will be scheduled and sleep till there's available DB connection.
db.poolsize = <integer>")

    ((db pool)
     increase
     "The management mode of DB connection pool:
`increase' for increasing the pool size if any necessary, however it won't reduce back.
`fixed' will not increase the pool size, if it lacks of DB connections, then it will
be scheduled.
db.pool = increase | fixed")

    ((db encodeparams)
     #f
     "Whether to encode params automatically.
(params rc \"your_key\") will be encoded by uri-encode.
The username and passwd in :auth will be encoded by uri-encode.
NOTE: It's your duty to call uri-decode to get proper value.
NOTE: If you enable db.encodeparams then it's better to decode the related value
twice in the client-side, since some requests may be sent from browsers, and
they're already encoded.
db.encodeparams = <boolean>")

    ((db lpc)
     #f
     "Enable LPC (Lightweight Persistent Cache), this may require Redis.
db.lpc = <boolean>")

    ;; for server namespace
    ((server info)
     ,artanis-version
     "Specify your own server info. A value like \"GNU Artanis-x.x.x\" is the
default: the version of the running Artanis is told, whatever is written here.
server.info = <string>")

    ((server nginx)
     #f
     "If you want to use Nginx for reversed-proxy, please enable it.
server.nginx = enable | disable")

    ((server charset)
     "utf-8"
     "Charset in server side. utf-8 in default.
NOTE: Don't change it unless you know what you're doing!
server.charset = <string>")

    ;; FIXME: use local pages
    ((server syspage path)
     "/etc/artanis/pages"
     "The path of status page. You may customize your own status pages.
If you're using application folder from `art create', then you may add your
customized status pages in sys/pages, for example, if you create 404.html in
sys/pages, then it will overload the original 404 page.
server.syspage.path = <string>")

    ((server backlog)
     128
     "Backlog of the socket.
NOTE: Don't change it unless you really know what you're doing!
server.backlog = <integer>")

    ((server wqlen)
     64
     "The maximum number of ready events the server core takes from the kernel in
each round, i.e. the maxevents of epoll_wait. The events over it are taken in
the next round, so it neither refuses requests nor limits the queue of them.
See server.maxconns to limit the connections served at the same time.
server.wqlen = <integer>")

    ((server trigger)
     edge
     "The trigger mode of epoll. Please read epoll man page to know more.
server.trigger = edge | level")

    ((server engine)
     ragnarok
     "The server core which is used for holding high concurrent connections.
Artanis has a strong server core named Ragnarok, which is based on
delimited-continuations to provide asynchronous non-blocking high concurrent serving.
You may choose guile inner server which is weak, but useful when you are running
Artanis on an operating system lacking key features to run Raganrok. For example,
in GNU/Hurd, which has no epoll.
You may choose fibers server implemented with threads and delimited continuations,
which is preemptable by the timer you set.
For more details please see https://github.com/wingo/fibers/wiki/Manual.
server.engine = ragnarok | guile | fibers | <customized engine>")

    ((server timeout)
     60
     "Timeout for any connection to Artanis (in seconds).
0 for always short live connections.
server.timeout = <integer>")

    ((server ratelimitkeys)
     100000
     "The maximum number of keys (e.g. client IPs) counted by each rate limit,
see #:rate-limit. When it's full, the idle keys are dropped, and if there's
still no room, a new key is over the limit until there is.
The default value is suitable for most cases, don't change it without a reason.
server.ratelimitkeys = <integer>")

    ((server maxconns)
     0
     "The maximum number of connections served at the same time. A new
connection over it is answered with 503 Service Unavailable and closed at once,
so the server never runs out of file descriptors. 0 means the limit of open
files of the process (ulimit -n) minus 64 for other files, e.g. DB connections.
The default value is suitable for most cases, don't change it without a reason.
server.maxconns = <integer>")

    ((server readtimeout)
     30
     "The time to read a request (in seconds). The request line and
the headers must arrive within it from the start of the request, and the body
must not stop coming for that long. Otherwise the connection is closed. Unlike
server.timeout, it's not refreshed by every byte from the peer, so a slow peer
can't hold a connection by sending a byte now and then. It's checked in each
round of the server, so a connection is closed within about T seconds plus
server.polltimeout, or 1 more second while the body is coming.
The default value is suitable for most cases, don't change it without a reason.
0 means no limit.
server.readtimeout = <integer>")

    ((server writetimeout)
     30
     "The time a response may wait for the client to read it (in seconds).
When the client doesn't read for that long, the connection is dropped, so a
client which stops reading, e.g. a stream or a large response, can't hold the
connection. Like server.readtimeout, it's not refreshed by every byte the client
reads, but by each write which has been done.
The default value is suitable for most cases, don't change it without a reason.
0 means no limit.
server.writetimeout = <integer>")

    ((server polltimeout)
     500
     "The the timeout for each event polling round, in miliseconds.
server.polltimeout = <integer>")

    ((server bufsize)
     12288
     "The buffer size (in bytes) of the connecting socket.
In Ragnarok server core, the request handling will be scheduled when the socket
buffer is full. This item affects the performance of socket I/O largely.
Usually, if you're handling a large amount of small requests, it's better to set
the buffer size to a small value.
But if you're providing some kind of downloading or uploading service, it's better
to set it to a larger one.
A large buffer size will increase the latency of unserved requests.
Please read the `Ragnarok server core' chapter to learn the design principle,
if you need to do some tweaking.
server.bufsize = <integer>")

    ;; NOTE: Only for Linux-3.9+
    ;;       One kernel features is necessary:
    ;;       SO_REUSEPORT (since 3.9)
    ;;       Allows mutiple servers to listen to the same socket port, say 8080.
    ((server multi)
     #f
     "This is the most significant feature of Ragnarok server core.
Please remember that there're no threads in GNU Artanis.
All the tasks are based on delimited continuations, this kind of design is the
so-called Green Threads, or modern terminology, Co-routines.
GNU/Linux has introduced a feature named SO_REUSEPORT since 3.9.
This feature let us start multiple Artanis instances listening to the same socket
port. When requests come, the Linux kernel will do the necessary lock and allocation
work for us to dispatch requests to these Artanis instances.
server.multi = <boolean>")

    ((server workers)
     1
     "To specify the number of workers in the server core. Each worker implies a coroutine queue.
The default value is 1, which means no threading at all.
The throughput will be dramatically increased when you set it to a larger number.
[Experimental] It's not well tested yet, but it does work. Here're known issues:
1. The main thread may be halted when ctrl+c is pressed, but it still work with other threads.
2. There could be potential race conditions, we've already use parameters for its functional nature
   to implement thread local storage. But need more tests.
NOTE: If the workers is larger than 1, then it implies server.multi = true.
server.workers = <integer>")

    ((server runners)
     2
     "The number of runner threads for asynchronous operations (call-with-runner).
Runners are for blocking operations that can't be done by non-blocking I/O, say, file I/O,
foreign blocking calls, etc. They're NOT for parallel computing. The server core is still
single-threaded, and the task calling call-with-runner will be suspended until it's done.
NOTE: The task calling call-with-runner waits for its runner, so each queued runner has its
connection, and the runner queue is bounded by server.maxconns. When the runners can't keep
up, the tasks wait longer (backpressure), and give up with 504 after their #:timeout. When
the client goes away, or the task gives up, its runner is taken out of the queue. One that
has started can't be stopped, its connection counts until it's done.
server.runners = <integer>")

    ((server websocket)
     #f
     "Enable WebSocket.
server.websocket = <boolean>")

    ((server pub)
     "pub"
     "The path to public directory, this is useful for public static resources,
for example, css/img/js, etc.
server.pub = <string>")

    ((server sendfile)
     #f
     "Whether to use Linux specified sendfile interface.
server.sendfile = <boolean>")

    ((server mmapped)
     #f
     "Whether to use POSIX specific mmap for file I/O.
server.mmapped = <boolean>")

    ((server allowedmethods)
     (HEAD GET POST PUT)
     "The allowed HTTP methods.
server.allowedmethods = <methods-list>")

    ((server origins)
     ()
     "The trusted origins of the site besides its own, e.g. for the front-end
dev server during integration testing. An origin is scheme://host[:port], say,
http://localhost:5173. Empty means same-origin only (default).
It's checked in the WebSocket handshake (403 for an untrusted Origin).
server.origins = <origins-list>")

    ((server jsmanifest)
     "pub"
     "The path to find \"manifest.json\".
server.jsmanifest = <string>")

    ((websocket maxpayload)
     ,(ash 1 20)
     "The maximum payload size of a single incoming WebSocket frame in bytes.
A larger frame is rejected with close code 1009 before its payload is read.
The default is fine for most cases, don't change it without a clear reason.
websocket.maxpayload = <integer>")

    ((websocket minpayload)
     0
     "The minimum payload size of a non-final fragment of an incoming WebSocket
message in bytes. It helps against floods of tiny fragments. A smaller fragment
is rejected with close code 1008. The final fragment and unfragmented messages
are never checked. 0 disables the check (default).
websocket.minpayload = <integer>")

    ((websocket fragment)
     0
     "The payload size of each fragment of an outgoing WebSocket message in bytes.
0 means outgoing messages are not fragmented (default).
websocket.fragment = <integer>")

    ((websocket maxsize)
     ,(ash 1 22)
     "The maximum size of a whole incoming WebSocket message in bytes, after
reassembling its fragments. A larger message is rejected with close code 1009.
The default is fine for most cases, don't change it without a clear reason.
websocket.maxsize = <integer>")

    ((websocket maxfragments)
     65536
     "The maximum number of fragments of an incoming WebSocket message. More
fragments are rejected with close code 1008. 0 means no limit.
The default is fine for most cases, don't change it without a clear reason.
websocket.maxfragments = <integer>")

    ((websocket maxqueue)
     ,(ash 1 20)
     "The maximum bytes of the messages waiting to be sent on a WebSocket
connection. When a message would exceed it, ws-send returns 'overflow, and
the #:overflow option of the route decides whether the connection is closed.
0 means no limit.
websocket.maxqueue = <integer>")

    ((websocket msgrate)
     100
     "The messages per second a peer may send on a WebSocket connection, with
a burst of twice as many. Over it, the connection is closed with 1008. The
#:msgrate option of a route overrides it. 0 means no limit.
The default value is suitable for most cases, don't change it without a reason.
websocket.msgrate = <integer>")

    ((websocket pingrate)
     5
     "The pings per second a peer may send on a WebSocket connection, with a
burst of twice as many, including the pings between the fragments of a message.
Over it, the connection is closed with 1008. The #:pingrate option of a route
overrides it. 0 means no limit.
The default value is suitable for most cases, don't change it without a reason.
websocket.pingrate = <integer>")

    ((websocket maxtopics)
     10
     "The maximum number of topics a WebSocket connection can subscribe to,
see ws-subscribe!. 0 means no limit.
websocket.maxtopics = <integer>")

    ((websocket timeout)
     64
     "The idle timeout of WebSocket connections, in seconds. A connection is
closed with 1001 when nothing comes from the peer for this long, what the
server sends doesn't count. 0 means no timeout. The #:timeout option of a
route overrides it.
websocket.timeout = <integer>")

    ;; for host namespace
    ((host name)
     #f
     "If disabled, you will have to use the IP address to connect instead of the
hostname. e.g. `host.name = artanis.dev'.
host.name = <string> | disable")

    ((host addr)
     "127.0.0.1"
     "The URL/IP of your hosting site.
host.addr = <URL> | <IP>")

    ((host port)
     3000
     "The listening port of your hosting site.
host.port = <integer>")

    ((host family)
     ipv4
     "Specify the protocol family.
host.family = ipv4 | ipv6")

    ((host detectpath)
     #f
     "Detect host or domain-name from specified path. This is useful when you run GNU Artanis inside a container.
host.detectpath = <PATH>|<boolean>")

    ;; for session namespace
    ((session path)
     "session"
     "Specify the session files path. Change according to your session engine.
session.path = <PATH>")

    ((session hijackcheck)
     "false"
     "Check the valid session, if it appears in multiple client IP, then fail. This may
cause problems when your hosting is behind CDN, you may need to disable it if so.
session.hijackcheck = <boolean>")

    ((session backend)
     simple
     "Specify session engine. Here're supported backends:
simple: uses hash table for memcache.
db: uses RDBMS for storing sessions.
file: stores session information into text files.
redis: uses Redis for managing sessions.
session.engine = simple | db | file | redis | redis@addr:port | <third-party-engine>")

    ((session i18n)
     json
     "Specify the i18n engine. Here're supported backends:
1. json: uses json file for i18n.
2. sxml: uses SXML for i18n.
3. locale: uses PO with gettext for i18n.
session.i18n = json | sxml | locale | <third-party-engine>")

    ((upload types)
     (jpg png gif)
     "Specify allowed upload file type, say, upload.types = jpg,png,gif.
     upload.types = <item-list>")

    ((upload path)
     "upload"
     "The path to put the uploaded files.
     upload.path = <PATH>")

    ((upload size)
     5242880  ; 5MB
     "The size limitation of a request in bytes, including its request line,
headers and body. So it also limits the headers, which an attacker could fill
with large data. A larger request is answered with 413 Content Too Large
(414 URI Too Long for the request line, 431 Request Header Fields Too Large
for the headers), and the connection is closed.
     upload.size = <interger>")

    ;; for mail namespace
    ((mail sender) "/usr/bin/msmtp"
     "The command called by Sendmail module. It's strongly recommended to use `msmtp' to replace `sendmail'.
     mail.sender = <string>")

    ((cache maxage)
     3600
     "The maximum age of a cached page in seconds.
     This is the global maxage of any cache.
     If you want to specify maxage for certain page, please read the manual about the Cache.
     cache.maxage = <integer>")

    ((debug enable)
     #f
     "Wheather to enable debug mode.
     If you enable debug mode, Artanis will print debug information verbosely.
     The module you modified will be reloaded instantly, and the page view will be rendered as well.
     NOTE: This option will affect the performance, please use it for debug purposes only./
     debug.enable = <boolean>")

    ((debug monitor)
     ()
     "The paths that needs to be monitored in debug-mode.
     This will take advantage of `inotify' in GNU/Linux kernel.
     NOTE: We may support GNU/Hurd as well, with its file monitor mechanism, in the future.
     debug.monitor = <PATHs>")
    ((cookie expires)
     3600
     "Cookie expiration time in seconds.
     1 hour is 3600
     6 hours 21600
     1 month 2592000
     cookie.expires = <integer>")))

;; Init all fields with default values
(for-each (lambda (x) (conf-set! (car x) (cadr x))) (default-conf-values))

(define-syntax-rule (->bool x)
  (case (string->symbol (string-downcase x))
    ((true on yes enable) #t)
    ((false off no disable) #f)
    (else (error "Invalid boolean item!" x))))

(define-syntax-rule (->list x)
  (map (lambda (e)
         (string->symbol (string-trim-both e)))
       (filter (lambda (s) (not (string-null? s))) (string-split x #\,))))

(define-syntax-rule (->string-list x)
  (map (lambda (e)
         (string-trim-both e))
       (filter (lambda (s) (not (string-null? s))) (string-split x #\,))))

(define-syntax-rule (->none/str x)
  (case (string->symbol (string-downcase x))
    ((none null #{}#) "")
    (else x)))

;; "art create" writes the version of that day into artanis.conf.  Such a line
;; stands for the default, so that the running version is told after Artanis was
;; upgraded.  Any other text is the user's own.
;; NOTE: parse-line drops the blanks of a value.
(define (->server-info info)
  (if (irregex-match "GNU ?Artanis-[0-9][-0-9a-f.]*(dirty)?" info)
      server-info
      (->none/str info)))

(define-syntax-rule (->none/boolean x)
  (case (string->symbol (string-downcase x))
    ((false no none null disable) #f)
    (else x)))

(define-syntax-rule (->integer x)
  (let ((i (string->number x)))
    (if (and (number? i) (>= i 0))
        i
        (error "Invalid integer!" x))))

(define-syntax-rule (->ws-payload x)
  (let ((size (->integer x)))
    (if (and (> size 0) (< size (ash 1 64)))
        size
        (error "Invalid websocket payload size" x))))

(define-syntax-rule (->symbol x)
  (cond
   ((string? x) (string->symbol x))
   ((symbol? x) x)
   (else (error "Invalid value, should be string or symbol!" x))))

(define-syntax-rule (->dbname x)
  (if (string-null? x )
      #f
      x))

(define-syntax-rule (->string/boolean x)
  (case (string->symbol (string-downcase x))
    ((true on yes enable) #t)
    ((false off no disable) #f)
    (else x)))

(define-syntax-rule (->dbd x)
  (let ((d (->symbol x)))
    (if (eq? 'mariadb d)
        'mysql
        d)))

(define-syntax-rule (->methods ml)
  (map (lambda (m)
         (string->symbol (string-upcase m)))
       (->string-list ml)))

(define *pool-modes* '(increase fixed))
(define-syntax-rule (->pool-mode x)
  (let ((p (string->symbol x)))
    (if (memq p *pool-modes*)
        p
        (error (format
                #f
                "Invalid db.pool value, we accept: ~{~a~^,~}" *pool-modes*)))))

(define-syntax-rule (->positive-integer x err)
  (let ((n (string->number x)))
    (cond
     ((and (integer? n) (positive? n)) n)
     (else (err x)))))

(define-syntax-rule (->workers x)
  (->positive-integer
   x
   (lambda (x)
     (error "Invalid server.workers number! Must be >= 1" x))))

(define-syntax-rule (->runners x)
  (->positive-integer
   x
   (lambda (x)
     (error "Invalid server.runners number! Must be >= 1" x))))

(define (parse-namespace-db item)
  (match item
    (('enable usedb) (conf-set! '(db enable) (->bool usedb)))
    (('dbd dbd) (conf-set! '(db dbd) (->dbd dbd)))
    (('proto proto) (conf-set! '(db proto) (->symbol proto)))
    (('socketfile socketfile) (conf-set! '(db socketfile) (->none/boolean socketfile)))
    (('addr addr) (conf-set! '(db addr) addr))
    (('name name) (conf-set! '(db name) (->dbname name)))
    (('username username) (conf-set! '(db username) username))
    (('passwd passwd) (conf-set! '(db passwd) passwd))
    (('engine engine) (conf-set! '(db engine) engine))
    (('poolsize poolsize) (conf-set! '(db poolsize) (->integer poolsize)))
    (('pool pool) (conf-set! '(db pool) (->pool-mode pool)))
    (('encodeparams encodeparams) (conf-set! '(db encodeparams) (->bool encodeparams)))
    (('lpc lpc) (conf-set! '(db lpc) (->bool lpc)))
    (else (error parse-namespace-db "Config: Invalid item" item))))

(define (parse-namespace-server item)
  (match item
    (('info info) (conf-set! '(server info) (->server-info info)))
    (('nginx nginx) (conf-set! '(server nginx) (->bool nginx)))
    (('charset charset) (conf-set! '(server charset) charset))
    (`(syspage path ,path) (conf-set! '(server syspage path) path))
    (('backlog backlog) (conf-set! '(server backlog) (->integer backlog)))
    (('wqlen wqlen) (conf-set! '(server wqlen) (->integer wqlen)))
    (('trigger trigger) (conf-set! '(server trigger) (string->symbol trigger)))
    (('timeout timeout) (conf-set! '(server timeout) (->integer timeout)))
    (('ratelimitkeys ratelimitkeys)
     (conf-set! '(server ratelimitkeys) (->integer ratelimitkeys)))
    (('maxconns maxconns) (conf-set! '(server maxconns) (->integer maxconns)))
    (('writetimeout writetimeout)
     (conf-set! '(server writetimeout) (->integer writetimeout)))
    (('readtimeout readtimeout)
     (conf-set! '(server readtimeout) (->integer readtimeout)))
    (('polltimeout polltimeout) (conf-set! '(server polltimeout) (->integer polltimeout)))
    (('bufsize bufsize) (conf-set! '(server bufsize) (->integer bufsize)))
    (('impl impl) (conf-set! '(server impl) (string->symbol impl)))
    (('multi multi) (conf-set! '(server multi) (->bool multi)))
    (('workers workers) (conf-set! '(server workers) (->workers workers)))
    (('runners runners) (conf-set! '(server runners) (->runners runners)))
    (('engine engine) (conf-set! '(server engine) (->symbol engine)))
    (('websocket websocket) (conf-set! '(server websocket) (->bool websocket)))
    (('pub pub) (conf-set! '(server pub) (basename pub)))
    (('sendfile v) (conf-set! '(server sendfile) (->bool v)))
    (('mmapped v) (conf-set! '(server mmapped) (->bool v)))
    (('allowedmethods ml) (conf-set! '(server allowedmethods) (->methods ml)))
    (('jsmanifest jm) (conf-set! '(server jsmanifest) (->none/str jm)))
    (('origins o) (conf-set! '(server origins) (->string-list o)))
    (else (error parse-namespace-server "Config: Invalid item" item))))

(define (parse-namespace-websocket item)
  (match item
    (('maxpayload maxpayload) (conf-set! '(websocket maxpayload) (->ws-payload maxpayload)))
    (('minpayload minpayload) (conf-set! '(websocket minpayload) (->integer minpayload)))
    (('fragment fragment) (conf-set! '(websocket fragment) (->integer fragment)))
    (('maxsize maxsize) (conf-set! '(websocket maxsize) (->ws-payload maxsize)))
    (('maxfragments maxfragments)
     (conf-set! '(websocket maxfragments) (->integer maxfragments)))
    (('maxqueue maxqueue) (conf-set! '(websocket maxqueue) (->integer maxqueue)))
    (('msgrate msgrate) (conf-set! '(websocket msgrate) (->integer msgrate)))
    (('pingrate pingrate) (conf-set! '(websocket pingrate) (->integer pingrate)))
    (('maxtopics maxtopics)
     (conf-set! '(websocket maxtopics) (->integer maxtopics)))
    (('timeout timeout) (conf-set! '(websocket timeout) (->integer timeout)))
    (else (error parse-namespace-websocket "Config: Invalid item" item))))

(define (parse-namespace-host item)
  (match item
    (('name name) (conf-set! '(host name) (->none/boolean name)))
    (('family family) (conf-set! '(host family) (->symbol family)))
    (('addr addr) (conf-set! '(host addr) addr))
    (('port port) (conf-set! '(host port) (->integer port)))
    (('detectpath path) (conf-set! '(host detectpath) (->string/boolean path)))
    (else (error parse-namespace-host "Config: Invalid item" item))))

(define (parse-namespace-backend backend)
  (cond
   ((irregex-search "([^@]+)@([^@]*):([0-9]+)" backend)
    => (lambda (m)
         (list (string->symbol (irregex-match-substring m 1))
               (irregex-match-substring m 2)
               (string->number (irregex-match-substring m 3)))))
   (else
    (if (string? backend)
        (string->symbol backend)
        (error parse-namespace-backend
               (format #f "Parse session backend (~a) failed!~%" backend))))))

(define (parse-namespace-session item)
  (match item
    (('path path) (conf-set! '(session path) path))
    (('hijackcheck check) (conf-set! '(session hijackcheck) (->bool check)))
    (('backend backend) (conf-set! '(session backend) (parse-namespace-backend backend)))
    (('i18n i18n) (conf-set! '(session i18n) (->symbol i18n)))
    (else (error parse-namespace-session "Config: Invalid item" item))))

(define (parse-namespace-upload item)
  (match item
    (('types types) (conf-set! '(upload types) (->list types)))
    (('path path) (conf-set! '(upload path) path))
    (('size size) (conf-set! '(upload size) (->integer size)))
    (else (error parse-namespace-upload "Config: Invalid item" item))))

(define (parse-namespace-mail item)
  (match item
    (('sender sender) (conf-set! '(mail sender) sender))
    (else (error parse-namespace-mail "Config: Invalid item" item))))

(define (parse-namespace-cache item)
  (match item
    (('maxage maxage) (conf-set! '(cache maxage) (->integer maxage)))
    (else (error parse-namespace-cache "Config: Invalid item" item))))

(define (parse-namespace-debug item)
  (match item
    (('enable enable) (conf-set! 'debug-mode (->bool enable)))
    (('monitor monitor) (conf-set! '(debug monitor) (->list monitor)))
    (else (error parse-namespace-debug "Config: Invalid item" item))))

(define (parse-namespace-cookie item)
  (match item
    (('expires expires) (conf-set! '(cookie expires) (->integer expires)))
    (else (error parse-namespace-cookie "Config: Invalid item" item))))

(define (parse-custom-conf item)
  (match item
    ((key value) (conf-set! `(custom ,key) value))
    (else (error parse-custom-conf "Config: Invalid item" item))))

(define (parse-config-item item)
  (match item
    (('db rest ...) (parse-namespace-db rest))
    (('server rest ...) (parse-namespace-server rest))
    (('websocket rest ...) (parse-namespace-websocket rest))
    (('host rest ...) (parse-namespace-host rest))
    (('session rest ...) (parse-namespace-session rest))
    (('upload rest ...) (parse-namespace-upload rest))
    (('mail rest ...) (parse-namespace-mail rest))
    (('cache rest ...) (parse-namespace-cache rest))
    (('debug rest ...) (parse-namespace-debug rest))
    (('cookie rest ...) (parse-namespace-cookie rest))
    (('custom rest ...) (parse-custom-conf rest))
    (((? string-null?)) #t)             ; skip
    (else (error parse-config-item "Unsupported config namespace!" item))))

(define (parse-line line)
  (call-with-input-string
   line
   (lambda (port)
     (let lp((next (read-char port)) (key? #t) (word '()) (ret '()))
       (cond
        ((or (eof-object? next)
             (char=? next #\#)) ; skip comment
         (reverse (cons (list->string (reverse word)) ret)))
        ((char-set-contains? char-set:whitespace next)
         ;; skip all whitespaces
         (lp (read-char port) key? word ret))
        ((and key? (char=? next #\.))
         ;; a namespace end
         (lp (read-char port) key? '() (cons (list->symbol (reverse word)) ret)))
        ((and key? (char=? next #\=))
         ;; value start
         (lp (read-char port) #f '() (cons (list->symbol (reverse word)) ret)))
        ((not key?)
         ;; store chars of value
         (lp (read-char port) key? (cons next word) ret))
        (else
         ;; store chars of key
         (lp (read-char port) key? (cons next word) ret)))))))

(define (init-inner-database-item)
  (define dbd (get-conf '(db dbd)))
  (define proto (get-conf '(db proto)))
  (define addr (get-conf '(db addr)))
  (define sock (get-conf '(db socketfile)))
  (define dbname (get-conf '(db name)))
  (define username (get-conf '(db username)))
  (define passwd (get-conf '(db passwd)))

  (cond
   ((or (and (eq? proto 'tcp) sock) ; tcp with socketfile is impossible
        (and (eq? proto 'socketfile) (not sock))) ; socketfile without socketfile
    (error init-inner-database-item
           (format #f "Conf: either addr:port or sock mode! addr=~a, sock=~a" addr sock)))
   ((eq? dbd 'sqlite3) ; sqlite3 needs only dbname
    (conf-set! 'database `(sqlite3 ,username ,passwd ,dbname)))
   ((eq? proto 'tcp) ; addr:port mode
    (conf-set! 'database `(,dbd ,username ,passwd ,dbname (tcp ,addr))))
   ((eq? proto 'socketfile) ; socket file mode
    (conf-set! 'database `(,dbd ,username ,passwd ,dbname (socketfile ,sock))))
   (else (error init-inner-database-item "Fatal: Invalid database config"))))

(define (init-inner-config-items)
  (and (get-conf '(db enable)) (init-inner-database-item)))

(define (init-database-config dbd user passwd db-name db-addr db-proto)
  (define (default-addr)
    (case dbd
      ((mysql) "localhost:3306")
      ((postgresql) "localhost:5432")
      ((sqlite3) #f)
      (else (error init-database-config "GNU Artanis doesn't support this DBD: " dbd))))
  ;; if dbd is not specified, it's mysql in default.
  (conf-set! '(db dbd) (or dbd (get-conf '(db dbd)) 'mysql))
  ;; if username is not specified, it's root in default.
  (conf-set! '(db username) (or user (get-conf '(db username))"root"))
  ;; if passwd is not specified, it's null in default.
  (conf-set! '(db passwd) (or passwd (get-conf '(db passwd)) ""))
  ;; if db-name is not specified, it's artanis in default.
  (conf-set! '(db name) (or db-name (get-conf '(db name)) "artanis"))
  ;; if db-addr is not specified, it's default address of DB respectivly.
  (conf-set! '(db addr) (or db-addr (get-conf '(db addr)) (default-addr)))
  ;; if db-proto is not specified, it's tcp in default.
  (conf-set! '(db proto) (or db-proto (get-conf '(db proto)) 'tcp))
  ;; start to init database
  (init-inner-database-item))

;; Could be used by cli for specifying user customized config file.
;; TODO: Users don't have to call init-config themselves, but call cli:
;;       art work -c ./my.conf
;; And init-server should be called automatically.
(define current-conf-file (make-parameter #f))
(define* (current-myhost #:key (for-header? #f))
  (define (domain file)
    (if (and file (file-exists? file))
        (string-trim-both (call-with-input-file file read-line))
        #f))
  (define (get-domain-name)
    (cond
     ((domain (get-conf '(host detectpath))) => identity)
     ((getenv "DOMAIN_NAME") => identity)
     ((file-exists? "/proc/sys/kernel/domainname")
      (let ((domain (string-trim-both
                     (call-with-input-file "/proc/sys/kernel/domainname" read-line))))
        (if (string=? "(none)" domain)
            #f
            domain)))
     (else #f)))
  (let* ((host (or (get-domain-name) (get-conf '(host name))))
         (real-host (if host host (get-conf '(host addr))))
         (port (get-conf '(host port))))
    (if for-header?
        (cons real-host #f)
        (if host
            (format #f "http://~a" real-host)
            (format #f "http://~a:~a" real-host port)))))

(define (init-config)
  (define conf-file (current-conf-file)) ; user specified config
  (define fp (open-input-file
              (cond
               ((and conf-file (file-exists? conf-file))
                (format (artanis-current-output) "Loading ~a..." conf-file)
                conf-file)
               ((file-exists? (default-conf-file))
                (format (artanis-current-output) "Loading ~a..." (default-conf-file))
                (default-conf-file))
               (else
                (error init-config
                       "Fatal error! Do you have /etc/artanis/artanis.conf?")))))
  (let lp((line (read-line fp)))
    (cond
     ((eof-object? line) #t)
     ((parse-line line)
      => (lambda (item)
           (parse-config-item item)
           (lp (read-line fp))))
     (else (error init-config "Invalid line" line))))
  (init-inner-config-items)
  (close fp)
  (display "done.\n" (artanis-current-output)))
