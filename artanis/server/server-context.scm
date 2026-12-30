;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2016-2026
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

(define-module (artanis server server-context)
  #:use-module (artanis utils)
  #:use-module (artanis env)
  #:use-module (artanis server epoll)
  #:use-module (ice-9 threads)
  #:use-module ((rnrs) #:select (define-record-type))
  #:export (init-wakeup-fd!
            wakeup-fd
            wake-up-task!
            take-woken-clients!
            client-live-fd
            notify-task-done!

            task-busy-begin!
            task-busy?
            task-abandoned?
            task-abandon!
            task-stop-waiting!
            task-busy-end!
            deferred-closes
            after-busy!
            current-runner
            task-client-here
            task-hold!
            task-unhold!
            task-forget-held!
            task-release-held!
            take-woken-items!
            take-expired-busy-clients!
            deadline-after
            deadline-passed?

            idle-watch!
            take-idle-expired!
            request-read-begin!
            request-read-end!
            reading-request?
            recheck-watch!
            take-recheck-due!
            io-deadline-set!
            io-deadline-clear!
            io-deadline-passed?
            take-io-deadline-due!

            make-ragnarok-engine
            ragnarok-engine?
            ragnarok-engine-name
            ragnarok-engine-breaker
            ragnarok-engine-runner
            ragnarok-engine-collector
            ragnarok-engine-loader

            make-ragnarok-server
            ragnarok-server?
            ragnarok-server-epfd
            ragnarok-server-listen-socket
            ragnarok-server-work-table ; get work-table
            ragnarok-server-ready-queue
            ragnarok-server-event-set
            ragnarok-server-services
            current-work-table ; get work-table from specified server

            high-prio-task-add!
            high-prio-task-remove!
            is-high-prio-task?

            new-ready-queue
            ready-queue?
            ready-queue-empty?
            ready-queue-in!
            ready-queue-out!

            make-work-table
            client-close-hook-set!
            run-close-hook!
            work-table-size
            work-table?
            work-table-content
            work-table-mutex

            make-ragnarok-protocol
            ragnarok-protocol?
            ragnarok-protocol-name
            ragnarok-protocol-open
            ragnarok-protocol-read
            ragnarok-protocol-write
            ragnarok-protocol-close

            make-redirector
            redirector?
            redirector-reader
            redirector-writer
            redirector-type
            redirector-remote-port
            redirector-count
            redirector-mutex
            register-redirector!
            remove-redirector!
            get-the-redirector-of-websocket
            is-proxy?

            make-task
            task?
            task-client
            task-timeout task-timeout-set!
            task-touch-time task-touch-time-set!
            task-keepalive? task-keepalive?-set!
            task-kont task-kont-set!
            task-prio task-prio-set!
            is-task-timeout?
            update-task-time!

            new-ragnarok-client
            ragnarok-client?
            client-sockport
            client-sockport-descriptor
            client-connecting-port
            client-ip
            address->ip

            remove-from-work-table!
            add-a-task-to-work-table!
            get-task-from-work-table
            restore-working-client

            specified-proto?
            proto-conn-state
            register-proto!
            unregister-proto!

            current-task
            current-proto
            current-server
            current-client))

(define-record-type ragnarok-engine
  (fields
   name
   breaker
   runner
   collector
   loader))

(define-record-type ragnarok-server
  (fields
   epfd
   listen-socket
   work-table  ; a table contains continuations
   ready-queue ; a queue contains connect socket
   event-set
   services))  ; a table to hold all redirectors (int -> redirector)

;; ========== Cross-thread wake-up ==========
;; Other threads (e.g. runner workers) can't resume a Ragnarok task directly,
;; since the work-table and the ready-queue belong to the server thread. They
;; push the client to be resumed into *woken-clients*, then signal the wake-up
;; eventfd, which is registered in epoll. So the server thread returns from
;; epoll_wait, drains *woken-clients*, and puts their tasks into ready-queue.
;; The eventfd is only a doorbell, *woken-clients* tells who to wake up.
;; NOTE: We push the client rather than its fd, so that the server thread can
;;       check the task of the fd still belongs to the same client (eq?), in
;;       case the fd has been closed and reused by another connection.
;; NOTE: Only for the single-threaded server core (server.workers = 1), since
;;       the eventfd and *woken-clients* are global rather than per server.

(define *woken-mutex* (make-mutex))
(define *woken-clients* '())
(define *wakeup-fd* #f)

(define *server-epfd* #f) ; for detaching a busy connection, see defer-close!
(define *server-thread* #f)

(define (init-wakeup-fd! epfd)
  (set! *server-epfd* epfd)
  (set! *server-thread* (current-thread))
  (when (not *wakeup-fd*)
    (set! *wakeup-fd* (eventfd-create)))
  *wakeup-fd*)

(define (wakeup-fd) *wakeup-fd*)

;; Each item is (client . done?). done? is #t when it's the completion of a
;; busy operation (see Busy tasks below), so Ragnarok must end the busy state.

(define (push-woken-item! client done?)
  (with-mutex *woken-mutex*
    (set! *woken-clients* (cons (cons client done?) *woken-clients*)))
  (eventfd-signal! *wakeup-fd*))

;; Safe to be called from any thread, including the server thread.
(define (wake-up-task! client)
  (push-woken-item! client #f))

;; Called by the other thread when the busy operation of the client is done.
;; Safe to be called from any thread.
(define (notify-task-done! client)
  (push-woken-item! client #t))

;; Called from the server thread when epoll reports the eventfd readable.
;; Returns the (client . done?) items pushed since last call, oldest first.
(define (take-woken-items!)
  (eventfd-drain! *wakeup-fd*)
  (with-mutex *woken-mutex*
    (let ((items *woken-clients*))
      (set! *woken-clients* '())
      (reverse items))))

(define (take-woken-clients!)
  (map car (take-woken-items!)))
;; =========== end Cross-thread wake-up ===========

;; ========== Busy tasks ==========
;; A task is busy when it's waiting for an operation running in another thread,
;; e.g. a runner. The operation runs outside the server core, but its state is
;; owned by Ragnarok, so that the task can always come back to Ragnarok:
;;  1. A busy task isn't idle, it's waiting for the server itself, so the task
;;     timeout doesn't apply. The operation may have its own deadline instead:
;;     when it has passed, Ragnarok resumes the task to let it give up waiting.
;;  2. If the task has to be closed while busy (peer shutdown, exception,
;;     timeout, etc.), the connection is detached from epoll and the
;;     work-table, and shut down, but its port is NOT closed until the
;;     operation is done, since the other thread may still hold the fd
;;     (deferred close). The task is marked as abandoned, so an operation not
;;     started yet can be skipped.
;;  3. When the operation is done, the other thread calls notify-task-done!,
;;     and Ragnarok ends the busy state: it either resumes the task, or
;;     finishes the deferred close if the task has gone.
;; Keyed by client, which is unique for each connection.
;; NOTE: Only abandoned? is read by other threads, so it's protected by
;;       *busy-mutex*. The rest is touched by the server thread only.

;; Deadlines use the monotonic internal clock, since current-time only has
;; 1-second resolution.
(define (deadline-after seconds)
  (+ (get-internal-real-time)
     (inexact->exact (round (* seconds internal-time-units-per-second)))))

(define (deadline-passed? deadline)
  (>= (get-internal-real-time) deadline))

(define-record-type busy
  (fields (mutable count)       ; in-flight operations
          (mutable deadline)    ; #f or the time to resume the task
          (mutable abandoned?)  ; the task has gone
          (mutable closing?)    ; the close of connection is deferred
          (mutable after)       ; thunks to call when it ends, see after-busy!
          (mutable cancels)))   ; thunks to skip the operations not started yet

(define *busy-mutex* (make-mutex))
(define *busy-tasks* (make-hash-table)) ; client -> busy

;; Server thread only. cancel is called when the task has to be closed: if the
;; operation hasn't started, it should be skipped, and notify-task-done! called
;; for it, so that the connection doesn't wait for its turn. Otherwise it does
;; nothing.
(define (task-busy-begin! client deadline cancel)
  (let ((b (hashq-ref *busy-tasks* client)))
    (cond
     (b (busy-count-set! b (1+ (busy-count b)))
        (busy-deadline-set! b deadline)
        (busy-cancels-set! b (cons cancel (busy-cancels b))))
     (else
      (hashq-set! *busy-tasks* client
                  (make-busy 1 deadline #f #f '() (list cancel)))))))

;; The number of connections whose close is deferred. They aren't in the
;; work-table any more, but each of them still has its fd and its operation, so
;; they count for server.maxconns.
(define *deferred-closes* 0)
(define (deferred-closes) *deferred-closes*)

(define (task-busy? client)
  (and (hashq-ref *busy-tasks* client) #t))

;; Safe to be called from any thread.
(define (task-abandoned? client)
  (with-mutex *busy-mutex*
    (and=> (hashq-ref *busy-tasks* client) busy-abandoned?)))

;; Server thread only. The task gives up waiting for an operation, since its
;; deadline has passed. The task goes on, and may begin another operation.
(define (task-stop-waiting! client)
  (and=> (hashq-ref *busy-tasks* client)
         (lambda (b) (busy-deadline-set! b #f))))

;; Server thread only. The task has gone. Its operations will be skipped if
;; they're not started.
(define (task-abandon! client)
  (and=> (hashq-ref *busy-tasks* client)
         (lambda (b)
           (with-mutex *busy-mutex*
             (busy-abandoned?-set! b #t))
           (busy-deadline-set! b #f))))

;; Server thread only. Called by remove-from-work-table! when the task is
;; closed while it's busy.
(define (defer-close! client)
  (let ((b (hashq-ref *busy-tasks* client))
        (fd (client-live-fd client)))
    (DEBUG "Defer closing busy client ~a~%" fd)
    (task-abandon! client)
    (unless (busy-closing? b)
      (busy-closing?-set! b #t)
      (set! *deferred-closes* (1+ *deferred-closes*)))
    ;; Keep the fd open so that its number can't be reused while the other
    ;; thread may still hold it, but shut the connection down now: the peer
    ;; sees the end of the response immediately, and the other thread gets
    ;; EPIPE if it's still writing, which ends it early.
    (false-if-exception (shutdown (car (unbox-type client)) 2))
    ;; Some close paths don't remove the fd from epoll. It must be removed,
    ;; otherwise its next event would be regarded as an orphan fd and closed.
    (when (and fd *server-epfd*)
      (false-if-exception (epoll-ctl *server-epfd* EPOLL_CTL_DEL fd #f)))
    (for-each (lambda (cancel) (cancel)) (busy-cancels b))))

;; Server thread only. Call thunk once no operation of client is running, or
;; at once if there's none now. It's for what an operation may still use
;; although the task has given up waiting for it.
;; The thunk mustn't block, nor suspend the task.
(define (after-busy! client thunk)
  (let ((b (hashq-ref *busy-tasks* client)))
    (if b
        (busy-after-set! b (cons thunk (busy-after b)))
        (thunk))))

;; In a runner thread it's a thunk which tells the state of that runner:
;; `pending', `given-up' if the task doesn't wait for it any more, or `done'.
;; It's #f in any other thread.
(define current-runner (make-parameter #f))

;; Server thread only. Called by Ragnarok on notify-task-done!.
;; Returns #t if the task is still alive and should be resumed.
(define (task-busy-end! client)
  (let ((b (hashq-ref *busy-tasks* client)))
    (cond
     ((not b) #t) ; not a busy operation, just a wake-up
     ((> (busy-count b) 1)
      (busy-count-set! b (1- (busy-count b)))
      (not (busy-closing? b)))
     (else
      (hashq-remove! *busy-tasks* client)
      (for-each (lambda (thunk) (call-and-log-error "after-busy!" thunk))
                (reverse (busy-after b)))
      (cond
       ((busy-closing? b)
        (DEBUG "Finish the deferred close of client ~a~%" (client-live-fd client))
        (set! *deferred-closes* (1- *deferred-closes*))
        (high-prio-task-remove! client)
        (let ((port (car (unbox-type client))))
          (false-if-exception (close port)))
        (run-close-hook! client)
        (task-release-held! client)
        #f)
       (else #t))))))

;; Server thread only. Returns the alive busy clients whose deadline has
;; passed. Their deadline is cleared, so each of them is returned only once.
(define (take-expired-busy-clients!)
  (hash-fold
   (lambda (client b acc)
     (let ((deadline (busy-deadline b)))
       (cond
        ((and deadline (not (busy-closing? b)) (deadline-passed? deadline))
         (busy-deadline-set! b #f)
         (cons client acc))
        (else acc))))
   '()
   *busy-tasks*))
;; =========== end Busy tasks ===========
;; ========== Timed watches ==========
;; Long-lived connections (e.g. WebSocket) need to be resumed by the server
;; at some time, even if the peer sends nothing:
;;  1. Idle connections: a connection is idle when its task has been waiting
;;     for the peer longer than its timeout. The task timeout is only checked
;;     when the task is resumed, so an idle task must be resumed by the server
;;     to get its 408 (then the protocol closes it, e.g. a WebSocket close
;;     1001).
;;  2. Periodic checks: the protocol needs to check something periodically
;;     within the task, e.g. whether the session of a WebSocket connection is
;;     still valid. The task is resumed, and the protocol does the check when
;;     it's resumed (e.g. in its read waiter). It must be done within the
;;     task, since the check may do I/O which has to suspend the task.
;; Lazy re-queue: a watch has one queue per period T, each item is
;; (client . time-enqueued). Items are enqueued in time order, so only the
;; head of each queue needs to be checked in each round. When an item is
;; due (enqueued T ago), the watch decides what to do with the task, and the
;; item is dropped, or enqueued again with the current time.
;; An item whose task has gone (or whose fd now belongs to another connection)
;; is just dropped, nothing has to be done when a connection is closed.
;; NOTE: A resumed task refreshes its touch-time (see serve-one-request), so a
;;       periodic check also defers the idle timeout of the connection.
;; NOTE: Only for the single-threaded server core (server.workers = 1).
;; NOTE: Server thread only.

(define (timed-watch! queues client period)
  (let ((q (or (hashv-ref queues period)
               (let ((q (new-queue)))
                 (hashv-set! queues period q)
                 q))))
    (queue-in! q (cons client (current-time)))))

;; decide: (client task) -> one of
;;  'take    return the client, drop the item
;;  'again   enqueue the item again
;;  'both    return the client, and enqueue the item again
(define (take-due! queues wt decide)
  (let ((now (current-time))
        (tasks (work-table-content wt)))
    (define (alive-task client)
      (let* ((fd (client-live-fd client))
             (task (and fd (hashv-ref tasks fd))))
        (and task (eq? (task-client task) client) task)))
    (hash-fold
     (lambda (period q acc)
       (let lp ((acc acc))
         (cond
          ((queue-empty? q) acc)
          ;; The head isn't due yet, neither is the rest.
          ((< (- now (cdr (queue-head q))) period) acc)
          (else
           (let* ((client (car (queue-out! q)))
                  (task (alive-task client)))
             (cond
              ((not task) (lp acc))
              (else
               (let ((d (decide client task)))
                 (when (memq d '(again both))
                   (queue-in! q (cons client now)))
                 (lp (if (memq d '(take both)) (cons client acc) acc))))))))))
     '()
     queues)))

(define *idle-queues* (make-hash-table)) ; timeout -> queue

;; Watch the task of client, timeout is its task timeout in seconds (> 0).
(define (idle-watch! client timeout)
  (timed-watch! *idle-queues* client timeout))

;; Returns the clients whose task is idle for its timeout. They're removed
;; from the watch: the resumed task is closed by its timeout.
(define (take-idle-expired! wt)
  (take-due! *idle-queues* wt
             (lambda (client task)
               ;; A busy task is waiting for the server, not idle.
               (if (and (not (task-busy? client)) (is-task-timeout? task))
                   'take
                   'again))))

;; The clients whose request is being waited for or read. The I/O deadlines are
;; for them, so the task timeout doesn't apply.
;; Weak, so a closed connection doesn't leak.
(define *reading-requests* (make-weak-key-hash-table))

(define (request-read-begin! client)
  (hashq-set! *reading-requests* client #t))

(define (request-read-end! client)
  (hashq-remove! *reading-requests* client))

(define (reading-request? client)
  (hashq-ref *reading-requests* client))

(define *recheck-queues* (make-hash-table)) ; period -> queue

;; Resume the task of client every period seconds (> 0), until it's closed.
(define (recheck-watch! client period)
  (timed-watch! *recheck-queues* client period))

;; Returns the clients whose periodic check is due.
(define (take-recheck-due! wt)
  (take-due! *recheck-queues* wt
             (lambda (client task)
               ;; A busy task isn't waiting in the protocol, it can't do the
               ;; check. Try again in the next period.
               (if (task-busy? client) 'again 'both))))
;; I/O deadlines
;; The task of a client must have done the I/O it's waiting for (e.g. reading
;; the head of a request, or writing a response the peer doesn't read) before
;; its deadline, otherwise it's resumed to get its timeout, even if nothing
;; happens on the socket. Unlike the task timeout, it's not refreshed by every
;; byte, so a slow peer can't hold the connection by sending or reading a
;; byte now and then.
;; The deadlines use the monotonic clock, and are checked in each round of
;; the main loop, so a passed deadline is taken within server.polltimeout.
;; There's a queue of (client . deadline) for each timeout (e.g.
;; server.readtimeout, server.writetimeout): a deadline is always set to now
;; + its timeout, so the items of a queue are enqueued in the order of their
;; deadlines, and only the head of each queue needs to be checked. The cost
;; of a round is the number of due items, not the number of connections.
;; A deadline may be moved, e.g. for the next request of a kept-alive
;; connection, or while the body is coming. It isn't enqueued again each
;; time: a new item is enqueued only if the deadline is earlier than the last
;; item of the client, or later by *io-deadline-step* or more, so a body
;; coming in small pieces doesn't flood the queue. When an older item is due
;; and the deadline has moved less than that, the item is enqueued again with
;; the deadline. So a deadline is taken at most *io-deadline-step* late.
;; NOTE: Server thread only.
(define *io-deadline-queues* (make-hash-table)) ; seconds -> queue
;; client -> (deadline . queued): deadline is #f once it's cleared, queued is
;; the deadline of the last item of the client in a queue, #f if none.
;; Weak, so a closed connection doesn't leak.
(define *io-deadlines* (make-weak-key-hash-table))
(define *io-deadline-step* internal-time-units-per-second)

(define (io-deadline-queue seconds)
  (or (hashv-ref *io-deadline-queues* seconds)
      (let ((q (new-queue)))
        (hashv-set! *io-deadline-queues* seconds q)
        q)))

(define (enqueue-io-deadline! q client entry deadline)
  (set-cdr! entry deadline)
  (queue-in! q (cons client deadline)))

;; Set the deadline of client to seconds (> 0) from now, or move it.
(define (io-deadline-set! client seconds)
  (let ((deadline (deadline-after seconds))
        (entry (or (hashq-ref *io-deadlines* client)
                   (let ((e (cons #f #f)))
                     (hashq-set! *io-deadlines* client e)
                     e))))
    (set-car! entry deadline)
    (let ((queued (cdr entry)))
      (when (or (not queued)
                ;; It's earlier, e.g. a shorter timeout than the last one.
                (< deadline queued)
                (>= (- deadline queued) *io-deadline-step*))
        (enqueue-io-deadline! (io-deadline-queue seconds) client entry
                              deadline)))))

(define (io-deadline-clear! client)
  (and=> (hashq-ref *io-deadlines* client)
         (lambda (entry) (set-car! entry #f))))

(define (io-deadline-passed? client)
  (let ((entry (hashq-ref *io-deadlines* client)))
    (and entry (car entry) (deadline-passed? (car entry)))))

;; Returns the clients whose I/O deadline has passed.
(define (take-io-deadline-due! wt)
  (define tasks (work-table-content wt))
  (define (alive? client)
    (let* ((fd (client-live-fd client))
           (task (and fd (hashv-ref tasks fd))))
      (and task (eq? (task-client task) client))))
  (define (take-from q acc)
    (if (or (queue-empty? q)
            (not (deadline-passed? (cdr (queue-head q)))))
        acc
        (let* ((item (queue-out! q))
               (client (car item))
               (due (cdr item))
               (entry (hashq-ref *io-deadlines* client)))
          (cond
           ;; A newer item of the client is in a queue.
           ((or (not entry) (not (eqv? due (cdr entry))))
            (take-from q acc))
           ((not (alive? client))
            (hashq-remove! *io-deadlines* client)
            (take-from q acc))
           ((not (car entry))
            ;; Cleared, the next deadline enqueues a new item.
            (set-cdr! entry #f)
            (take-from q acc))
           ((task-busy? client)
            ;; A busy task isn't doing the I/O, check it again later.
            (enqueue-io-deadline!
             q client entry (+ (get-internal-real-time) *io-deadline-step*))
            (take-from q acc))
           ((deadline-passed? (car entry))
            (set-cdr! entry #f)
            (take-from q (cons client acc)))
           (else
            ;; Moved by less than *io-deadline-step*.
            (enqueue-io-deadline! q client entry (car entry))
            (take-from q acc))))))
  (hash-fold (lambda (seconds q acc) (take-from q acc)) '()
             *io-deadline-queues*))
;; =========== end Timed watches ===========

(define *high-prio-mutex* (make-mutex))
(define *high-prio-table* (make-hash-table))

(::define (high-prio-task-remove! client)
  (:anno: (ragnarok-client) -> ANY)
  (with-mutex
   *high-prio-mutex*
   (hash-remove! *high-prio-table* client)))

(::define (high-prio-task-add! client)
  (:anno: (ragnarok-client) -> ANY)
  (with-mutex
   *high-prio-mutex*
   (hash-set! *high-prio-table* client #t)))

(::define (is-high-prio-task? client)
  (:anno: (ragnarok-client) -> boolean)
  (hash-ref *high-prio-table* client))

(define-box-type ready-queue)

(define (new-ready-queue)
  (make-box-type ready-queue (new-queue)))

(::define (ready-queue-empty? rq)
  (:anno: (ready-queue) -> boolean)
  (queue-empty? (unbox-type rq)))

(define *ready-queue-mutex* (make-mutex))

(::define (ready-queue-in! rq v)
  (:anno: (ready-queue ragnarok-client) -> ready-queue)
  (with-mutex
   *ready-queue-mutex*
   (if (is-high-prio-task? v)
       (stack-push! (unbox-type rq) v)
       (queue-in! (unbox-type rq) v))))

(::define (ready-queue-out! rq)
  (:anno: (ready-queue) -> ANY)
  (with-mutex
   *ready-queue-mutex*
   (queue-out! (unbox-type rq))))

(::define (ready-queue-length rq)
  (:anno: (ready-queue) -> int)
  (with-mutex
   *ready-queue-mutex*
   (queue-length (unbox-type rq))))

(define (current-work-table server)
  (ragnarok-server-work-table server))

;; A table contains continuations
(define-record-type (work-table %make-work-table work-table?)
    (fields
     content ; the continuation
     mutex   ; a mutex for lock
     (mutable size))) ; the number of tasks in content, see work-table-size

(define (make-work-table content mutex)
  (%make-work-table content mutex (hash-count (const #t) content)))


;; NOTE: Any methods in protocol shouldn't be bound to Ragnarok.
;;       We have to make sure the developers could implement their
;;       own server-core.
(define-record-type ragnarok-protocol
  (fields name    ; the name of the protocol (in symbol)
          open    ;
          read    ; server -> client -> ANY
          write   ; server -> client -> response -> str/bv -> ANY
          close)) ; server -> client -> ANY

(define-record-type redirector
  (fields
   reader      ; the registered reader
   writer      ; the registered writer
   type        ; proxy or protocols based on websocket
   remote-port ; remote port or #f
   count       ; transfered bytes, maybe useful
   mutex))     ; a mutex for locking

;; A redirectors table holds all the redirectors as the value, and the
;; client port descriptor is the key.
;; NOTE: The redirector is reserved for connection layer protocols over the
;;       connection of a client, e.g. a tunnel from a WebSocket connection to
;;       a service port on the server ('redirect), or a transparent proxy
;;       ('proxy). Nothing registers a redirector for now: the application
;;       protocols of WebSocket are codecs, see (artanis websocket protocol),
;;       and #:websocket 'redirect and 'proxy aren't implemented yet.
(define (make-redirectors-table) (make-hash-table))

(::define (get-the-redirector-of-websocket server client)
  (:anno: (ragnarok-server ragnarok-client) -> redirector)
  (hash-ref
   (ragnarok-server-services server)
   client))

(define (register-redirector! server client reader writer type port)
  (hash-set! (ragnarok-server-services server)
             client
             (make-redirector
              reader
              writer
              type
              port
              0
              (make-mutex))))

(define (remove-redirector! server client)
  (hash-remove! (ragnarok-server-services server)
                client))

(define (is-proxy? redirector)
  (eq? (redirector-type redirector) 'proxy))

(define-record-type task
  (fields
   client ; connecting client: <port, opt>
   (mutable touch-time) ; refresh when the connectikon is handled each time
   (mutable timeout) ; timeout of task
   (mutable keepalive?) ; if keep it alive
   (mutable kont) ; delimited continuation
   (mutable prio))) ; priority

(define (is-task-timeout? task)
  (let ((start-time (task-touch-time task))
        (timeout (task-timeout task)))
    (if (zero? timeout)
        #f ; timeout = 0 means disable long live connection, then no timeout at all.
        (>= (- (current-time) start-time) timeout))))

(define (update-task-time! task)
  (task-touch-time-set! task (current-time)))

(define-box-type ragnarok-client)
(define (new-ragnarok-client v)
  (DEBUG "make ragnarok client ~a~%" v)
  (make-box-type ragnarok-client v))

(define (fd-closed? fd)
  (null? (fdes->ports fd)))

;; for emacs:
;; (put '::define 'scheme-indent-function 1)

;; NOTE: The remote connection wrapped in Guile socket port.
(::define (client-sockport c)
  (:anno: (ragnarok-client) -> socket-port)
  (DEBUG "client-sockport: ~a~%" (unbox-type c))
  (let ((port (car (unbox-type c))))
    (cond
     ((port-closed? port)
      (cond
       ((preparing-quit?) port)
       (else
        (throw 'artanis-err 410 client-sockport
               "The client was closed suddenly!"))))
     (else port))))

;; Return the fd of the client, or #f if its port has been closed. Unlike
;; client-sockport-descriptor, it never throws.
(define (client-live-fd c)
  (let ((port (car (unbox-type c))))
    (and (not (port-closed? port))
         (port->fdes port))))

(::define (client-sockport-descriptor c)
  (:anno: (ragnarok-client) -> int)
  (let ((port (client-sockport c)))
    (let ((sock-port (client-sockport c)))
      (and (not (port-closed? sock-port))
           (port->fdes sock-port)))))

(::define (client-details c)
  (:anno: (ragnarok-client) -> vector)
  (cdr (unbox-type c)))

(::define (client-fam c)
  (:anno: (ragnarok-client) -> int)
  (sockaddr:fam (client-details c)))

;; NOTE: It's actually sin_addr.s_addr, which is the remote IP.
(::define (client-addr c)
  (:anno: (ragnarok-client) -> int)
  (sockaddr:addr (client-details c)))

(::define (address->ip addr)
  (:anno: (int) -> string)
  (inet-ntop (get-family) addr))

(::define (client-ip c)
  (:anno: (ragnarok-client) -> string)
  (address->ip (client-addr c)))

;; NOTE: Different from listenning-port
;; NOTE: This is socket port, say, ip:port, don't be confused with Guile port.
(::define (client-connecting-port c)
  (:anno: (ragnarok-client) -> int)
  (sockaddr:port (client-details c)))

(::define (remove-from-work-table! wt client peer-shutdown?)
  (:anno: (work-table ragnarok-client boolean) -> ANY)
  (DEBUG "Removed task ~a~%" (client-sockport client))
  (let ((fd (client-sockport-descriptor client))
        (content (work-table-content wt)))
    (when (hashv-ref content fd)
      (work-table-size-set! wt (1- (work-table-size wt))))
    (hashv-remove! content fd))
  ;; Before the fd could be closed and reused.
  (unregister-proto! client)
  (cond
   ((task-busy? client)
    ;; Another thread may still use the port, see Busy tasks. The close hook
    ;; waits for it as well, see task-busy-end!.
    (defer-close! client))
   (else
    ;; NOTE: What's left in the buffer can't be sent if the peer has gone, then
    ;;       close throws.
    (catch #t
      (lambda () (close (client-sockport client)))
      (lambda e (DEBUG "Failed to close ~a: ~a~%" client e)))
    (run-close-hook! client)
    (task-release-held! client))))

;; The close hook of a connection is called once when the connection ends,
;; however it ends: normally, an error, the peer has gone, a timeout, ... It's
;; for what a task holds out of the connection, e.g. the upstream of a stream,
;; since a task may be dropped while it's suspended, then nothing in it runs
;; anymore, not even a dynamic-wind (which runs each time the task is
;; suspended anyway).
;; If the task is busy (e.g. waiting for a runner), the hook is called once
;; the runner is done, so it never races with the runner.
;; The hook is called in the server core, maybe out of the task: it mustn't
;; block, nor suspend the task.
;; Weak, so a hook never keeps a client.
(define *close-hooks* (make-weak-key-hash-table))

(define (client-close-hook-set! client thunk)
  (if thunk
      (hashq-set! *close-hooks* client thunk)
      (hashq-remove! *close-hooks* client)))

;; Call the close hook of client if any, once. An error of it is logged.
(define (run-close-hook! client)
  (let ((hook (hashq-ref *close-hooks* client)))
    (when hook
      (hashq-remove! *close-hooks* client)
      (call-and-log-error "The close hook of a connection" hook))))

(define (call-and-log-error who thunk)
  (catch #t
    thunk
    (lambda e
      (format (current-error-port) "~a failed: ~a~%" who e))))

;; ========== Held by a task ==========
;; What a task has borrowed from the server, e.g. a DB connection of the pool,
;; and has to give back. Usually the task does it. But a task which is dropped
;; while it's suspended never runs again: the peer has gone, a timeout, ...
;; So each of them is recorded with a thunk to give it back, which is called
;; when the connection of the client is closed. If the task is busy, it's
;; called once the runner is done, since the runner may still use it.
;;  - task-hold!: when it's borrowed.
;;  - task-unhold!: when it's given back, or when it's kept for longer than
;;    the task.
;;  - task-forget-held!: the request was answered as usual. What's left isn't
;;    the task's any more, it may have been handed over to someone else.
;;  - task-release-held!: the task was dropped, or the handler threw.
;; NOTE: The close hook can't be used for it, there's only one for each client,
;;       and it belongs to the user and to the body-stream.
;; NOTE: Server thread only.

(define *held* (make-weak-key-hash-table)) ; client -> ((obj . give-back) ...)

;; The client of the task running here, or #f: out of a task, or in a thread
;; created by a task, which inherits its parameters.
(define (task-client-here)
  (let ((client (current-client)))
    (and (ragnarok-client? client)
         (eq? (current-thread) *server-thread*)
         client)))

(define (task-hold! client obj give-back)
  (hashq-set! *held* client
              (acons obj give-back (hashq-ref *held* client '()))))

(define (task-unhold! client obj)
  (let ((rest (assq-remove! (hashq-ref *held* client '()) obj)))
    (if (null? rest)
        (hashq-remove! *held* client)
        (hashq-set! *held* client rest))))

(define (task-forget-held! client)
  (hashq-remove! *held* client))

;; Nothing is given back twice: it's forgotten first.
(define (task-release-held! client)
  (let ((held (hashq-ref *held* client '())))
    (task-forget-held! client)
    (for-each (lambda (h)
                (call-and-log-error "Giving back what a task held" (cdr h)))
              held)))

(::define (add-a-task-to-work-table! wt client task)
  (:anno: (work-table ragnarok-client task) -> ANY)
  (DEBUG "Add new task ~a == ~a~%"
         (client-sockport client) (client-sockport (task-client task)))
  (let ((fd (client-sockport-descriptor client))
        (content (work-table-content wt)))
    ;; A task is added again each time it's suspended.
    (unless (hashv-ref content fd)
      (work-table-size-set! wt (1+ (work-table-size wt))))
    (hashv-set! content fd task)))

(::define (get-task-from-work-table wt client)
  (:anno: (work-table ragnarok-client) -> task)
  (hashv-ref (work-table-content wt) (client-sockport-descriptor client)))

(::define (restore-working-client wt fd)
  (:anno: (work-table int) -> ragnarok-client)
  (and=> (hashv-ref (work-table-content wt) fd) task-client))

;; This is a table to record the protocol of a connection which is switched
;; from HTTP, e.g. WebSocket after the handshake. The key is the fd, the value
;; is (protocol . state), where state is the per-connection state owned by that
;; protocol.
;; NOTE: The entry is removed in remove-from-work-table!, every close path goes
;;       through it. So the entry can never survive its connection, otherwise
;;       a reused fd would be served by the wrong protocol.
;; NOTE: Only for the single-threaded server core (server.workers = 1).
(define *proto-conn-table* (make-hash-table))

;; Returns the protocol record, or #f for a plain HTTP connection.
(define (specified-proto? client)
  (and=> (hashv-ref *proto-conn-table* (client-sockport-descriptor client))
         car))

(define (proto-conn-state client)
  (and=> (hashv-ref *proto-conn-table* (client-sockport-descriptor client))
         cdr))

(define* (register-proto! client protoname #:optional (state #f))
  (let ((proto (lookup-protocol protoname)))
    (when (not proto)
      (throw 'artanis-err 500 'register-proto!
             "Protocol `~a' isn't registered!" protoname))
    (hashv-set! *proto-conn-table* (client-sockport-descriptor client)
                (cons proto state))))

(define (unregister-proto! client)
  (hashv-remove! *proto-conn-table* (client-sockport-descriptor client)))


;; NOTE: We need this null-task as a placeholder to let task scheduling loop
;;       work smoothly.
(define (the-null-task)
  (make-task
   #f
   #f
   "The null task client"
   #f
   (lambda () (DEBUG "A NULL-Task was called. The work table seems empty~%"))
   "The null task prio"))

;; NOTE: We can't put them in env.scm, since it uses things imported
;;       from utils.scm. But it's OK and it's better the keep them private.
;; NOTE: These parameters should only be used by these functions:
;;       1. request handler
;;          Since it's bound before calling the handler.
;;          It'll be exception when it's called outside the handler.
;;       2. call-with-abort
;;          These parameters will be unbound when it's aborted in to the
;;          scheduler. So we could use them to pass task/proto/server/client
;;          into the scheduler.
;;       3. (artanis route)
;;          It is used within the handler, so it's fine to use the parameters.
;;       4. All hooks related to request
;;          They are actually called within the handler.
(define current-task (make-parameter (the-null-task)))
(define current-proto (make-parameter (did-not-specify-parameter 'proto)))
(define current-server (make-parameter (did-not-specify-parameter 'server)))
(define current-client (make-parameter (did-not-specify-parameter 'client)))
