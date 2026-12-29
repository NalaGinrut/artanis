;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2013,2014,2015,2019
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

(define-module (artanis sendmail)
  #:use-module (artanis utils)
  #:use-module (artanis config)
  #:use-module (artanis mime)
  #:use-module (artanis security hash)
  #:use-module ((rnrs) #:select (define-record-type))
  #:use-module (ice-9 popen)
  #:use-module (srfi srfi-1)  ; any, list-tabulate
  #:use-module ((rnrs bytevectors) #:select (string->utf8))
  #:export (make-simple-mail-sender
            send-the-mail))

(define-record-type sendmail
  (fields
   account
   sender
   from
   to
   (mutable subject)
   (mutable message)
   (mutable headers)
   (mutable attachements)))

(::define (print-sendmail-record sm)
  (:anno: (sendmail) -> ANY)
  (call-with-output-string
   (lambda (port)
     (display "\n#<sendmail\n" port)
     (format port "   sender: ~a~%" (sendmail-sender sm))
     (format port "   account: ~a~%" (sendmail-account sm))
     (format port "   from: ~a~%" (sendmail-from sm))
     (format port "   to: ~a~%" (sendmail-to sm))
     (format port "   subject: ~a~%" (sendmail-subject sm))
     (format port "   message: <the message>...~%")
     (format port "   headers: ~a~%" (sendmail-headers sm))
     (format port "   attachements: <the data>...~%")
     (display " >\n" port))))

(define-syntax-rule (add-header! sm new-header)
  (let ((header (sendmail-headers sm)))
    (sendmail-headers-set! sm (cons new-header header))))

(define-syntax-rule (add-attachment! sm file-with-path)
  (if (not (file-exists? file-with-path))
      (throw 'artanis-err 500 add-attachment!
             "Can't find attachment file `~a'" file-with-path)
      (let* ((file (basename file-with-path))
             (bv (bv-cat file #f))
             (al (sendmail-attachements sm)))
        (sendmail-attachements-set! sm (cons (cons file bv) al)))))

;; ->  ; filename="a.png"
;; RFC 2231 for a name which isn't in ASCII.
(define (name-parameter key name)
  (let ((name (header-text "the name of an attachment" name)))
    (if (string-every (lambda (c) (< (char->integer c) 128)) name)
        (format #f "; ~a=\"~a\"" key
                (string-concatenate
                 (map (lambda (c)
                        (if (memv c '(#\" #\\)) (string #\\ c) (string c)))
                      (string->list name))))
        (format #f "; ~a*=UTF-8''~a" key (uri-encode name)))))

;; ENHANCE: do we need a customizable transfer encoding?
(define (dump-all-attachments port boundary sm)
  (for-each
   (lambda (att)
     (let ((filename (car att))
           (content (cdr att)))
       (format port "--~a~%" boundary)
       (format port "Content-Type: ~a~a~%" (guess-mime filename)
               (name-parameter "name" filename))
       (display "Content-Transfer-Encoding: base64\n" port)
       (format port "Content-Disposition: attachment~a~%"
               (name-parameter "filename" filename))
       (newline port)
       (display (nss:base64-encode content) port)
       (newline port)))
   (sendmail-attachements sm))
  (format port "--~a--~%" boundary))

;; A line break in a header would begin another header, or the message. And no
;; other control character is allowed there but the tab, see RFC 5322 2.2.
(define (header-text who value)
  (let ((str (object->string value display)))
    (if (string-any (lambda (c)
                      (and (not (char=? c #\tab))
                           (char-set-contains? char-set:iso-control c)))
                    str)
        (throw 'artanis-err 500 send-the-mail
               "Invalid control character in ~a of a mail: ~s" who str)
        str)))

(define (receiver sm)
  (let ((to (header-text "To" (sendmail-to sm))))
    (if (or (string-any (lambda (c) (not (char-whitespace? c))) to)
            (has-header? sm "Cc")
            (has-header? sm "Bcc"))
        to
        (throw 'artanis-err 500 send-the-mail "A mail has no receiver"))))

;; TODO: don't dump the header which exists in customed headers list
(define* (dump-headers port sm #:optional (which (const #t)))
  (for-each (lambda (p)
              (format port "~a: ~a~%"
                      (header-text "the name of a header" (car p))
                      (header-text (car p) (cdr p))))
            (filter which (sendmail-headers sm))))

(define (dump-address-and-subject port sm)
  (format port "From: ~a~%To: ~a~%Subject: ~a~%"
          (header-text "From" (sendmail-from sm))
          (receiver sm)
          (encode-header-value
           (header-text "Subject" (sendmail-subject sm)))))

(define (generate-boundary)
  (string-append "boundary-" (get-random-from-dev)))

;; These describe the message, not the whole mail.
(define (header-of-message? p)
  (member (string-downcase (object->string (car p) display))
          '("content-type" "content-transfer-encoding")))

(define (dump-as-attachments-mail sm)
  (define boundary (generate-boundary))
  (call-with-output-string
    (lambda (port)
      (dump-address-and-subject port sm)
      (display "MIME-Version: 1.0\n" port)
      (dump-headers port sm (negate header-of-message?))
      (format port "Content-Type: multipart/mixed; boundary=\"~a\"~%~%"
              boundary)
      (format port "--~a~%" boundary)
      (unless (has-header? sm "Content-Type")
        (display "Content-Type: text/html; charset=UTF-8\n" port))
      (unless (has-header? sm "Content-Transfer-Encoding")
        (display "Content-Transfer-Encoding: 8bit\n" port))
      (dump-headers port sm header-of-message?)
      (display "Content-Disposition: inline\n" port)
      (newline port)
      (display (sendmail-message sm) port)
      (newline port)
      (dump-all-attachments port boundary sm))))

;; Non-ASCII header values (e.g. a Chinese subject) must be sent as RFC
;; 2047 encoded-words, each at most 75 chars. Chunks of 10 characters are
;; at most 40 UTF-8 bytes -> 56 base64 chars + 12 for "=?UTF-8?B?...?=",
;; and splitting by character never cuts a UTF-8 sequence. Chunks are
;; joined with folding whitespace, which decoders drop between
;; encoded-words.
(define (encode-header-value s)
  (define (ascii? str)
    (string-every (lambda (c) (< (char->integer c) 128)) str))
  (define (b64 str)
    (string-delete (lambda (c) (memv c '(#\return #\newline)))
                   (nss:base64-encode (string->utf8 str))))
  (if (ascii? s)
      s
      (let* ((n (string-length s))
             (chunks (list-tabulate (quotient (+ n 9) 10)
                                    (lambda (i)
                                      (substring s (* i 10) (min n (* (+ i 1) 10)))))))
        (string-join (map (lambda (c) (string-append "=?UTF-8?B?" (b64 c) "?="))
                          chunks)
                     "\n "))))

(define (has-header? sm name)
  (any (lambda (p) (string-ci=? (object->string (car p) display) name))
       (sendmail-headers sm)))

;; NOTE: this used to write only From/To/Subject, silently dropping the
;;       headers passed with #:header (so a Content-Type: text/html never
;;       reached the recipient), and declared no charset at all. Custom
;;       headers are written now, and plain text UTF-8 is the default.
(define (dump-as-normal-mail sm)
  (call-with-output-string
   (lambda (port)
     (dump-address-and-subject port sm)
     (display "MIME-Version: 1.0\n" port)
     (dump-headers port sm)
     (unless (has-header? sm "Content-Type")
       (display "Content-Type: text/plain; charset=UTF-8\n" port))
     (unless (has-header? sm "Content-Transfer-Encoding")
       (display "Content-Transfer-Encoding: 8bit\n" port))
     (newline port)
     (display (sendmail-message sm) port)
     (newline port))))

(define (%send-the-mail sm t)
  (let* ((sender (sendmail-sender sm))
         (recipient (sendmail-to sm))
         (account (sendmail-account sm))
         (a-arg (or account
                    (format #f "-a ~a" account)
                    ""))
         (port (if account
                   (open-pipe* OPEN_WRITE sender "-a" account "-i" "-t")
                   (open-pipe* OPEN_WRITE sender "-i" "-t"))))
    ;; NOTE: the pipe otherwise uses the locale's encoding; under a C
    ;;       locale every non-ASCII character becomes `?'.
    (set-port-encoding! port "UTF-8")
    (display t port)
    (unless (zero? (status:exit-val (close-pipe port)))
      (throw 'artanis-err 500 %send-the-mail
             "Sendmail command failed: `~a'" sm))))

(define-syntax-rule (no-attachments? sm)
  (null? (sendmail-attachements sm)))

(define (send-the-mail sm)
  (when (not (sendmail? sm))
    (throw 'artanis-err 500 send-the-mail
           "Invalid sendmail object `~a'" sm))
  (let ((t (if (no-attachments? sm)
               (dump-as-normal-mail sm)
               (dump-as-attachments-mail sm))))
    (%send-the-mail sm t)))

;; TODO: maybe delay to send calling sender
(define* (make-simple-mail-sender from to
                                  #:key (sender (get-conf '(mail sender)))
                                  (account #f))
  ;; NOTE: Each mail is an object of its own, so that it has nothing of the one
  ;;       before.
  (lambda* (message #:key (attachements #f) (header #f) (subject #f))
    (if (string? message)
        (make-sendmail account sender from to (or subject "no subject")
                       message (or header '()) (or attachements '()))
        (throw 'artanis-err 500 make-simple-mail-sender
               "Invalid message format `~a', must be string!"
               message))))
