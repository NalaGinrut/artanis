;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2013,2014,2015,2016,2017,2019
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

(define-module (artanis tpl lexer)
  #:use-module (artanis tpl utils)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 receive)
  #:use-module (system base lalr)
  #:export (make-tpl-tokenizer
            debug-tpl-tokenizer))

(define sstart #\<)
(define ssend #\>)
(define smiddle #\%)
(define sshow #\=)
(define scmd #\@)

;; What stands between "<%" or "<%=" and "%>". A "%>" in a string or in a block
;; comment of Scheme doesn't end it, but it does in a line comment.
(define (get-the-code port)
  ;; in: 'string, 'line-comment, the depth of block comments, or #f
  (let lp ((ret '()) (in #f))
    (let* ((c (read-char port))
           (c2 (if (eof-object? c) c (peek-char port))))
      (define (next in) (lp (cons c ret) in))
      (define (next2 in) (lp (cons* (read-char port) c ret) in))
      (define (is? a b) (and (char=? c a) (eqv? c2 b)))
      (cond
       ((eof-object? c)
        (throw 'artanis-err 500 get-the-code
               "Invalid template text! No proper end sign!"))
       ((number? in)
        (cond
         ((is? #\# #\|) (next2 (1+ in)))
         ((is? #\| #\#) (next2 (if (= in 1) #f (1- in))))
         (else (next in))))
       ((and (not (eq? in 'string)) (is? smiddle ssend))
        (read-char port)
        (reverse-list->string ret))
       ((eq? in 'line-comment)
        (next (if (char=? c #\newline) #f in)))
       ((and (char=? c #\\) (char? c2))
        ;; NOTE: "\"" in a string, or #\" outside of it.
        (next2 in))
       ((char=? c #\") (next (if in #f 'string)))
       (in (next in))
       ((is? #\# #\|) (next2 1))
       ((is? #\# #\;) (next2 #f))
       ((char=? c #\;) (next 'line-comment))
       (else (next #f))))))

;; What stands behind "\" in HTML.
;; NOTE: HTML becomes a string of Scheme, so a "\" has to be written as "\\",
;;       and "\n" is a line break. Those which mean nothing in Scheme stay as
;;       they are, e.g. "\d" of a regexp in JS.
(define (read-escape port)
  ;; It needs N digits, and they have to be a character.
  (define (hex-escape c n)
    (let lp ((i 0) (digits '()))
      (let ((d (peek-char port)))
        (if (and (< i n) (char? d) (char-set-contains? char-set:hex-digit d))
            (lp (1+ i) (cons (read-char port) digits))
            (let* ((str (reverse-list->string digits))
                   (code (and (= i n) (string->number str 16))))
              (string-append
               (if (and code (or (< code #xd800) (< #xdfff code #x110000)))
                   "\\"
                   "\\\\")
               (string c) str))))))
  (let ((c (read-char port)))
    (cond
     ((eof-object? c) "\\\\")
     ((char=? c #\") "\\\\\\\"")
     ((memv c '(#\\ #\newline #\( #\| #\0 #\a #\b #\f #\n #\r #\t #\v))
      (string #\\ c))
     ((char=? c #\x) (hex-escape c 2))
     ((char=? c #\u) (hex-escape c 4))
     ((char=? c #\U) (hex-escape c 6))
     (else (unread-char c port) "\\\\"))))

;; Everything before the next "<%" or "<@", as code that shows it.
(define (get-the-html port)
  (let lp ((ret '()))
    (let ((c (read-char port)))
      (cond
       ((or (eof-object? c)
            (and (char=? c sstart)
                 (memv (peek-char port) (list smiddle scmd))))
        (unget-char1 c port)
        (string-append "(display \"" (string-concatenate-reverse ret) "\")"))
       ((char=? c #\") (lp (cons "\\\"" ret)))
       ((char=? c #\\) (lp (cons (read-escape port) ret)))
       (else (lp (cons (string c) ret)))))))

(define (next-token port)
  (let* ((c (read-char port))
         (c2 (if (eof-object? c) c (peek-char port))))
    (cond
     ((eof-object? c) '*eoi*)
     ((and (char=? c sstart) (eqv? c2 smiddle))
      (read-char port)
      (let ((type (cond
                   ((eqv? (peek-char port) sshow) (read-char port) 'disp-code)
                   (else 'code))))
        ;; NOTE: The code may end with a comment.
        (return port type (string-append (get-the-code port) "\n"))))
     ((and (char=? c sstart) (eqv? c2 scmd))
      (read-char port)
      (let ((cmd (string->symbol (read-delimited " \n\t" port))))
        (return port (if (eq? cmd 'include) 'include 'command)
                (cons cmd (get-the-code port)))))
     (else
      (unget-char1 c port)
      (return port 'html (get-the-html port))))))

(define (make-tpl-tokenizer port)
  (lambda ()
    (next-token port)))

(define* (make-token-checker tokenizer)
  (lambda* (src #:optional (mode 'slim))
    (let ((tokens (call-with-input-string src tokenizer)))
      (case mode
        ((slim) (map lexical-token-category tokens))
        ((all) tokens)
        (else (throw 'artanis-err 500 make-token-checker
                     "make-token-checker: wrong mode `~a'" mode))))))

(define (tpl-tokenizer port)
  (let lp ((out '()))
    (let ((tok (next-token port)))
      (if (eq? tok '*eoi*)
          (reverse! out)
          (lp (cons tok out))))))

(define (debug-tpl-tokenizer src)
  ((make-token-checker tpl-tokenizer) src))
