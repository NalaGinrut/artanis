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

(define-module (artanis fprm)
  #:use-module (artanis env)
  #:use-module (artanis utils)
  #:use-module (artanis config)
  #:use-module (artanis route)
  #:use-module (artanis ssql)
  #:use-module (artanis db)
  #:use-module (artanis logger)
  #:use-module (artanis irregex)
  #:use-module ((srfi srfi-1) #:renamer (symbol-prefix-proc 'srfi-1:))
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-11) ; for let-values
  #:use-module (srfi srfi-26)
  #:use-module (srfi srfi-45) ; for lazy
  #:use-module (ice-9 match)
  #:use-module (ice-9 format)
  #:export (map-table-from-DB
            make-table-getter
            make-table-setter
            make-table-builder
            make-table-dropper
            make-table-modifier
            make-table-indexer
            fprm->string
            with-transaction
            query-result-ref)
  ;; NOTE:
  ;; We re-export these symbols so that users may use FPRM to handle DB
  ;; independently, without using the web-framework.
  #:re-export (->sql
               where
               /or
               /and))

;; This is Functional Programming Relational Mapping.
;; It's named as this because ... (I'll continue later)

(define (->0 n m)
  (format #f "~a ~{~a~^ ~}" n m))
(define (->1 n m)
  (format #f "~a(~a) ~{~a~^ ~}" n (car m) (cdr m)))
(define (->0/1 n m)
  (if (pair? m) (->1 n m) (->0 n m)))
(define (->2 n m)
  (format #f "~a(~a,~a) ~{~a~^ ~}" n (car m) (cadr m) (cddr m)))
(define (->n n m)
  (format #f "~a(~{'~a'~^,~}) ~{~a~^ ~}" n (car m) (cdr m)))

(define (float-args-is-valid? args)
  (if (< (length args) 2)
      #f
      (let ((i (car args))
            (f (cadr args)))
        (and (positive-integer? i)
             (positive-integer? f)))))

(define sql-to-string? (make-parameter #f))

(define (->mysql-type name . args)
  (case name
    ;; Text types:

    ;; CHAR(size) Holds a fixed length string (can contain letters, numbers, and special characters).
    ;; The fixed size is specified in parenthesis. Can store up to 255 characters
    ((char) (->1 name args))
    ((tinytext) (->0 name args)) ; TINYTEXT Holds a string with a maximum length of 255 characters
    ((text) (->0 name args)) ; TEXT Holds a string with a maximum length of 65,535 characters
    ((blob) (->0 name args)) ; BLOB For BLOBs (Binary Large OBjects). Holds up to 65,535 bytes of data
    ((mediumtext) (->0 name args)) ; MEDIUMTEXT Holds a string with a maximum length of 16,777,215 characters
    ((mediumblob) (->0 name args)) ; MEDIUMBLOB For BLOBs (Binary Large OBjects). Holds up to 16,777,215 bytes of data
    ((longtext) (->0 name args)) ; LONGTEXT Holds a string with a maximum length of 4,294,967,295 characters
    ((longblob) (->0 name args)) ; LONGBLOB For BLOBs (Binary Large OBjects). Holds up to 4,294,967,295 bytes of data
    ;; ENUM(x,y,z,etc.) Let you enter a list of possible values. You can list up to 65535 values in an ENUM list.
    ;; If a value is inserted that is not in the list, a blank value will be inserted.
    ;; NOTE: The values are sorted in the order you enter them.
    ;; You enter the possible values in this format: ENUM('X','Y','Z')
    ((enum) (->n name args))
    ;; SET Similar to ENUM except that SET may contain up to 64 list items and can store more than one choice
    ((set) (->n name args))

    ;; Number types:

    ;; TINYINT(size) -128 to 127 normal. 0 to 255 UNSIGNED*.
    ;; The maximum number of digits may be specified in parenthesis
    ((tinyint) (->0/1 name args))
    ;; SMALLINT(size) -32768 to 32767 normal. 0 to 65535 UNSIGNED*.
    ;; The maximum number of digits may be specified in parenthesis
    ((smallint) (->0/1 name args))
    ;; MEDIUMINT(size) -8388608 to 8388607 normal. 0 to 16777215 UNSIGNED*.
    ;; The maximum number of digits may be specified in parenthesis
    ((mediumint) (->1 name args))
    ;; INT(size) -2147483648 to 2147483647 normal. 0 to 4294967295 UNSIGNED*.
    ;; The maximum number of digits may be specified in parenthesis
    ((int) (->1 name args))
    ;; BIGINT(size) -9223372036854775808 to 9223372036854775807 normal.
    ;; 0 to 18446744073709551615 UNSIGNED*. The maximum number of digits may be specified in parenthesis
    ((bigint) (->1 name args))
    ;; FLOAT(size,d) A small number with a floating decimal point.
    ;; The maximum number of digits may be specified in the size parameter.
    ;; The maximum number of digits to the right of the decimal point is specified in the d parameter
    ((float)
     (if (float-args-is-valid? args)
         (->2 name args)
         (throw 'artanis-err 500 ->mysql-type
                "Invalid definition: `~a'" (->2 name args))))
    ;; DOUBLE(size,d) A large number with a floating decimal point.
    ;; The maximum number of digits may be specified in the size parameter.
    ;; The maximum number of digits to the right of the decimal point is specified in the d parameter
    ((double)
     (if (float-args-is-valid? args)
         (->2 name args)
         (throw 'artanis-err 500 ->mysql-type
                "Invalid definition: `~a'" (->2 name args))))
    ;; DECIMAL(size,d) A DOUBLE stored as a string , allowing for a fixed decimal point.
    ;; The maximum number of digits may be specified in the size parameter.
    ;; The maximum number of digits to the right of the decimal point is specified in the d parameter
    ;; NOTE: The integer types have an extra option called UNSIGNED.
    ;;       Normally, the integer goes from an negative to positive value.
    ;;       Adding the UNSIGNED attribute will move that range up so it starts at zero instead of a
    ;;       negative number.
    ((decimal) (->2 name args))

    ;; Date types:

    ;; DATE() A date. Format: YYYY-MM-DD
    ;; NOTE: The supported range is from '1000-01-01' to '9999-12-31'
    ((date) (->0 name args))
    ;; DATETIME() *A date and time combination. Format: YYYY-MM-DD HH:MM:SS
    ;; NOTE: The supported range is from '1000-01-01 00:00:00' to '9999-12-31 23:59:59'
    ((datetime) (->0 name args))
    ;; TIMESTAMP() *A timestamp. TIMESTAMP values are stored as the number of seconds since the
    ;; Unix epoch ('1970-01-01 00:00:00' UTC). Format: YYYY-MM-DD HH:MM:SS
    ;; NOTE: The supported range is from '1970-01-01 00:00:01' UTC to '2038-01-09 03:14:07' UTC
    ((timestamp) (->0 name args))
    ;; TIME() A time. Format: HH:MM:SS
    ;; NOTE: The supported range is from '-838:59:59' to '838:59:59'
    ((time) (->0 name args))
    ;; YEAR() A year in two-digit or four-digit format.
    ;; NOTE: Values allowed in four-digit format: 1901 to 2155.
    ;;       Values allowed in two-digit format: 70 to 69, representing years from 1970 to 2069
    ((boolean) (->0 name args))  ; BOOLEAN Stores TRUE or FALSE values
    ((year) (->0 name args))

    ;; JSON Type (MySQL 5.7+): native JSON column type, validated on
    ;; write and stored in an optimized binary form.
    ((json) (->0 name args))

    (else (throw 'artanis-err 500 ->mysql-type "Invalid type name `~a'" name))))

(define (->postgresql-type name . args)
  (case name
    ;; Boolean Type
    ((boolean) (->0 name args)) ; BOOLEAN Stores TRUE or FALSE values

    ;; Numeric Types
    ((bigserial) (->0 name args)) ;  bigserial 8 bytes large autoincrementing integer 1 to 9223372036854775807
    ((int) (->0 name args))

    ;; Character Types

    ;; char for 1 byte single-byte internal type
    ((char) (if (null? args) (->0 name args) (->1 name args)))
    ((name) (->0 name args)) ; 64 bytes internal type for object names
    ((text) (->0 name args)) ; variable-length string, no length limit


    ;; 8 bytes currency amount
    ;; -92233720368547758.08 to +92233720368547758.07
    ((money) (->0 name args))

    ;; bytea 1 or 4 bytes plus the actual binary string
    ;; variable-length binary string
    ((bytea) (->0 name args))

    ;; Geometric Types
    ;; FIXME: personally, I don't think it's worth to support this...
    ;; point 16 bytes Point on a plane (x,y)
    ((point) (->0 name args))
    ;; line 32 bytes Infinite line (not fully implemented) ((x1,y1),(x2,y2))
    ((line) (->0 name args))
    ;; lseg 32 bytes Finite line segment ((x1,y1),(x2,y2))
    ((lseg) (->0 name args))
    ;; box 32 bytes Rectangular box ((x1,y1),(x2,y2))
    ((box) (->0 name args))
    ;; path 16+16n bytes Closed path (similar to polygon) ((x1,y1),...)
    ((path) (->0 name args))
    ;; polygon 40+16n bytes Polygon (similar to closed path) ((x1,y1),...)
    ((polygon) (->0 name args))
    ;; circle 24 bytes Circle <(x,y),r> (center point and radius)
    ((circle) (->0 name args))

    ;; Network Address Types
    ;; cidr 7 or 19 bytes IPv4 and IPv6 networks
    ((cidr) (->0 name args))
    ;; inet 7 or 19 bytes IPv4 and IPv6 hosts and networks
    ((inet) (->0 name args))
    ;; macaddr 6 bytes MAC addresses
    ((macaddr) (->0 name args))

    ;; Bit String Types
    ;; Bit strings are strings of 1's and 0's.
    ;; They can be used to store or visualize bit masks.
    ;; There are two SQL bit types: bit(n) and bit varying(n),
    ;; where n is a positive integer.
    ((bit) (->1 name args))
    ((bit-varying) (->1 name args))

    ;; Text Search Types
    ;; TODO: do we really need this?

    ;; UUID Type
    ;; TODO: do we really need this?

    ;; XML Type
    ;; TODO: do we really need this?

    ;; Arrays Type
    ;; TODO: complicated, but maybe needed.

    ;; Composite Types
    ;; TODO: do we really need this?

    ;; JSON Types
    ;; json stores an exact copy of the input text; jsonb stores it in a
    ;; decomposed binary format (slightly slower to input, faster to
    ;; process, supports indexing) -- jsonb is almost always the right
    ;; default choice, json is kept for cases that need exact textual
    ;; round-tripping.
    ((json) (->0 name args))
    ((jsonb) (->0 name args))

    ;; pgvector extension type. With no args: bare `vector`, unconstrained
    ;; dimension -- storage only, dimension checked at the application
    ;; layer instead of the DB schema, so an embedding-model change never
    ;; needs a column migration. With a size arg: `vector(N)`, a fixed
    ;; dimension, which also enables ANN indexes (ivfflat/hnsw) later if
    ;; retrieval volume ever grows enough to need one.
    ;; Requires `CREATE EXTENSION IF NOT EXISTS vector;` to have been run
    ;; on the target database already -- this layer only emits the column
    ;; type, it doesn't install the extension.
    ((vector) (if (null? args) (->0 name args) (->1 name args)))

    (else (throw 'artanis-err 500 ->postgresql-type "Invalid type name `~a'" name))))

(define (->sql-general-type name . args)
  (case name
    ((character) (->1 name args)) ; CHARACTER(n) Character string. Fixed-length n
    ((varchar) (->1 name args)) ; VARCHAR(n)
    ;; CHARACTER VARYING(n) Character string. Variable length. Maximum length n
    ((char-var) (->1 "character varying" args))
    ((binary) (->1 name args)) ; BINARY(n) Binary string. Fixed-length n
    ((varbinary) (->1 name args)) ; VARBINARY(n)
    ;; Binary VARYING(n) Binary string. Variable length. Maximum length n
    ((binary-var) (->1 "binary varying" args))
    ((smallint) (->0 name args)) ; SMALLINT Integer numerical (no decimal). Precision 5
    ;; INTEGER(p) Integer numerical (no decimal). Precision p
    ;; or
    ;; INTEGER Integer numerical (no decimal). Precision 10
    ((integer) (if (null? args) (->0 name args) (->1 name args)))
    ((bigint) (->0 name args)) ; BIGINT Integer numerical (no decimal). Precision 19
    ;; DECIMAL(p,s) Exact numerical, precision p, scale s.
    ;; Example: decimal(5,2) is a number that has 3 digits before the decimal and 2 digits after the decimal
    ((decimal) (->2 name args))
    ((numeric) (->2 name args)) ; NUMERIC(p,s) Exact numerical, precision p, scale s. (Same as DECIMAL)
    ;; FLOAT(p) Approximate numerical, mantissa precision p. A floating number in base 10 exponential notation.
    ;; The size argument for this type consists of a single number specifying the minimum precision
    ((float)
     (cond
      ((null? args) (->0 name args))
      ((float-args-is-valid? args) #f) ; trigger DBD specific float definition
      (else (->1 name args))))
    ((real) (->0 name args)) ; REAL Approximate numerical, mantissa precision 7
    ;; DOUBLE PRECISION Approximate numerical, mantissa precision 16
    ((double-precision) (->0 "double precision" args))
    ((date) (->0 name args)) ; DATE Stores year, month, and day values
    ((time) (->0 name args)) ; TIME Stores hour, minute, and second values
    ((timestamp) (->0 name args)) ; TIMESTAMP Stores year, month, day, hour, minute, and second values
    ;; INTERVAL Composed of a number of integer fields, representing a period of time,
    ;; depending on the type of interval
    ((interval) (->0 name args))
    ((array) (->0 name args)) ; ARRAY A set-length and ordered collection of elements
    ((multiset) (->0 name args)) ; MULTISET A variable-length and unordered collection of elements
    ((xml) (->0 name args)) ; XML Stores XML data
    ((serial) (->0 name args)) ; serial 4 bytes autoincrementing integer 1 to 2147483647
    (else #f)))

(define-syntax-rule (->symbol x)
  (cond
   ((string? x) (string->symbol x))
   ((symbol? x) x)
   (else (throw 'artanis-err 500 '->symbol "Invalid type!" x))))

;; (map (lambda (x) (->sql-type (cdr x)))
;;      '((name varchar 10) (age int 5) (email varchar 255)))
;; ==> ("varchar(10)" "int(5)" "varchar(255)")
(define (->sql-type name-and-args)
  (or (apply ->sql-general-type name-and-args)
      (apply (case (get-conf '(db dbd))
               ((mysql) ->mysql-type)
               ((postgresql) ->postgresql-type)
               (else (throw 'artanis-err 500 ->sql-type
                            "Unsupported DBD `~a'!" (get-conf '(db dbd)))))
             name-and-args)))

(define (make-table-dropper rc/conn)
  (define conn (get-conn-from-rc/conn rc/conn make-table-dropper))
  (lambda* (name #:key (dump #f))
    (let-values (((sql params) (->sql drop table if exists name)))
      (cond
       ((not dump) (DB-query conn sql #:params params))
       (else (values sql params))))))

(define *exception-opts*
  '(#:no-edit #:default #:comment #:storage #:unsigned))
(define (is-exception-opt? x)
  (memq x *exception-opts*))

(define (opt:mysql-default opts)
  (format #f "DEFAULT ~s"
          (kw-arg-ref opts #:default)))

(define (opt:psql-default opts)
  (format #f "DEFAULT ~s"
          (kw-arg-ref opts #:default)))

(define (opt:mysql-comment opts)
  (format #f "COMMENT ~s"
          (kw-arg-ref opts #:comment)))

(define (opt:mysql-storage opts)
  (format #f "STORAGE ~s"
          (kw-arg-ref opts #:storage)))

;; Canonical opts and their per-DBD SQL output.
;; Value can be:
;;   string   — emit as-is
;;   #f       — silently ignore (not applicable for this DBD)
;;   'error   — throw, this opt is explicitly unsupported
;;   proc     — called with (opts) to produce a string (for value-carrying opts)
;;
(define *opts-table*
  ;;  keyword         mysql                    postgresql           sqlite3
  `((#:not-null       "NOT NULL"               "NOT NULL"           "NOT NULL")
    (#:null           "NULL"                   "NULL"                   "NULL")
    (#:default        ,opt:mysql-default       ,opt:psql-default     "DEFAULT")
    (#:unique         "UNIQUE"                 "UNIQUE"               "UNIQUE")
    (#:unique-key     "UNIQUE KEY"             #f                       'error)
    (#:primary-key    "PRIMARY KEY"            "PRIMARY KEY"     "PRIMARY KEY")
    (#:key            "KEY"                    #f                       'error)
    (#:auto-increment "AUTO_INCREMENT"         #f              "AUTOINCREMENT")
    (#:auto-now       "DEFAULT CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP"
                      'error
                      'error)
    (#:auto-now-once  "DEFAULT CURRENT_TIMESTAMP"
                      "DEFAULT CURRENT_TIMESTAMP"
                      "DEFAULT CURRENT_TIMESTAMP")
    (#:comment        ,opt:mysql-comment       #f                           #f)
    (#:column-format  "COLUMN_FORMAT"          #f                           #f)
    (#:storage        ,opt:mysql-storage       #f                           #f)
    (#:ref-def        "reference_definition"   "REFERENCES"                 #f)
    (#:signed         "SIGNED"                 #f                           #f)
    (#:unsigned       "UNSIGNED"               #f                           #f)
    (#:zerofill       "ZEROFILL"               #f                           #f)
    (#:no-edit        #f                       #f                           #f)
    ))

(define *dbd-col-index*
  '((mysql . 1) (postgresql . 2) (sqlite3 . 3)))

(define (->unified-opts x opts)
  (let* ((dbd (get-conf '(db dbd)))
         (col (assq-ref *dbd-col-index* dbd))
         (row (assq x *opts-table*)))
    (cond
     ((not row)
      (if (keyword? x)
          (throw 'artanis-err 500 ->unified-opts
                 "Unknown opt `~a' for ~a table definition!" x dbd)
          ""))
     (else
      (let ((entry (list-ref row col)))
        (cond
         ((string? entry) entry)
         ((not entry) "")
         ((eq? entry 'error)
          (throw 'artanis-err 500 ->unified-opts
                 "Opt `~a' is not supported in ~a!" x dbd))
         ((procedure? entry) (entry opts))
         (else
          (throw 'artanis-err 500 ->unified-opts
                 "BUG: invalid entry ~a in *opts-table*" entry))))))))

(define *table-builder-opts-handler*
  `((mysql      . ,->unified-opts)
    (postgresql . ,->unified-opts)
    (sqlite3    . ,->unified-opts)))

(define (get-table-builder-opts-handler)
  (assoc-ref *table-builder-opts-handler* (get-conf '(db dbd))))

;; Render the option list of one column definition - e.g. (#:not-null #:maxlen 64)
;; - into its SQL suffix. It lives outside `make-table-builder' so that
;; `column-def->col+type' below shares it: a column added to an existing table
;; must be typed exactly like a column created together with the table.
(define (column-opts->sql opts)
  (let ((h (get-table-builder-opts-handler)))
    (string-join
     (srfi-1:fold-right
      (lambda (x p)
        (let ((o (h x opts)))
          (cons o p)))
      '() opts)
     " ")))

;; A parsed FPRM column definition - the `(name type-arg ... (opts ...))' shape
;; that `parse-raw-fields' produces - split into a `(name . "TYPE opts")' pair,
;; with the type rendered by `->sql-type'. `make-table-builder' uses it for the
;; columns of a CREATE TABLE; the migration `add-column' helper reuses it for
;; ALTER TABLE ... ADD, so both paths emit identical column types.
(define (column-def->col+type x)
  (match x
    ((types ... (opts ...))
     (cons (car types)
           (format #f "~a ~a" (->sql-type (cdr types))
                   (if (null? opts) "" (column-opts->sql opts)))))
    ((types ...) (cons (car types) (->sql-type (cdr types))))
    (else (throw 'artanis-err 500 column-def->col+type
                 "Invalid definition of the table `~a'!" x))))

;; NOTE:
;; 1. Use primiary-keys for specifying primary keys, don't specify it in defs directly.
;;    Because we're not going to support foreign keys, so we need to record keys in closures for sync.
;; 2. But, in FPRM, any state should be IMMUTABLE.
;; 3. SOLUTION: use a access-hook for specified table mapping, but there'd be a fine way to avoid
;;              write sql directly each time.
(define* (make-table-builder rc/conn)
  (define conn (get-conn-from-rc/conn rc/conn make-table-builder))
  (define (table-drop! tname)
    (call-with-values
        (lambda ()
          (->sql drop table if exists tname))
      (lambda (sql params)
        (DB-query conn sql #:params params))))
  (define (->constrains cexps)
    (string-join
     (map (lambda (cexp) (format #f "~a(~{~a~^,~})" (car cexp) (cdr cexp)))
          cexps)
     ", "))
  (define (->indexes index-exps)
    (string-join
     (map (lambda (iexp)
            (match iexp
              ((#:unique name columns ...)
               (format #f "UNIQUE INDEX ~a (~{~a~^,~})" name columns))
              ((name columns ...)
               (format #f "INDEX ~a (~{~a~^,~})" name columns))
              (else (throw 'artanis-err 500 ->indexes
                           "Invalid index definition `~a'!" iexp))))
          index-exps)
     ", "))
  (define (->primary-keys kexps)
    (string-join
     (map (lambda (kexp)
            (format #f "PRIMARY KEY (~{~a~^,~})" kexp))
          kexps)
     ", "))
  (define (table-option? d)
    (and (pair? d) (memq (car d) '(:constrains :indexes :primary-keys)) #t))
  ;; Table option -> clause inside CREATE TABLE (...), or #f for none.
  (define (->table-option opt dbd)
    (match opt
      ((':constrains cexps ...) (->constrains cexps))
      ((':primary-keys kexps ...) (->primary-keys kexps))
      ;; MySQL is the only one accepting INDEX inline.
      ((':indexes iexps ...) (and (eq? dbd 'mysql) (->indexes iexps)))
      (else (throw 'artanis-err 500 ->table-option
                   "Invalid table option `~a'!" opt))))
  ;; :indexes -> separate CREATE [UNIQUE] INDEX statements (non-MySQL).
  ;; Index names are identifiers, not parameters, so they're checked with
  ;; verify-identifier like make-table-indexer does.
  (define (->separate-indexes tname opt)
    (match opt
      ((':indexes iexps ...)
       (map (lambda (iexp)
              (define (gen unique? name columns)
                (verify-identifier make-table-builder 'index-name name)
                (for-each (cut verify-identifier make-table-builder 'column <>)
                          columns)
                (format #f "create ~aindex if not exists ~a on ~a (~{~a~^,~});"
                        (if unique? "unique " "") name tname columns))
              (match iexp
                ((#:unique name columns ...) (gen #t name columns))
                ((name columns ...) (gen #f name columns))
                (else (throw 'artanis-err 500 ->separate-indexes
                             "Invalid index definition `~a'!" iexp))))
            iexps))
      (else '())))
  (define (->types x)
    (let ((ct (column-def->col+type x)))
      (format #f "~a ~a" (car ct) (cdr ct))))
  (define (gen-primary-keys primary-keys)
    (if (null? primary-keys)
        ""
        (format #f "PRIMARY KEY (~{~a~^,~})" primary-keys)))
  ;; TODO: We need a mechanism to sync tables constrained by foreign-keys, since some DB doesn't
  ;;       support foreign keys directly, so we have to provide it outside.
  ;; TODO: who to deal with constrained tables without foreign-keys in stateless?
  (lambda* (tname defs #:key (if-exists? #f) (engine (get-conf '(db engine)))
                  (dump #f) (primary-keys '()))
    (let* ((dbd (get-conf '(db dbd)))
           ;; NOTE: table options (:primary-keys/:constrains/:indexes) are
           ;;       split from the column definitions first. They used to go
           ;;       through ->types with the columns, where the first
           ;;       ->type/opts clause matched them as a column (so any
           ;;       model using them failed to create its table).
           (columns (srfi-1:remove table-option? defs))
           (options (srfi-1:filter table-option? defs))
           (types (map ->types columns))
           (inline-opts (srfi-1:filter-map (cut ->table-option <> dbd) options))
           (index-sqls (if (eq? dbd 'mysql)
                           '()
                           (srfi-1:append-map (cut ->separate-indexes tname <>)
                                              options)))
           (pks (gen-primary-keys primary-keys))
           (engine (if (eq? 'mysql dbd)
                       engine
                       "")))
      (let-values (((sql params)
                    (case if-exists?
                      ((overwrite drop)
                       (table-drop! tname)
                       (->sql create table tname `(,types ,inline-opts ,pks) engine))
                      ((ignore)
                       (->sql create table if not exists tname `(,types ,inline-opts ,pks) engine))
                      (else (->sql create table tname `(,types ,inline-opts ,pks) engine)))))
        (cond
         ((not dump)
          (DB-query conn sql #:params params)
          ;; PostgreSQL/SQLite3 have no inline INDEX in CREATE TABLE, so
          ;; indexes are created right after the table, only if it worked.
          (when (db-conn-success? conn)
            (for-each (lambda (isql) (DB-query conn isql)) index-sqls))
          (lambda cmd
            (match cmd
              ('(primary-keys) primary-keys)
              (`(add-primary-keys ,keys)
               (call-with-values
                   (lambda ()
                     (->sql alter table tname add primary key keys))
                 (lambda (sql params)
                   (DB-query conn sql #:params params))))
              ('(drop-primary-keys)
               (call-with-values
                   (lambda ()
                     (->sql alter table tname drop primary key))
                 (lambda (sql params)
                   (DB-query conn sql #:params params))))
              ;; TODO
              (_ (throw 'artanis-err 500 make-table-builder
                        "Invalid cmd `~a'!" cmd)))))
         (else sql))))))

(define (get-conn-from-rc/conn rc/conn fname)
  (cond
   ((current-dbconn) => identity)
   ((route-context? rc/conn) (DB-open rc/conn))
   ((<connection>? rc/conn) rc/conn)
   (else (throw 'artanis-err 500 fname
                "Invalid rc or conn `~a'!" rc/conn))))

;; make-table-setter could be mapped to UPDATE or INSERT, depends on condition.
;; Grammar:
;; UPDATE table_name
;;        SET column1=value1,column2=value2,...
;;        WHERE some_column=some_value;
;;
;; === When there's no conditions ===
;;
;; INSERT INTO table_name
;;        (column1, column1 ...) values (value1, value2 ...)
(define (make-table-setter rc/conn)
  (define (->kvp kargs)
    (let lp ((next kargs) (kvs '()) (w #f))
      (match next
        (((? keyword? k) v rest ...)
         (lp rest (cons (list (keyword->symbol k) v) kvs) w))
        (((? promise? wcond)) ; (delay (where #:name "nala"))
         (lp '() kvs wcond))
        (((? string? wcond)) ; (where #:name "nala")
         (lp '() kvs wcond))
        (() (values kvs w))
        (else (throw 'artanis-err 500 make-table-setter
                     "Invalid kargs `~a'" next)))))
  (define (->kv kvp) (srfi-1:unzip2 kvp))
  (lambda (tname . kargs)
    (let-values (((kvp wcond) (->kvp kargs)))
      (let-values (((sql params)
                    (if (not wcond)
                        (let-values (((k v) (->kv kvp)))
                          (->sql insert into tname k values v))
                        (with-new-statement
                          (let* ((kvp/ordered (reverse kvp))
                                 (flat (apply append
                                              (map (lambda (kv)
                                                     (list (symbol->keyword (car kv))
                                                           (cadr kv)))
                                                   kvp/ordered)))
                                 ;; NOTE: The placeholder counting is inside
                                 ;;       kv->bind-str.
                                 (set-str (kv->bind-str flat))
                                 (cnd (cond
                                       ((promise? wcond) (force wcond))
                                       (else wcond))))
                            (format #f "update ~a set ~a ~a;"
                                    tname set-str (string-trim-both cnd)))))))
        (let ((conn (get-conn-from-rc/conn rc/conn make-table-setter)))
          (if (sql-to-string?)
              (values sql params)
              (DB-query conn sql #:params params)))))))

(define max-foreach-limit (make-parameter 100))
(define max-columns-limit (make-parameter 64))

;; The hard limit of params:
;; * MySQL is 4096
;; * PostgreSQL is 65535
;; * SQLite3 is 999
;; But we set it to 200 for better performance and security.
;; If you really need more params, we suggest you to split your query into
;; several ones for batch processing.
(define max-params-limit (make-parameter 200))

;; It's better to batch your query with both #:ret and #:offset, instead of
;; using #:ret with a large number, which may cause performance issue.
(define max-ret-limit (make-parameter 10000))
(define max-offset-limit (make-parameter 1000000))

(define-syntax-rule (->string x)
  (cond
   ((string? x) x)
   ((symbol? x) (symbol->string x))
   (else (throw 'artanis-err 500 make-table-getter "Invalid identifier `~a'!" x))))

(define (verify-identifier proc who name)
  (unless (irregex-match '(+ (or alphanumeric #\_ #\. #\*)) (->string name))
    (throw 'artanis-err 500 make-table-getter
           "In ~a, ~a: unsafe SQL identifier rejected: `~a'" proc who name)))

(define (non-negative-integer? x)
  (when (not (number? x))
    (throw 'artanis-err 500 non-negative-integer?
           "Invalid non-negative integer `~a'!" x))
  (or (integer? x) (zero? x)))

(define (positive-integer? x)
  (when (not (number? x))
    (throw 'artanis-err 500 positive-integer?
           "Invalid positive integer `~a'!" x))
  (and (integer? x) (> x 0)))

(define (make-table-getter rc/conn)
  (define (->ret ret)
    (match ret
      ('top 1)
      ('all #f)
      ((? positive-integer? n)
       (when (> n (max-ret-limit))
         (throw 'artanis-err 500 make-table-getter
                "Invalid #:ret `~a', max is ~a" n (max-ret-limit)))
       n)
      (_ (throw 'artanis-err 500
                make-table-getter "Invalid #:ret `~a'" ret))))
  (define (->offset offset)
    (cond
     ((non-negative-integer? offset)
      (when (> offset (max-offset-limit))
        (throw 'artanis-err 500 make-table-getter
               "Invalid #:offset `~a', max is ~a" offset (max-offset-limit)))
      offset)
     (else
      (throw 'artanis-err 500
             make-table-getter "Invalid #:offset `~a'" offset))))
  (define (->group-by group-by)
    (match group-by
      ((? list? columns)
       (for-each (cut verify-identifier make-table-getter #:group-by <>)
                 columns)
       (format #f " group by ~{~a~^,~} " columns))
      (#f "")
      (_ (throw 'artanis-err 500
                make-table-getter "Invalid #:group-by `~a'" group-by))))
  (define (->order-by order-by)
    (match order-by
      ((columns ... (? (cut memq <> '(asc desc)) m))
       (for-each (cut verify-identifier make-table-getter #:order-by <>)
                 columns)
       (format #f " order by ~{~a~^,~} ~a " columns m))
      (#f "")
      (_ (throw 'artanis-err 500 make-table-getter "Invalid #:order-by `~a'" order-by))))
  (define (->mix columns functions)
    (when (> (length columns) (max-columns-limit))
      (throw 'artanis-err 500 make-table-getter
             "#:columns too large (~a), max is ~a"
             (length columns) (max-columns-limit)))
    (for-each (cut verify-identifier make-table-getter 'columns <>) columns)
    (for-each (lambda (f)
                (for-each
                 (cut verify-identifier make-table-getter 'functions <>)
                 (cdr f)))
              functions)
    `(,@columns ,@(map (lambda (f) (format #f "~a(~{~a~^,~})" (car f) (cdr f))) functions)))
  (define (->operand cnd)
    (if (string-prefix? " where " cnd)
        (string-append " where " (with-parentheses-for-and
                                  (string-drop cnd (string-length " where "))))
        cnd))
  (define (->foreach-clause cnd foreach)
    (match foreach
      (() cnd)
      ((column (? list? vals))
       (when (> (length vals) (max-foreach-limit))
         (throw 'artanis-err 500 make-table-getter
                "#:foreach list too large (~a), max is ~a; use array query instead"
                (length vals) (max-foreach-limit)))
       (verify-identifier make-table-getter #:foreach column)
       (let* ((prefix (if (string-null? cnd)
                          " where "
                          (string-append (->operand cnd) " and ")))
              (placeholders (map add-param! vals)))
         (format #f "~a ~a in (~{~a~^,~}) " prefix column placeholders)))
      (_ (throw 'artanis-err 500 make-table-getter
                "Invalid #:foreach `~a'" foreach))))
  (lambda* (tname #:key
                  (columns '(*))        ; get all (*) in default
                  (functions '())       ; put SQL functions here
                  ;; USAGE: #:functions ((funcname1 columns ...) (funcname2 columns ...) ...)
                  ;; e.g:  #:functions '((count Persons.Lastname))
                  ;; ==> count(Persons.Lastname)
                  (ret 'all)
                  ;; three modes for return results:
                  ;; 1. top; 2. all; 3. integer larger than 0
                  (offset #f)
                  ;; #:offset indicates the number of records to skip
                  (group-by #f)
                  ;; The GROUP BY statement is used in conjunction with the aggregate
                  ;; functions to group the result-set by one or more columns.
                  ;; GRAMMAR:
                  ;; SELECT column_name, aggregate_function(column_name)
                  ;;        FROM table_name
                  ;;        WHERE column_name operator value
                  ;;        GROUP BY column_name
                  (order-by #f)
                  ;; The ORDER BY keyword is used to sort the result-set by one or more columns.
                  ;; The ORDER BY keyword sorts the records in ascending order by default. To sort
                  ;; the records in a descending order, you can use the DESC keyword.
                  ;; GRAMMAR:
                  ;; SELECT column_name(s)
                  ;;        FROM table_name
                  ;;        ORDER BY column_name [ASC|DESC]
                  ;; NOTE: #:condition now accepts either a string (legacy, unsafe for user input)
                  ;;       or a promise (preferred: evaluated inside the parameterize context so
                  ;;       add-param! calls from (where ...) land in the correct param list).
                  ;; e.g:  #:condition (delay (where #:name "nala"))
                  (condition "")
                  (foreach '())
                  ;; #:foreach accepts an associative list according to this form:
                  ;; (column-name (val1 val2 val3 ...))
                  ;; for example:
                  ;; #:foreach '(city ("sz" "bj" "sh"))
                  ;; NOTE: This is useful to avoid N+1 query problem.
                  (dump #f)
                  ;; Dump SQL to a string as result, when #:dump set to #t, it won't do query operation.
                  (mode 'raw)
                  ;; The return value;
                  ;; 1. 'raw: returns all rows
                  ;; 2. 'getter: return a getter as a function
                  (cursor #f)
                  ;; cursor is #f or (cursor_name . number). Say, '(cur . 50)
                  ;; It will return a
                  ;; cursor generator for users convienience.
                  )
    ;; We have to check condition in case the use misuses it.
    (when (and (not (and (string? condition) (string-null? condition)))
               (not (promise? condition)))
      (throw 'artanis-err 500 make-table-getter
             "Invalid condition `~a', should be either a string or a promise! ~a"
             condition
             "Say, (delay (where #:name \"nala\")), you need srfi-45."))
    (verify-identifier make-table-getter 'tname tname)
    (call-with-values
        (lambda ()
          (with-new-statement
            (let* ((cnd (if (promise? condition) (force condition) condition))
                   (cnd+foreach (->foreach-clause cnd foreach))
                   (group-str (->group-by group-by))
                   (order-str (->order-by order-by))
                   (ret-val (and ret (->ret ret)))
                   (offset-val (and offset (->offset offset)))
                   (ret-str (if ret-val
                                (format #f " limit ~a " (add-param! ret-val))
                                ""))
                   (offset-str (if offset-val
                                   (format #f " offset ~a " (add-param! offset-val))
                                   ""))
                   (opts (string-concatenate
                          (list cnd+foreach group-str order-str ret-str offset-str)))
                   (col-str (format #f "~{~a~^,~}" (->mix columns functions))))
              (format #f "select ~a from ~a ~a;" col-str tname opts))))
      (lambda (sql params)
        (cond
         ((or dump (sql-to-string?)) (values sql params))
         (else
          (let ((conn (get-conn-from-rc/conn rc/conn make-table-getter)))
            (when cursor
              (let ((cursor-name (car cursor))
                    (cursor-size (cdr cursor)))
                (prepare-for-cursor conn cursor-name cursor-size)))
            (DB-query conn sql #:params params)
            (when (not (db-conn-success? conn))
              (DEBUG "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn))
              (throw 'artanis-err 500 make-table-getter
                     "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn)))
            (cond
             (cursor  ; if cursor is enabled, the mode will be ignored
              (let ((cursor-name (car cursor))
                    (cursor-size (cdr cursor)))
                (return-cursor-generator conn cursor-name cursor-size)))
             (else
              (let ((result (DB-get-all-rows conn)))
                (case mode
                  ((raw) result)
                  ((getter)
                   (lambda (k)
                     (and (not (null? result))
                          (assoc-ref (car result) k))))
                  (else (throw 'artanis-err 500 make-table-getter
                               "Invalid mode `~a'" mode)))))))))))))

(define (make-table-modifier rc/conn)
  (define (table-add tname coldef)
    ;; NOTE: `coldef' is a parsed FPRM column definition (the shape
    ;;       `parse-raw-fields' yields), not a pre-split name/type pair. It goes
    ;;       through `column-def->col+type' - the same renderer the CREATE TABLE
    ;;       path uses - so an added column is typed exactly like a column of a
    ;;       freshly created table.
    (let ((ct (column-def->col+type coldef)))
      (->sql alter table tname add (car ct) (cdr ct))))
  (define (table-drop tname col)
    (->sql alter table tname drop column col))
  (define (table-alter tname col t)
    (case (get-conf '(db dbd))
      ((mysql) (->sql alter table tname modify column col t))
      ((postgresql) (->sql alter table tname alter column col t))
      ((sqlite3) (throw 'artanis-err 500 table-alter
                        "SQLite3 doesn't support table modification!"))
      (else (throw 'artanis-err 500 table-alter " Unsupported DBD `~a'!"
                   (get-conf '(db dbd))))))
  (define (table-rename tname new)
    (case (get-conf '(db dbd))
      ((mysql) (->sql alter table tname rename new))
      ((postgresql sqlite3) (->sql alter table tname rename to new))
      (else (throw 'artanis-err 500 table-rename "Unsupported DBD `~a'!"
                   (get-conf '(db dbd))))))
  (define (column-drop tname cname)
    (case (get-conf '(db dbd))
      ((mysql postgresql sqlite3) (->sql alter table tname drop column cname))
      (else (throw 'artanis-err 500 column-drop
                   "Unsupported DBD!" (get-conf '(db dbd))))))
  (define (column-rename tname old new . type)
    (case (get-conf '(db dbd))
      ((mysql) (let ((t (car type))) (->sql alter table tname change column old new t)))
      ((postgresql sqlite3) (->sql alter table tname rename column old new))
      (else (throw 'artanis-err 500 column-rename
                   "Unsupported DBD `~a'!" (get-conf '(db dbd))))))
  (define (index-rename tname old new)
    (case (get-conf '(db dbd))
      ((mysql) (->sql alter table tname index old rename to new))
      ((postgresql) (->sql alter table tname index old rename to new))
      ((sqlite3) (throw 'artanis-err 500 index-rename
                        "SQLite3 doesn't support table column modification!"))
      (else (throw 'artanis-err 500 index-rename
                   "Unsupported DBD `~a'!" (get-conf '(db dbd))))))
  (define* (index-create index-name tname columns
                         #:key (unique? #f) (engine #f))
    (if unique?
        (->sql create unique index index-name on tname (columns) engine)
        (->sql create index index-name on tname (columns) engine)))
  (define (row-delete tname t)
    (->sql delete from tname t))
  (define (gen-sql tname op args)
    (case op
      ((add) (apply table-add tname args))
      ((drop) (apply table-drop tname args))
      ((column-drop) (apply column-drop tname args))
      ((alter) (apply table-alter tname args))
      ((rename) (apply table-rename tname args))
      ((column-rename) (apply column-rename tname args))
      ((index-create) (apply index-create args))
      ((index-rename) (apply index-rename args))
      ((row-delete) (apply row-delete tname args))
      (else (throw 'artanis-err 500 make-table-modifier
                   "Invalid op `~a'!" op))))
  (lambda (tname op . args)
    (let-values (((sql params) (gen-sql tname op args)))
      (let ((conn (get-conn-from-rc/conn rc/conn make-table-modifier)))
        (DB-query conn sql #:params params)))))

(define (make-table-counter rc/conn)
  (lambda* (tname #:key
                  (key "*")
                  (column "count")
                  (group-by #f)
                  ;; Lazy preferred: (delay (where #:status "active"))
                  (condition ""))
    ;; We have to check condition in case the use misuses it.
    (when (and (not (and (string? condition) (string-null? condition)))
               (not (promise? condition)))
      (throw 'artanis-err 500 make-table-getter
             "Invalid condition `~a', should be either a string or a promise! ~a"
             condition
             "Say, (delay (where #:name \"nala\")), you need srfi-45."))
    (verify-identifier make-table-counter 'tname tname)
    (verify-identifier make-table-counter #:key key)
    (verify-identifier make-table-counter #:column column)
    (when group-by
      (verify-identifier make-table-counter #:group-by group-by))
    (call-with-values
        (lambda ()
          (with-new-statement
            (let* ((cnd (if (promise? condition) (force condition) condition))
                   (group-str (if group-by
                                  (format #f " group by ~a " group-by)
                                  ""))
                   (select-prefix (if group-by
                                      (format #f "~a, " group-by)
                                      "")))
              (format #f "select ~acount(~a) as ~a from ~a~a~a;"
                      select-prefix key column tname cnd group-str))))
      (lambda (sql params)
        (cond
         ((sql-to-string?) (values sql params))
         (else
          (let ((conn (get-conn-from-rc/conn rc/conn make-table-counter)))
            (DB-query conn sql #:params params)
            (when (not (db-conn-success? conn))
              (DEBUG "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn))
              (throw 'artanis-err 500 make-table-counter
                     "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn)))
            (DB-get-all-rows conn))))))))

(define (make-table-indexer rc/conn)
  (lambda* (tname index-name columns #:key (unique? #f))
    (verify-identifier make-table-indexer 'tname tname)
    (verify-identifier make-table-indexer 'index-name index-name)
    (for-each (cut verify-identifier make-table-indexer 'columns <>) columns)
    (let* ((sql (format #f "create ~aindex ~a on ~a (~{~a~^,~});"
                        (if unique? "unique " "")
                        index-name tname columns))
           (conn (get-conn-from-rc/conn rc/conn make-table-indexer)))
      (cond
       ((sql-to-string?) sql)
       (else
        (DB-query conn sql #:params '())
        (when (not (db-conn-success? conn))
          (DEBUG "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn))
          (throw 'artanis-err 500 make-table-indexer
                 "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn))))))))

(define (make-table-row-checker rc/conn)
  (lambda* (tname #:key (condition ""))
    (when (and (not (and (string? condition) (string-null? condition)))
               (not (promise? condition)))
      (throw 'artanis-err 500 make-table-row-checker
             "Invalid condition `~a', should be either a string or a promise! ~a"
             condition
             "Say, (delay (where #:name \"nala\")), you need srfi-45."))
    (verify-identifier make-table-row-checker 'tname tname)
    (let-values (((sql params)
                  (with-new-statement
                    (format #f "select exists (select 1 from ~a ~a);" tname
                            (if (promise? condition) (force condition) condition)))))
      (let ((conn (get-conn-from-rc/conn rc/conn make-table-row-checker)))
        (DB-query conn sql #:params params)
        (when (not (db-conn-success? conn))
          (DEBUG "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn))
          (throw 'artanis-err 500 make-table-row-checker
                 "Failed to execute SQL: `~a'~%~a!" sql (db-conn-failed-reason conn)))
        ;; NOTE: this used to return (DB-get-one-row conn), which doesn't
        ;;       exist in db.scm, so every call threw. It now returns a
        ;;       boolean, as the ? in row-exists? promises. The single
        ;;       column is `exists': #t/#f on PostgreSQL, 1/0 on MySQL and
        ;;       SQLite3.
        (let ((row (DB-get-top-row conn)))
          (and (pair? row)
               (let ((v (cdar row)))
                 (or (eq? v #t) (eqv? v 1)))))))))

;; NOTE: the name of columns is charactar-caseless, at least in MySQL/MariaDB.
(define (map-table-from-DB rc/conn)
  (define conn (get-conn-from-rc/conn rc/conn map-table-from-DB))
  (define getter (make-table-getter conn))
  (define setter (make-table-setter conn))
  (define builder (make-table-builder conn))
  (define dropper (make-table-dropper conn))
  (define modifier (make-table-modifier conn))
  (define counter (make-table-counter conn))
  (define indexer (make-table-indexer conn))
  (define row-checker (make-table-row-checker conn))
  ;; NOTE:
  ;; It maybe inefficient to fetch table-schema without any cache, because the request session may generate
  ;; table-schema each time. Although we may build a cache or delayed mechanism here, there's one reason
  ;; to give it up: we should keep all the relational-mapping STATELESS, that's why I call it FPRM.
  ;; If you have any doubt between complexity and reliability, I would recommend this cool paper:
  ;; <<Out of the Tar Pit>> Ben Moseley & Peter Marks, February 6, 2006.
  ;; I wish you're interested in stateless someday. Now that you're reading this text, it implies you may
  ;; have chosen Scheme programming language for hacking.
  ;; PS: I'm not boasting that the whole Artanis would be stateless, but FPRM should do it as possible.
  ;; I maybe wrong and fail, but it's worth to try.
  (define (get-table-schema tname)
    (let-values (((sql params)
                  (->sql select '("lcase(column_name)") from
                         (select * from 'information_schema.columns
                                 (having #:table_name tname))
                         as 'tmp_alias)))
      (let ((sch (DB-get-all-rows (DB-query conn sql #:params params))))
        ;; NOTE: The Schema queried from DB is case sensitive, so it's safe to
        ;;       convert all the columns to downcase.
        (map (lambda (x) (string->symbol (cdar x))) sch))))
  (define (checker ci? tname . args)
    (define schema (get-table-schema tname))
    (define-syntax-rule (-> c) (map (cut normalize-column <> ci?) c))
    (and (srfi-1:every (lambda (x) (memq x schema)) (-> args)) #t))
  (define (table-exists? tname)
    (case (get-conf '(db dbd))
      ((mysql) (DB-query rc/conn (format #f "show tables like '~a';" tname)))
      ((postgresql) (DB-query rc/conn (format #f "select table_name from information_schema.tables where table_schema='public' and table_name='~a';" tname)))
      ((sqlite3) (DB-query rc/conn (format #f "select * from sqlite_master where type='table' and name='~a'" tname)))
      (else (throw 'artanis-err 500 table-exists?
                   "Unsupported DBD `~a'!" (get-conf '(db dbd)))))
    ;; If there's no result, dbi will return #f as the result.
    (DB-get-top-row rc/conn))
  (lambda (cmd tname . args)
    (define-syntax-rule (->call func)
      (apply func (cons tname args)))
    (case cmd
      ((valid?) (db-conn-success? conn))
      ((get) (->call getter))
      ((set) (->call setter))
      ((table-exists?) (table-exists? tname))
      ((try-create try-build)
       (cond
        ((table-exists? tname)
         (format (artanis-current-output)
                 "Table `~a' already exists!~%" tname))
        (else (->call builder))))
      ((create build) (->call builder))
      ((remove delete drop) (->call dropper))
      ;; (_ exists? 'Persons 'city 'lastname)
      ((check exists?) (apply checker #f tname args))
      ;; (_ ci-exists? 'Persons 'City 'LastName)
      ((ci-check ci-exists?) (apply checker #t tname args))
      ;; schema is always in downcase.
      ((schema) (get-table-schema tname))
      ((row-exists?) (->call row-checker))
      ((mod) (->call modifier))
      ((count) (->call counter))
      ((index) (->call indexer))
      (else (throw 'artanis-err 500 map-table-from-DB
                   "Invalid cmd: `~a'" cmd)))))

(define* (fprm-find mt tname val #:key (id 'id))
  (mt 'get tname #:condition (delay (where (symbol->keyword id) val))))

(define *table-mapper-handlers*
  `((find . ,fprm-find)))

(define (create-table-mapper tname rc/conn)
  (let ((mt (map-table-from-DB rc/conn)))
    (lambda (cmd . args)
      (and=> (assoc-ref *table-mapper-handlers* cmd)
             (lambda (h) (apply h mt tname args))))))

;; Accepts either one row or a list of rows (what 'get returns); for a
;; list, the first row is used. A row is what guile-dbi returns: an alist
;; of (column-name-string . value), e.g. (("id" . 1) ("email" . "a@b.c")).
;; SQL NULL comes back from guile-dbi as #<unspecified>, which is a true
;; value in Scheme, so it's returned as #f here.
;;
;; NOTE: This used to do (assoc-ref result k) => car, which fits neither
;;       shape: on a row it calls car on the value and throws, on a list
;;       of rows it never finds the key.
(define* (query-result-ref result k #:key (throw-when-no-key? #t))
  (define (row? x)
    (and (pair? x) (pair? (car x)) (string? (caar x))))
  (let ((row (cond
              ((or (not result) (null? result)) #f)
              ((row? result) result)
              ((and (pair? result) (row? (car result))) (car result))
              (else #f))))
    (cond
     ((and (not row) (or (not result) (null? result))) 'no-result)
     ((and row (assoc k row))
      => (lambda (p)
           (let ((v (cdr p)))
             (cond
              ((unspecified? v) #f)
              ;; guile-dbi values are never lists, so a list here is the
              ;; old ((k v)) shape: keep returning v.
              ((pair? v) (car v))
              (else v)))))
     ;; The old behavior, kept for results that aren't guile-dbi rows: an
     ;; alist whose values are lists, e.g. ((k v)) => v.
     ((and (not row) (list? result) (assoc-ref result k))
      => (lambda (v) (if (pair? v) (car v) v)))
     (else
      (if throw-when-no-key?
          (throw 'artanis-err 500 query-result-ref
                 "No such key `~a' in result `~a'!" k result)
          'no-such-key)))))

(define-syntax-rule (fprm->string rc body ...)
  (parameterize ((sql-to-string? #t))
    body ...))

(define-syntax-rule (obsolete-current-DB-conn! rc)
  (begin
    ;; recycle-DB-conn always resets the session, and replaces the connection
    ;; when the reset itself fails, so a connection whose last query errored
    ;; is cleaned up here and a fresh one takes its place in the rc.
    (recycle-DB-conn (rc-conn rc))
    (rc-conn! rc (get-conn-from-pool!))))

;; #f, or (conn . n) for the body of a transaction on conn, with n savepoints.
(define current-transaction (make-parameter #f))

;; A transaction in a transaction: "begin" would commit the outer
;; one in MySQL, and does nothing in PostgreSQL, where the "commit" or the
;; "rollback" of the inner one ended the outer one. So the inner one is a
;; savepoint: when it fails, only what it did is undone, and nothing is
;; committed before the outer one is.
(define (call-with-savepoint conn thunk code)
  (let* ((n (1+ (cdr (current-transaction))))
         (name (format #f "artanis_~a" n)))
    (define (run! sql)
      (DB-query conn sql)
      ;; NOTE: The outer transaction will be rolled back.
      (when (not (db-conn-success? conn))
        (throw 'artanis-err 500 'with-transaction
               "Failed to run `~a' in a transaction!" sql)))
    (define (undo!)
      (run! (format #f "rollback to savepoint ~a;" name))
      (run! (format #f "release savepoint ~a;" name)))
    (run! (format #f "savepoint ~a;" name))
    (let ((ret (catch #t
                 (lambda ()
                   (parameterize ((current-transaction (cons conn n)))
                     (thunk)))
                 (lambda e
                   (cond
                    ((conn-left-to-runner? conn)
                     ;; See call-with-new-transaction.
                     (conn-unusable! conn)
                     (apply throw e))
                    (else (undo!)))
                   (artanis-warn "Inner transaction rolled back due to error ~a~%" e)
                   (apply throw e)))))
      (cond
       ((db-conn-success? conn)
        (run! (format #f "release savepoint ~a;" name))
        ret)
       (else
        (artanis-warn "Inner transaction has error and failed to finish `~a'"
                      code)
        (undo!)
        'transaction-status-failed)))))

;; NOTE: Users have to get result by themselves.
;; NOTE: Due to the forbidden multi statements in some DBD (e.g., MySQL),
;;       we have to run each statement one by one.
;; NOTE: The caller has the responsibility to throw exception if query status
;;       is not successful, and the transaction will be rolled back by the
;;       `catch'.
;;
;; NOTE: Please notice that some errors will cause recreate DB connection,
;;       e.g, the DB server restarted due to certain reason.
(define (call-with-new-transaction rc/conn conn thunk code)
  ;; NOTE: A bad conn can only be swapped out for a fresh one when we were
  ;;       given an rc, since the replacement has to be written back via
  ;;       rc-conn!. When the caller passed a bare conn, it owns that conn's
  ;;       lifecycle, so we leave it alone.
  (define (obsolete-conn!)
    (when (route-context? rc/conn)
      (obsolete-current-DB-conn! rc/conn)))
  ;; The transaction can't be ended, since a runner is still using conn: the
  ;; task gave up waiting for it (#:timeout). So conn is given back as it is,
  ;; it goes into the pool once the runner is done, and since a transaction is
  ;; open the pool replaces it, then the database rolls back.
  (define (leave-conn!)
    (cond
     ((route-context? rc/conn)
      (recycle-DB-conn conn)
      (rc-conn! rc/conn #f))
     (else (conn-unusable! conn))))
  (parameterize ((current-dbconn conn))
    ;; NOTE: SQLite doesn't know "start transaction".
    (DB-query conn "begin;")
    (when (not (db-conn-success? conn))
      (obsolete-conn!)
      (throw 'artanis-err 500 'with-transaction
             "Failed to start transaction! Was DB server restarted?"))
    (catch #t
      (lambda ()
        (let ((ret (parameterize ((current-transaction (cons conn 0)))
                     (thunk))))
          (cond
           ((db-conn-success? conn)
            (DB-query conn "commit;")
            (cond
             ((db-conn-success? conn)
              ret)
             (else
              ;; NOTE: `commit' failure happens in various situations,
              ;;       we return `transaction-status-unknown', and users
              ;;       should treat it as a whole `body' failure.
              ;;       Please notice that the `body' may not be idempotent,
              ;;       you'd better treat unknown outcome as failure for
              ;;       retry safety.
              ;;
              ;; NOTE: The advices:
              ;; 1. body is idempotent, try it again.
              ;; 2. body is not idempotent, you must reconcile to confirm.
              ;;
              ;; NOTE: We can't throw here, since it will be caught and do
              ;;       rollback, it's impossible to rollback when it was
              ;;       committed.
              (artanis-warn "Transaction commit failed `~a'~%"
                            code)
              ;; NOTE: The unknown may imply the DB connection is in a bad
              ;;       state, so we recycle it and get a new one.
              (obsolete-conn!)
              'transaction-status-unknown)))
           (else
            ;; NOTE: The body finished without throwing, but the last
            ;;       statement failed. The transaction must still be
            ;;       rolled back here: in PostgreSQL a failed statement
            ;;       leaves the transaction in the aborted state, and a
            ;;       conn returned to the pool in that state makes every
            ;;       later query on it fail.
            (artanis-warn "Transaction has error and failed to finish `~a'"
                          code)
            (DB-query conn "rollback;")
            (when (not (db-conn-success? conn))
              (obsolete-conn!))
            'transaction-status-failed))))
      (lambda e
        (when (conn-left-to-runner? conn)
          (leave-conn!)
          (artanis-warn "Transaction dropped, a runner is still using it: ~a~%" e)
          (apply throw e))
        (DB-query conn "rollback;")
        (cond
         ((db-conn-success? conn)
          (artanis-warn "Transaction rolled back due to error ~a~%" e)
          (apply throw e))
         (else
          (artanis-warn
           "Transaction rollback, this DB connection will be reopened!")
          ;; NOTE: If the rollback failed, the connection is untrusted.
          ;;       Recycle it (the pool resets it, or replaces it when the
          ;;       reset fails) and put a new conn in the rc for any later
          ;;       use.
          (obsolete-conn!)
          'transaction-rolled-back-failed))))))

(define-syntax-rule (with-transaction rc/conn body ...)
  (let ((conn (get-conn-from-rc/conn rc/conn 'with-transaction))
        (thunk (lambda () body ...)))
    (if (and=> (current-transaction) (lambda (t) (eq? conn (car t))))
        (call-with-savepoint conn thunk '(body ...))
        (call-with-new-transaction rc/conn conn thunk '(body ...)))))
