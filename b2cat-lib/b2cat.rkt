#!/usr/bin/env racket

#lang racket/base
(require racket/match
         racket/list
         racket/class
         racket/system
         racket/cmdline
         racket/pretty
         racket/path
         db/base
         db/sqlite3)

(define B2CAT-VERSION "0.1")
(define SCHEMA-VERSION 1)

(define-logger b2cat)

(define usage-text #<<EOF
usage: b2cat <subcommand> [<option-or-argument>] ...

  Tool for managing a catalog of files, where a file's content is
  identified by its BLAKE2B-512 hash. See also b2sum.

Subcommands:

  catalog       update catalog db from filesystem & b2sum files
  record        create b2sum file for directory contents
  scan          look for matching contents in catalog
  uncatalog     remove entries from catalog (w/o looking at filesystem)

Reporting:

  Commands that traverse the filesystem print out the change-status
  for each file using a common convention. The file path is preceded
  by a 2-character indicator. The first character indicates whether
  the path's content has changed since recorded by the catalog:

    "= "  means  path had same content
    "! "  means  path had different content
    "+ "  means  path was not in catalog (new)
    "- "  means  path in catalog but not in filesystem (deleted)

  The second character indicates whether the file's current content was
  found in the catalog at all:

    " ="  means  current content found
    " +"  means  current content not found

  If both content and path information are available:

    "=="  means  path had same content
    "!="  means  path had different content, current content found
    "!+"  means  path had different content, current content not found
    "+="  means  path was not in catalog, current content found
    "++"  means  path was not in catalog, current content not found

Files:

  <racket-prefs-dir>/b2cat.db
      SQLite database storing paths and b2sum hashes.

  dir.b2sum, .b2sum
      Stores mapping of paths to b2sum hashes for current directory.
      Read by catalog and record commands; created and updated by record.

  <other>.b2sum
      Stores b2sum hashes for content that may not be currently located
      on the filesystem. Uses include removable media (such as external
      hard drives or optical discs), cloud backups, etc.
EOF
  )


;; ============================================================
;; Configuration

(define (get-base-config)
  ;; FIXME: read prefs file
  (get-default-config))

(define (get-default-config)
  (hasheq
   ;; Location of DB file. If db-file is absolute, db-path-base is ignored.
   'db-path-base 'pref-dir
   'db-file "db2cat.db"

   ;; Controls which differences between filesystem and catalog are reported.
   'traverse-report report:detail   ;; currently always overwritten by subcommand
   'catalog-report report:detail
   'record-report report:path
   'scan-report report:content

   ;; Controls which differences between filesystem and catalog are counted and
   ;; summarized.
   'traverse-count report:detail   ;; currently always overwritten by subcommand
   'catalog-count report:detail
   'record-count report:path
   'scan-count report:content

   ;; Follow soft links? If false, then soft links are excluded from traversal.
   ;; Note: no cycle detection or follow limit, so if true, may loop forever.
   'follow-links? #f

   ;; Ignore unreadable files/directories? If false, raises error instead.
   'ignore-unreadable? #t

   ;; Trust recorded (in DB or "dir.b2sum") b2sum if recorded mtime is not
   ;; earlier than mtime of file.
   'trust-mtime? #t

   ;; Read "dir.b2sum" (or alternates) and trust entry for `subpath` when
   ;; - trust-dir-b2sum? is true AND
   ;; - trust-mtime? is true, AND
   ;; - `subpath` is an existing file, AND
   ;; - its mtime is no later than the mtime of "dir.b2sum".
   'trust-dir-b2sum? #t

   ;; File names accepted as "dir.b2sum".
   'dir-b2sum-files '("dir.b2sum" ".b2sum")

   ;; Read .b2sum files (other than "dir.b2sum" and alternates) and catalog its
   ;; contents with the .b2sum file as prefix.
   'read-other-b2sum-files? #f

   ;; Exclude directory entries equal to path element or matching regexp.
   'excludes null
   ))

;; config-open-db : Config -> (U DB #f)
;; If read-only, allowed to return #f if db does not exist.
(define (config-open-db config
                        #:read-only? [read-only? #f]
                        #:allow-none? [allow-none? #f])
  (define db-path (config-resolve-db-path config))
  (cond [(and allow-none? (not (file-exists? db-path)))
         #f]
        [else
         (define mode (if read-only? 'read-only 'create))
         (define db (sqlite3-connect #:database db-path #:mode mode))
         (and (db-check/init db read-only?) db)]))

;; config-resolve-db-path : Config -> CompletePath
(define (config-resolve-db-path config)
  (define file (string->path (hash-ref config 'db-file)))
  (cond [(complete-path? file) file]
        [else (let ([base (hash-ref config 'db-path-base)])
                (build-path (find-system-path base) file))]))

;; Note: report:{detail,content} misleading if DB mutated during traversal:
;; can report "found" without discovering that other copies are deleted.
(define report:detail '(unmodified/found
                        modified/found modified/not-found modified/unknown
                        new/found new/not-found new/unknown
                        deleted))
(define report:content '(found not-found))
(define report:new-content '(not-found))
(define report:path '(unmodified modified new deleted))

(define dotfile-rx #rx#"^[.]")

(define (config-add-exclude config exclude0 #:who [who 'b2cat])
  (define exclude
    (cond [(string? exclude0)
           (define elem (string->path exclude0))
           (cond [(path-element? elem) elem]
                 [else (uerror "~a: invalid exclude: ~e" who exclude0)])]
          [(byte-regexp? exclude0) exclude0]
          [else (uerror "~a: invalid exclude: ~e" who exclude0)]))
  (hash-update config 'excludes (lambda (xs) (cons exclude xs)) null))


;; ============================================================
;; Commands

(module+ main
  (run-command
   (vector->list
    (current-command-line-arguments))))

(define (run-command args)
  (command-line
   #:argv args
   #:args (subcommand . option-or-argument)
   (define run-subcommand
     (hash-ref subcommands-table subcommand #f))
   (unless run-subcommand
     (uerror "unrecognized subcommand: ~s" subcommand))
   (run-subcommand option-or-argument (get-base-config))))

(define (make-program-name subcommand)
  (format "b2cat ~a" subcommand))

(define (run-help args)
  (printf "~a\n" usage-text))

(define (run-catalog args config)
  (define the-label #"")
  (set! config (hash-set config 'traverse-report
                         (hash-ref config 'catalog-report)))
  (set! config (hash-set config 'traverse-count
                         (hash-ref config 'catalog-count)))
  (command-line
   #:program (make-program-name "catalog")
   #:argv args
   #:once-each
   [("-l" "--label")
    label "Set label for catalog entries"
    (set! the-label (string->bytes/utf-8 label))]
   #:multi
   [("-x" "--exclude")
    name "Exclude files and directories with given name"
    (set! config (config-add-exclude config name #:who "b2cat record"))]
   #:args file-or-directory
   (define paths (map string->path file-or-directory))
   (when (null? paths)
     (eprintf "; no paths given\n"))
   (unless (equal? the-label #"")
     (when (> (length paths) 1)
       (uerror "b2cat catalog: multiple paths given with label"))
     ;; Duplicate check to report error early
     (for ([path (in-list paths)])
       (unless (directory-exists? path)
         (uerror "b2cat catalog: not a directory: ~e" path))))
   (catalog-paths the-label paths config)))

(define (run-record args config)
  (define in-file #f)
  (define out-file #f)
  (set! config (hash-set config 'traverse-report
                         (hash-ref config 'record-report)))
  (set! config (hash-set config 'traverse-count
                         (hash-ref config 'record-count)))
  (command-line
   #:argv args
   #:once-each
   [("-i" "--input")
    input-file "Read initial b2sum entries from file"
    (set! in-file input-file)]
   [("-o" "--output")
    output-file "Write b2sum entries to given file"
    (set! out-file output-file)]
   #:multi
   [("-x" "--exclude")
    name "Exclude files and directories with given name"
    (set! config (config-add-exclude config name #:who "b2cat record"))]
   #:args (directory)
   (define dirp (simplify/complete-path directory))
   (unless (directory-exists? dirp)
     (uerror "b2cat record: not a directory: ~e" dirp))
   (define in-path (and in-file (simplify/complete-path in-file)))
   (define out-path (and out-file (simplify/complete-path out-file)))
   (when in-path
     (unless (file-exists? in-path)
       (uerror "b2cat record: input file does not exist: ~e" in-file)))
   (when out-path
     (define can-write/create-file?
       ;; This is not perfect: it will be fooled by special files or changes.
       ;; But it's good enough to catch errors in the common case.
       (cond [(file-exists? out-path)
              (path-permits? out-path '(read write))]
             [(directory-exists? out-path) #f]
             [else (path-permits? (path-only out-path) '(read write execute))]))
     (unless can-write/create-file?
       (uerror "b2cat record: output file is not writable: ~a" out-file)))
   (record-dir dirp in-path out-path config)))

(define (run-scan args config)
  (set! config (hash-set config 'traverse-report
                         (hash-ref config 'scan-report)))
  (set! config (hash-set config 'traverse-count
                         (hash-ref config 'scan-count)))
  (command-line
   #:program (make-program-name "scan")
   #:argv args
   #:once-each
   [("-n" "--report-new")
    "Report only new content"
    (set! config (hash-set config 'traverse-report report:new-content))]
   #:multi
   [("-x" "--exclude")
    name "Exclude files and directories with given name"
    (set! config (config-add-exclude config name #:who "b2cat record"))]
   #:args file-or-directory
   (define paths (map string->path file-or-directory))
   (when (null? paths)
     (eprintf "; no paths given\n"))
   (scan-paths paths config)))

(define (run-uncatalog args config)
  (define the-label #"")
  (define dry-run? #f)
  (define all? #f)
  (command-line
   #:program (make-program-name "uncatalog")
   #:argv args
   #:once-each
   [("-l" "--label")
    label "Set label for catalog entries"
    (set! the-label (string->bytes/utf-8 label))]
   [("--all")
    "Remove all entries under label"
    (set! all? #t)]
   [("--dry-run")
    "Do not remove, but show entries that would be removed"
    (set! dry-run? #t)]
   #:args file-or-directory
   (define paths (map string->path file-or-directory))
   (if all?
       (when (pair? paths)
         (uerror "b2cat uncatalog: no arguments allowed after `--all` option"))
       (when (null? paths)
         (eprintf "; no paths given\n")))
   (define db (config-open-db config #:allow-none? #t))
   (define recorder (and db (make-db-recorder db the-label)))
   (cond [(not db)
          (eprintf "; database not initialized\n")]
         [all?
          (when dry-run?
            (pretty-write
             (send recorder clear-would-delete #f)))
          (send recorder clear-immediate #f)]
         [else
          (define rootps
            (for/list ([path (in-list paths)])
              (if (equal? the-label #"") (simplify/complete-path path) path)))
          (when dry-run?
            (pretty-write
             (append*
              (for/list ([rootp (in-list paths)])
                (send recorder clear-would-delete rootp)))))
          (for ([rootp (in-list rootps)])
            (send recorder clear-immediate rootp))])
   (when db (disconnect db))))

(define (run-dump-catalog args config)
  (define (show v)
    (match-define (vector label path) v)
    (printf "~a\n" (if (equal? label #"") path (bytes-append #"@" label #" " path))))
  (define mode 'paths)
  (command-line
   #:argv args
   #:once-any
   [("--paths") "List files and directories (default)" (set! mode 'paths)]
   [("--files") "List file names" (set! mode 'files)]
   [("--dirs") "List directory names" (set! mode 'dirs)]
   [("--full") "List all information" (set! mode 'full)]
   #:args ()
   (define db (config-open-db config #:read-only? #t #:allow-none? #t))
   (unless db
     (eprintf "; database not initialized\n"))
   (when db
     (when (eq? mode 'dirs)
       (for-each show
                 (query-rows db
                   "SELECT label, path FROM dirs ORDER BY label, path")))
     (when (eq? mode 'files)
       (for-each show
                 (query-rows db
                   "SELECT label, path FROM files ORDER BY label, path")))
     (when (eq? mode 'paths)
       (for-each show
                 (query-rows db
                   (string-append
                    "SELECT label, path FROM dirs"
                    " UNION SELECT label, path FROM files "
                    " ORDER BY label, path"))))
     (when (eq? mode 'full)
       (define (adjust-dirs-row v)
         (match v
           [(vector label path entries)
            (list label path (regexp-split #rx#"\0" entries))]))
       (define (adjust-files-row v)
         (match v
           [(vector label path mtime b2bs)
            (list label path mtime (bytes->b2 b2bs))]))
       (printf "; directories:\n")
       (pretty-write
        (map adjust-dirs-row
             (query-rows db
               "SELECT * FROM dirs ORDER BY label, path")))
       (printf "\n;files:\n")
       (pretty-write
        (map adjust-files-row
             (query-rows db
               "SELECT * FROM files ORDER BY label, path"))))
     (disconnect db))))

(define subcommands-table
  (hash "catalog" run-catalog
        "record" run-record
        "scan" run-scan
        "uncatalog" run-uncatalog
        "dump-catalog" run-dump-catalog
        "help" run-help))


;; ============================================================
;; Data

;; SPath = Path (simplified w/o filesystem access)

;; build/simplify-path : Path/String ... -> SPath
(define (build/simplify-path . paths)
  (simplify-path (apply build-path paths) #f))

;; simplify/complete-path : Path -> SPath
(define (simplify/complete-path path)
  (simplify-path (path->complete-path path) #f))

;; Label = Bytes
;; Represents a medium in which a catalogued path is located.
;; - #"" represents "on permanent filesystem"
;; - other labels represent removable media, etc

;; CatPath is one of
;; - Path -- represents file (absolute path unless label nonempty)
;; - (b2line Path Path) -- represents entry in .b2sum file
;;   Note: dir.b2sum file entries are stored as ordinary paths
;; Represents catalogued item, relative to some medium.
(struct b2line (b2file subpath) #:prefab)

;; catpath->bytes : CatPath -> Bytes
(define (catpath->bytes cpath)
  (match cpath
    [(? path? path)
     (path->bytes path)]
    [(b2line b2file subpath)
     (bytes-append (path->bytes b2file) #"\0" (path->bytes subpath))]))

;; bytes->catpath : Bytes -> CatPath
(define (bytes->catpath bs)
  (cond [(for/first ([i (in-naturals)] [b (in-bytes bs)] #:when (zero? b)) i)
         => (lambda (nul-index)
              (b2line (bytes->path (subbytes bs 0 nul-index))
                      (bytes->path (subbytes bs (add1 nul-index)))))]
        [else (bytes->path bs)]))


;; B2 = Bytes[B2HEXLEN], hex encoded
(define B2LEN (quotient 512 8))
(define B2HEXLEN (* 2 B2LEN))

;; b2? : Any -> Boolean
(define (b2? v)
  (and (bytes? v)
       (= (bytes-length v) B2HEXLEN)
       (regexp-match? #rx#"^[0-9a-fA-F]*$" v)))

;; b2=? : B2 B2 -> Boolean
(define (b2=? x y)
  (unless (b2? x) (raise-argument-error 'b2=? "b2?" x))
  (unless (b2? y) (raise-argument-error 'b2=? "b2?" y))
  (equal? x y))

;; b2->bytes : B2 -> Bytes
(define (b2->bytes b2)
  (unless (b2? b2) (raise-argument-error 'b2->bytes "b2?" b2))
  (hex->bytes b2))

;; bytes->b2 : Bytes -> B2
(define (bytes->b2 bs)
  (unless (and (bytes? bs) (= (bytes-length bs) B2LEN))
    (error 'bytes->b2 "bad argument: ~e" bs))
  (bytes->hex bs))

;; bytes->hex : Bytes -> Bytes
(define (bytes->hex bs)
  (define (encode n)
    (bytes-ref #"0123456789abcdef" n))
  (define len (bytes-length bs))
  (define b2 (make-bytes (* 2 len)))
  (for ([b2i (in-range 0 (* 2 len) 2)] [c (in-bytes bs)])
    (bytes-set! b2 b2i (encode (bitwise-bit-field c 4 8)))
    (bytes-set! b2 (add1 b2i) (encode (bitwise-bit-field c 0 4))))
  b2)

;; hex->bytes : Bytes -> Bytes
(define (hex->bytes hexbs)
  (define (decode c)
    (cond [(<= (char->integer #\0) c (char->integer #\9))
           (- c (char->integer #\0))]
          [(<= (char->integer #\a) c (char->integer #\f))
           (+ 10 (- c (char->integer #\a)))]
          [(<= (char->integer #\A) c (char->integer #\F))
           (+ 10 (- c (char->integer #\A)))]
          [else (error 'hex->bytes "invalid: ~e in ~e" c hexbs)]))
  (define len (quotient (bytes-length hexbs) 2))
  (define bs (make-bytes len))
  (for ([bsi (in-range 0 len)] [hexi (in-range 0 (* 2 len) 2)])
    (bytes-set! bs bsi
                (+ (arithmetic-shift (decode (bytes-ref hexbs hexi)) 4)
                   (decode (bytes-ref hexbs (add1 hexi))))))
  bs)

;; FileInfo = (fileinfo Integer B2)
(struct fileinfo (mtime b2) #:prefab)

;; fileinfo-newest : (U FileInfo #f) ... -> (U FileInfo #f)
(define (fileinfo-newest . infos)
  (for/fold ([newest #f]) ([info (in-list infos)])
    (cond [(not info) newest]
          [(not newest) info]
          [(> (fileinfo-mtime info) (fileinfo-mtime newest)) info]
          [else newest])))


;; B2Hash = (Hash Path => FileInfo)

;; b2hash-merge : B2Hash Integer (Listof (list Nat Path String)) -> B2Hash
(define (b2hash-merge h mtime entries)
  (for/fold ([h h]) ([entry (in-list entries)])
    (match-define (list _ path b2) entry)
    (match (hash-ref h path #f)
      [(fileinfo rec-mtime rec-b2)
       (cond [(< mtime rec-mtime) h]
             [else (hash-set h path (fileinfo mtime b2))])]
      [#f (hash-set h path (fileinfo mtime b2))])))

;; b2hash-get-fileinfo : Path [Real] -> (U FileInfo #f)
;; If mtime is given, only return info if not earlier than mtime.
(define (b2hash-get-fileinfo h path [mtime -inf.0])
  (define info (hash-ref h path #f))
  (and info (<= mtime (fileinfo-mtime info)) info))


;; ============================================================
;; Database

;; b2cat table: stores metadata (eg, schema version)
;; - key : TEXT
;; - value : ANY

;; dirs table: stores dir entries, to detect missing files/subdirs
;; - label : BLOB
;; - path : BLOB -- simplified, with trailing "/" char
;; - entries : BLOB -- NUL-separated path elements
;;     Only non-excluded entries are included.

;; files table: stores file info
;; - label : BLOB
;; - path : BLOB -- simplified; absolute if label is empty
;; - mtime : INTEGER -- modify time in seconds
;; - b2 : BLOB -- blake2-512 hash (raw 64 bytes, not hex-encoded)

(define (open-db db-path [mode 'read-only])
  (sqlite3-connect #:mode mode #:database db-path))

(define (db-init db)
  (query-exec db
    "CREATE TABLE b2cat (key TEXT PRIMARY KEY, value ANY)")
  (query-exec db
    (string-append
     "CREATE TABLE files ("
     " label BLOB NOT NULL, path BLOB NOT NULL,"
     " mtime INTEGER NOT NULL, b2 BLOB NOT NULL,"
     " PRIMARY KEY (label, path))"))
  (query-exec db
    (string-append
     "CREATE TABLE dirs ("
     " label BLOB NOT NULL, path BLOB NOT NULL,"
     " entries BLOB NOT NULL,"
     " PRIMARY KEY (label, path))"))
  (query-exec db
    "CREATE INDEX files_b2 ON files (b2)")
  (db-set-meta db "schema version" SCHEMA-VERSION)
  (db-set-meta db "b2cat version" B2CAT-VERSION)
  (void))

;; db-check/init : DB Boolean -> Void
;; Checks db, initializes if not already. Error if wrong schema.
(define (db-check/init db read-only?)
  (cond [(table-exists? db "b2cat")
         (define (bad) (error 'b2cat "database has invalid schema"))
         (define schema-version
           (with-handlers ([exn:fail:sql? (lambda (e) #f)])
             (db-get-meta db "schema version")))
         (unless schema-version (bad))
         (unless (equal? schema-version SCHEMA-VERSION)
           (error 'b2cat
                  (string-append "database has invalid schema version"
                                 "\n  expected: ~e\n  actual: ~e")
                  SCHEMA-VERSION schema-version))
         (unless (table-exists? db "files") (bad))
         (unless (table-exists? db "dirs") (bad))]
        [read-only? #f]
        [else (db-init db)]))

(define (db-get-meta db key)
  (query-maybe-value db
    "SELECT value FROM b2cat WHERE key = ?"
    key))
(define (db-set-meta db key value)
  (query-exec db
    "INSERT OR REPLACE INTO b2cat (key, value) VALUES (?, ?)"
    key value))

;; bytes-ensure/ : Bytes -> Bytes
;; Ensure bytestring ends with /; add if not already present.
(define (bytes-ensure/ bs)
  (if (regexp-match? #rx#"/$" bs) bs (bytes-append bs #"/")))


;; ============================================================
;; Catalog, Scan, Record

;; ----------------------------------------
;; Catalog -- read filesystem, write to db

;; Recorded paths are absolute if label is empty (usual case), but relative if
;; label is non-empty (note: must set current directory, then).

(define (catalog-paths label paths config)
  (define db (config-open-db config))
  (define traverser
    (new traverser%
         (config config)
         (label label)
         (main-catalog (make-db-catalog db label))
         (recorders (list (new db-recorder% (db db) (label label))))))
  (cond [(equal? label #"")
         (for ([path (in-list paths)])
           (define abspath (simplify/complete-path path))
           (send traverser traverse abspath))]
        [else
         (for ([path (in-list paths)])
           (unless (directory-exists? path)
             (error 'b2cat-catalog "not a directory: ~e" path))
           (parameterize ((current-directory (simplify-path path #f)))
             (send traverser traverse (build-path 'same))))])
  (disconnect db))

;; ----------------------------------------
;; Scan -- read filesystem & db, compare

;; Paths are relative to current directory.

(define (scan-paths paths config)
  (define db (config-open-db config #:read-only? #t #:allow-none? #t))
  (define traverser
    (new traverser%
         (config config)
         (label #"")
         (main-catalog (make-db-catalog db))))
  (for ([path (in-list paths)])
    (send traverser traverse path))
  (when db (disconnect db)))

;; ----------------------------------------
;; Record -- write to filesystem (read from db)

;; record-dir : Path Path/#f Path/#f Config -> Void
(define (record-dir dirpath in-path0 out-path0 config)
  (define db (config-open-db config #:read-only? #t #:allow-none? #t))
  (define (default-b2sum-path)
    (or (let ([entries (directory-list dirpath #:build? #f)]
              [b2sum-names (hash-ref config 'dir-b2sum-files)])
          (for/or ([b2sum-name (in-list b2sum-names)])
            (define b2sum-file (string->path b2sum-name))
            (and (member b2sum-file entries) (build-path dirpath b2sum-file))))
        (let ([fs (hash-ref config 'dir-b2sum-files)])
          (and (pair? fs) (build-path dirpath (car fs))))))
  (define in-path (or in-path0 (default-b2sum-path)))
  (define out-path (or out-path0 (default-b2sum-path)))
  (log-b2cat-debug "record: in = ~e" in-path)
  (log-b2cat-debug "record: out = ~e" out-path)
  (unless out-path
    (error 'b2cat-record "cannot determine output file"))
  (define in-b2hash
    (cond [(and in-path (file-exists? in-path))
           (define mtime (file-or-directory-modify-seconds in-path))
           (define b2entries (read-b2sum-file in-path #f))
           (b2hash-merge (hash) mtime b2entries)]
          [else (hash)]))
  (define traverser
    (new traverser%
         (config config)
         (main-catalog (new b2hash-catalog% (b2hash in-b2hash)))
         (other-catalogs (if db (list (make-db-catalog db)) null))
         (recorders (list (new file-recorder% (out-file out-path))))))
  (parameterize ((current-directory dirpath))
    (send traverser traverse (build-path 'same)))
  (when db (disconnect db)))


;; ============================================================
;; Traverser

;; Paths are absolute if label is empty (usual case), but may be relative if
;; label is non-empty (note: must set current directory, then).

(define traverser%
  (class object%
    (init-field config
                main-catalog
                [other-catalogs null]
                [recorders null]
                [label #""])
    (super-new)

    (field [traverse-report ;; (Listof Symbol)
            (hash-ref config 'traverse-report)]
           [traverse-count ;; (Listof Symbol)
            (hash-ref config 'traverse-count)]
           [follow-links? ;; Boolean
            (hash-ref config 'follow-links?)]
           [ignore-unreadable? ;; Boolean
            (hash-ref config 'ignore-unreadable?)]
           [trust-mtime? ;; Boolean
            (hash-ref config 'trust-mtime?)]
           [trust-dir-b2sum? ;; Boolean
            (hash-ref config 'trust-dir-b2sum?)]
           [dir-b2sum-files ;; (Listof PathElem)
            (map string->path (hash-ref config 'dir-b2sum-files))]
           [read-other-b2sum-files? ;; Boolean
            (hash-ref config 'read-other-b2sum-files?)]
           [excludes ;; (Listof (U PathElem Regexp))
            (hash-ref config 'excludes)])

    (field [counter:soft-links 0]
           [counter:unreadable 0]
           [status-counters (make-hash)])

    ;; current-cache : Parameter of B2Hash
    ;; Populated from "dir.b2sum" files.
    (define current-cache (make-parameter (hash)))

    ;; ----------------------------------------

    ;; traverse : SPath -> Void
    (define/public (traverse path)
      (for ([recorder (in-list recorders)])
        (send recorder initialize))
      (traverse-path path)
      (for ([recorder (in-list recorders)])
        (send recorder commit))
      (report-counters))

    ;; traverse-path : SPath -> Void
    (define/public (traverse-path path)
      (log-b2cat-debug "traverse: ~e" path)
      (cond [(and (not follow-links?) (link-exists? path))
             (handle-soft-link path)]
            [(directory-exists? path)
             (cond [(path-permits? path '(read execute))
                    (traverse-directory path)]
                   [else (unreadable 'directory path)])]
            [(file-exists? path)
             (cond [(path-permits? path '(read))
                    (traverse-file path)]
                   [else (unreadable 'file path)])]
            [else (unreadable 'path path)]))

    ;; traverse-directory : SPath -> Void
    (define/public (traverse-directory dir)
      (define entries0 (directory-list dir #:build? #f))
      (define entry+path-list
        (filter pair?
                (for/list ([entry (in-list entries0)]
                           #:unless (exclude? dir entry))
                  (define epath (build/simplify-path dir entry))
                  (if (exclude-full-path? epath) #f (cons entry epath)))))
      (define entries (map car entry+path-list))
      (define epaths (map cdr entry+path-list))
      (define rec-entries (get-main-catalog-dir-list dir))
      (unless (equal? entries rec-entries)
        (when rec-entries
          (for ([rec-entry (in-list rec-entries)])
            (unless (member rec-entry entries)
              (define recp (simplify-path (build-path dir rec-entry) #f))
              (let ([deleted (clear recp)])
                (unless (member recp deleted)
                  (report-status recp 'deleted))
                (for ([delp (in-list deleted)] #:when (path? delp))
                  (report-status delp 'deleted))))))
        (update-dir-list dir entries))
      (define b2sum-file (get-dir-b2sum-file entries0))
      (define new-cache
        (cond [b2sum-file
               (define b2sum-path (build-path dir b2sum-file))
               (define mtime (file-or-directory-modify-seconds b2sum-path))
               (define b2entries (read-b2sum-file b2sum-path dir))
               (b2hash-merge (current-cache) mtime b2entries)]
              [else (current-cache)]))
      (parameterize ((current-cache new-cache))
        (for ([epath (in-list epaths)])
          (traverse-path epath))))

    ;; traverse-file : SPath -> Void
    (define/public (traverse-file path)
      (when (and read-other-b2sum-files?
                 (regexp-match? #rx#"[.]b2sum$" path)
                 (not (member (file-name-from-path path) dir-b2sum-files)))
        (log-b2cat-debug "including b2sum file: ~e" path)
        (traverse-b2sum-file path))
      (traverse-normal-file path))

    ;; traverse-normal-file : SPath -> Void
    (define/public (traverse-normal-file path)
      ;; for catalog: get now-info (read from db, cache, fs); write to db
      ;; for record: get now-info (read from db, cache, fs): write to b2sum file
      ;; for scan: get now-info (read from db, cache, fs): compare to *auth*
      ;; - for catalog and normal scan, auth is db
      ;; - for record, auth is old b2sum file
      (define old-info (get-main-catalog-fileinfo path))
      (define now-info (get-fileinfo path))
      (report-change path old-info now-info)
      (update-fileinfo path now-info))

    ;; traverse-b2sum-file : SPath -> Void
    (define/public (traverse-b2sum-file b2filepath)
      (log-b2cat-debug "traverse-b2sum: processing ~e" b2filepath)
      (define now-mtime (file-or-directory-modify-seconds b2filepath))
      (unless (and trust-mtime?
                   (let ([rec-info (get-main-catalog-fileinfo b2filepath)])
                     (and rec-info (>= (fileinfo-mtime rec-info) now-mtime))))
        (define entries (read-b2sum-file b2filepath #f))
        (clear b2filepath)
        (for ([entry (in-list entries)])
          (match-define (list lineno subpath b2) entry)
          (update-fileinfo (b2line b2filepath subpath) (fileinfo now-mtime b2)))))

    ;; ----------------------------------------

    ;; report-change : Path (U FileInfo #f) FileInfo -> Void
    (define/public (report-change path rec-info now-info)
      (define (found-case unknown none one multi)
        (define n (send main-catalog get-b2-count (fileinfo-b2 now-info)))
        (case n [(#f) unknown] [(0) none] [(1) one] [else multi]))
      (define mode (get-fileinfo-change rec-info now-info found-case #:path path))
      (report-status path mode))

    ;; report-status : Path Symbol -> Void
    (define/public (report-status path mode)
      (let loop ([mode mode])
        (match (assoc mode report-mode-table)
          [(list _ indicator submodes)
           (when (memq mode traverse-count)
             (hash-update! status-counters indicator add1 0))
           (when (memq mode traverse-report)
             (printf "~a ~a\n" indicator path))
           (for ([submode (in-list submodes)])
             (loop submode))]
          [#f (error 'b2cat "internal error: invalid report mode: ~e" mode)])))

    ;; ----------------------------------------

    ;; exclude? : SPath PathElem -> Boolean
    ;; Exclude directory entry from processing?
    ;; Note: "dir.b2sum" and alternate names always excluded.
    (define/public (exclude? dir elem)
      (or (member elem dir-b2sum-files)
          (for/or ([exclude (in-list excludes)])
            (cond [(path? exclude) (equal? elem exclude)]
                  [(byte-regexp? exclude) (regexp-match? exclude elem)]
                  [else (error 'exclude? "bad: ~e" exclude)]))))

    ;; exclude-full-path? : SPath -> Boolean
    ;; Note: still not necessarily complete path (only if empty label)
    (define/public (exclude-full-path? path)
      #f)

    ;; get-dir-b2sum-file : (Listof PathElement) -> PathElement/#f
    ;; Get b2sum file for directory contents (if trusted).
    (define/public (get-dir-b2sum-file entries)
      (and trust-dir-b2sum?
           (for/or ([b2sum-file (in-list dir-b2sum-files)])
             (and (member b2sum-file entries) b2sum-file))))

    ;; unreadable : Symbol Path -> Void
    (define/public (unreadable what path)
      (set! counter:unreadable (add1 counter:unreadable))
      (if ignore-unreadable?
          (log-b2cat-error "unreadable ~a: ~e" what path)
          (error 'b2cat "unreadable ~a: ~e" what path)))

    ;; handle-soft-link : Path -> Void
    (define/public (handle-soft-link path)
      (set! counter:soft-links (add1 counter:soft-links)))

    ;; ----------------------------------------

    ;; report-counter: -> Void
    (define/public (report-counters)
      (unless (zero? counter:soft-links)
        (eprintf "Ignored soft links: ~s\n" counter:soft-links))
      (unless (zero? counter:unreadable)
        (eprintf "Unreadable paths: ~s\n" counter:unreadable))
      (for ([(indicator n) (in-hash status-counters)])
        (eprintf "Total [~a]: ~s\n" indicator n)))

    ;; ----------------------------------------

    ;; update-fileinfo : CatPath FileInfo -> Void
    (define/public (update-fileinfo cpath info)
      (for ([recorder (in-list recorders)])
        (send recorder update-fileinfo cpath info)))

    ;; update-dir-list : SPath (Listof PathElem) -> Void
    (define/public (update-dir-list dirpath entries)
      (for ([recorder (in-list recorders)])
        (send recorder update-dir-list dirpath entries)))

    ;; clear : SPath -> Void
    (define/public (clear b2filepath)
      (append* (for/list ([recorder (in-list recorders)])
                 (send recorder clear b2filepath))))

    ;; get-fileinfo : SPath -> FileInfo
    ;; Use db and cache (as configured), and fs.
    (define/public (get-fileinfo path)
      (define now-mtime (file-or-directory-modify-seconds path))
      (define rec-info (and trust-mtime? (get-catalogs-fileinfo path)))
      (or (and rec-info (>= (fileinfo-mtime rec-info) now-mtime) rec-info)
          (fileinfo now-mtime (file-b2sum path))))

    ;; get-catalogs-fileinfo : SPath -> (U FileInfo #f)
    ;; Use cache and all provided catalogs.
    (define/public (get-catalogs-fileinfo path)
      (for/fold ([info (b2hash-get-fileinfo (current-cache) path)])
                ([catalog (in-list (cons main-catalog other-catalogs))])
        (fileinfo-newest info (send catalog get-fileinfo path))))

    ;; get-main-catalog-fileinfo : SPath -> (U FileInfo #f)
    (define/public (get-main-catalog-fileinfo path)
      (send main-catalog get-fileinfo path))

    ;; get-main-catalog-dir-list : SPath -> (Listof PathElem)
    (define/public (get-main-catalog-dir-list path)
      (send main-catalog get-dir-list path))
    ))

;; ----------------------------------------
;; Catalog -- read-only interface to catalog

(define catalog<%>
  (interface ()
    get-fileinfo    ;; Path -> (U FileInfo #f)
    get-dir-list    ;; Path -> (U (Listof PathElem) #f)
    get-b2-count    ;; B2 -> (U Nat #f), #f means not available/applicable
    ))

(define (make-db-catalog db [label #""])
  (if db
      (new db-catalog% (db db) (label label))
      (new b2hash-catalog% (b2hash (hash)))))

(define db-catalog%
  (class* object% (catalog<%>)
    (init-field db
                label)
    (super-new)

    ;; get-fileinfo : Path -> (U FileInfo #f)
    (define/public (get-fileinfo path)
      (define fpath (fix-path path))
      (match (query-maybe-row db
               "SELECT mtime, b2 FROM files WHERE label = ? AND path = ?"
               label (path->bytes fpath))
        [(vector mtime b2bs) (fileinfo mtime (bytes->b2 b2bs))]
        [#f #f]))

    ;; get-dir-list : Path -> (U (Listof PathElem) #f)
    (define/public (get-dir-list path)
      (define dpath (fix-path path))
      (match (query-maybe-row db
               "SELECT entries FROM dirs WHERE label = ? AND path = ?"
               label (bytes-ensure/ (path->bytes dpath)))
        [(vector #"") null]
        [(vector entries) (map bytes->path (regexp-split #rx#"\0" entries))]
        [#f #f]))

    ;; get-b2-count : B2 -> Nat
    (define/public (get-b2-count b2)
      (query-value db "SELECT COUNT(*) FROM files WHERE b2 = ?" (b2->bytes b2)))

    ;; lookup-b2 : B2 -> (Listof (vector Bytes Bytes))
    (define/public (lookup-b2 b2)
      (query-rows db "SELECT label, path FROM files WHERE b2 = ?" (b2->bytes b2)))

    ;; fix-path : Path -> Path
    (define/public (fix-path path)
      (if (equal? label #"") (simplify/complete-path path) (simplify-path path #f)))
    ))

;; used for initial contents of dir.b2sum
(define b2hash-catalog%
  (class* object% (catalog<%>)
    (init-field b2hash)
    (super-new)

    ;; get-fileinfo : Path -> (U FileInfo #f)
    (define/public (get-fileinfo path)
      (hash-ref b2hash path #f))

    ;; get-dir-list : Path -> (U (Listof PathElem) #f)
    ;; Information not available.
    (define/public (get-dir-list path) #f)

    ;; get-b2-count : B2 -> #f
    ;; Information not available.
    (define/public (get-b2-count b2) #f)
    ))

;; ----------------------------------------
;; Recorder -- write-only interface to catalog

(define recorder<%>
  (interface ()
    initialize      ;; -> Void
    update-fileinfo ;; CatPath FileInfo -> Void
    update-dir-list ;; Path (Listof PathElem) -> Void
    clear           ;; Path -> (Listof CatPath)
    commit          ;; -> Void
    ))

(define (make-db-recorder db [label #""])
  (new db-recorder% (db db) (label label)))

(define db-recorder%
  (class* db-catalog% (recorder<%>)
    (inherit-field db label)
    (inherit fix-path)
    (super-new)

    ;; Avoids updates to files until commit, so that reads from same db get old
    ;; catalog state.

    (define/public (initialize)
      (start-transaction db)
      (query-exec db
        (string-append
         "CREATE TEMPORARY TABLE files_updates ("
         " label BLOB, path BLOB, mtime INTEGER, b2 BLOB)"))
      (query-exec db
        "CREATE TEMPORARY TABLE uncatalogs (path BLOB)"))

    (define/public (commit)
      (for ([pathb (in-list (query-list db "SELECT path FROM uncatalogs"))])
        (clear-immediate (bytes->path pathb)))
      (query-exec db
        (string-append
         "INSERT OR REPLACE INTO files (label, path, mtime, b2) "
         "SELECT label, path, mtime, b2 FROM files_updates"))
      (query-exec db "DROP TABLE files_updates")
      (query-exec db "DROP TABLE uncatalogs")
      (commit-transaction db))

    (define/public (update-fileinfo cpath info)
      (match-define (fileinfo mtime b2) info)
      (query-exec db
        "INSERT INTO files_updates (label, path, mtime, b2) VALUES (?,?,?,?)"
        label (catpath->bytes cpath) mtime (b2->bytes b2)))

    (define/public (update-dir-list dirpath entries)
      (define entries-bs
        (apply bytes-append (add-between (map path->bytes entries) #"\0")))
      (query-exec db
        "INSERT OR REPLACE INTO dirs (label, path, entries) VALUES (?,?,?)"
        label (bytes-ensure/ (path->bytes dirpath)) entries-bs))

    ;; clear : Path -> (Listof Bytes)
    (define/public (clear rootp)
      (query-exec db
        "INSERT INTO uncatalogs (path) VALUES (?)"
        (path->bytes rootp))
      (clear-would-delete rootp))

    ;; clear-would-delete : (U Path #f) -> (Listof Bytes)
    (define/public (clear-would-delete rootp)
      (cond [rootp
             (define root (path->bytes (fix-path rootp)))
             (define root/ (bytes-ensure/ root))
             (define root0 (bytes-append root #"\0"))
             (query-list db
               (string-append
                "SELECT path FROM files WHERE label = ? AND ("
                "path = ? OR substr(path, 1, ?) = ? OR substr(path, 1, ?) = ?)")
               label root (bytes-length root/) root/ (bytes-length root0) root0)]
            [else (query-list db "SELECT path FROM files WHERE label = ?" label)]))

    ;; clear-immediate : (U Path #f) -> Void
    (define/public (clear-immediate rootp)
      (cond [rootp
             (define root (path->bytes (fix-path rootp)))
             (define root/ (bytes-ensure/ root))
             (define root0 (bytes-append root #"\0"))
             (query-exec db
               "DELETE FROM dirs WHERE label = ? AND substr(path,1,?) = ?"
               label (bytes-length root/) root/)
             (query-exec db
               "DELETE FROM files WHERE label = ? AND path = ?"
               label root)
             (query-exec db
               "DELETE FROM files WHERE label = ? AND substr(path, 1, ?) = ?"
               label (bytes-length root/) root/)
             (query-exec db
               "DELETE FROM files WHERE label = ? AND substr(path, 1, ?) = ?"
               label (bytes-length root0) root0)]
            [else
             (query-exec db "DELETE FROM dirs WHERE label = ?" label)
             (query-exec db "DELETE FROM files WHERE label = ?" label)]))
    ))

(define file-recorder%
  (class* object% (recorder<%>)
    (init-field out-file)
    (super-new)

    (define entries null) ;; (Listof (cons Path B2))

    (define/public (initialize) (void))

    (define/public (update-fileinfo cpath info)
      (match cpath
        [(? path? path)
         (set! entries (cons (cons path (fileinfo-b2 info)) entries))]
        [(b2line b2file subpath) (void)]))

    (define/public (update-dir-list path entries) (void))

    (define/public (clear path) null)

    (define/public (commit)
      (call-with-output-file* out-file
        #:exists 'truncate/replace
        (lambda (out)
          (for ([entry (in-list (reverse entries))])
            (match-define (cons path b2) entry)
            (fprintf out "~a  ~a\n" b2 (simplify-path path #f))))))
    ))

;; ----------------------------------------
;; Reporting differences between catalog and filesystem

(define report-mode-table
  '(;; Detail
    (unmodified/found   "==" (unmodified found))
    (modified/found     "!=" (modified found))
    (modified/not-found "!+" (modified not-found))
    (modified/unknown   "! " (modified))
    (new/found          "+=" (new found))
    (new/not-found      "++" (new not-found))
    (new/unknown        "+ " (new))
    ;; Path
    (unmodified         "= " ())
    (modified           "! " ())
    (new                "+ " ())
    (deleted            "- " ())
    ;; Content
    (found              " =" ())
    (not-found          " +" ())))

;; get-fileinfo-change : (U FileInfo #f) FileInfo (-> Symbol) -> Symbol
(define (get-fileinfo-change rec-info now-info found-case #:path [path #f])
  (log-b2cat-debug "diff ~e\n  now: ~e\n  rec: ~e" path now-info rec-info)
  (match now-info
    [(fileinfo now-mtime now-b2)
     (match rec-info
       [(fileinfo rec-mtime rec-b2)
        (when (> rec-mtime now-mtime)
          (log-b2cat-error "recorded mtime later than current mtime for ~a"
                           (or path "<unknown path>")))
        (if (b2=? now-b2 rec-b2)
            'unmodified/found
            (found-case 'modified/unknown
                        'modified/not-found
                        'modified/found
                        'modified/found))]
       [#f (found-case 'new/unknown
                       'new/not-found
                       'new/found
                       'new/found)])]))

;; ============================================================

;; path-permits? : Path (Listof Symbol) -> Boolean
(define (path-permits? path need-perms)
  (define path-perms
    (with-handlers ([exn:fail:filesystem? (lambda (e) '())])
      (file-or-directory-permissions path)))
  (for/and ([p (in-list need-perms)]) (and (memq p path-perms) #t)))

;; file-b2sum : CompletePath -> B2
(define (file-b2sum path)
  (define out (open-output-bytes))
  (unless (parameterize ((current-output-port out))
            (system* "/usr/bin/b2sum" "-z" path))
    (error 'file-b2sum "failed: ~e" path))
  (define b2 (get-output-bytes out #f 0 B2HEXLEN))
  (unless (b2? b2) (error 'b2cat "invalid output from b2sum command"))
  b2)

;; read-b2sum-file : Path Path/#f -> (Listof (list Nat Path String))
(define (read-b2sum-file filepath basedir #:on-error [on-error #f])
  (define (default-handler lineno line)
    (log-b2cat-error "~a:~a: bad b2sum entry" filepath lineno))
  (let ([on-error (or on-error default-handler)])
    (call-with-input-file filepath
      (lambda (in) (read-b2sum-entries in basedir #:on-error on-error)))))

;; read-b2sum-entries : InputPort Path/#f -> (Listof (list Nat Path String))
(define (read-b2sum-entries in basedir #:on-error handle-error)
  (for/fold ([acc null] #:result (reverse acc))
            ([line (in-lines in)] [lineno (in-naturals 1)])
    (cond [(and (> (string-length line) (+ B2HEXLEN 2))
                (regexp-match? #rx"^[0-9a-z]*$" line 0 B2HEXLEN)
                (regexp-match? #rx"^ [ *]$" line B2HEXLEN (+ B2HEXLEN 2)))
           (define b2 (string->bytes/utf-8 (substring line 0 B2HEXLEN)))
           (define subpath1 (string->path (substring line (+ B2HEXLEN 2))))
           (define subpath2 (build-path (or basedir ".") subpath1))
           (define subpath (simplify-path subpath2 #f))
           (cons (list lineno subpath b2) acc)]
          [else (begin (handle-error lineno line) acc)])))

;; uerror : String Any ... -> (escapes)
(define (uerror fmt . args)
  (raise-user-error (apply format fmt args)))
