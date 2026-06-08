#!/usr/bin/env racket

#lang racket/base
(require racket/match
         racket/system
         racket/cmdline
         racket/pretty
         racket/path
         db/base
         db/sqlite3
         sql)

(define-logger b2cat)

;; ----------------------------------------
;; Commands

(define usage-text #<<EOF
b2cat <subcommand> [<args>]

  Tool for managing a catalog of files, where a file's content is
  identified by its BLAKE2B-512 hash. See also b2sum.

Subcommands:

  init          initialize database
  catalog       update catalog db from filesystem & b2sum files
  uncatalog     remove entries from catalog (w/o looking at filesystem)
  record        create b2sum file for directory contents
  check         compare files against catalog

Files:

  $RKT_PREF_DIR/b2cat.db
      SQLite database storing paths and b2sum hashes.

  dir.b2sum, .b2sum
      Stores mapping of paths to b2sum hashes for current directory.
      Read by catalog and record commands; created and updated by record.

  <prefix>.b2sum
      Stores b2sum hashes for content that may not be currently located
      on the filesystem. Uses include removable media (such as external
      hard drives or optical discs), cloud backups, etc.
EOF
  )

(module+ main
  (run-command
   (vector->list
    (current-command-line-arguments))))

(define (run-command args)
  (match args
    [(list* "init" rest)
     (run-init rest)]
    [(list* "catalog" rest)
     (run-catalog rest)]
    [(list* "uncatalog" rest)
     (run-uncatalog rest)]
    [(list* "record" rest)
     (run-record rest)]
    [(list* "check" rest)
     (run-check rest)]
    [(list* "dump-catalog" rest)
     (run-dump-catalog rest)]
    [(list* (or "-h" "--help") rest)
     (show-usage)]
    [(list* subcommand rest)
     (if (regexp-match? #rx"^-" subcommand)
         (raise-user-error "missing subcommand")
         (raise-user-error (format "unrecognised subcommand: ~e" subcommand)))]
    [else
     (raise-user-error (format "missing subcommand"))]))

(define (show-usage)
  (write-string usage-text))

(define (make-program-name subcommand)
  (format "b2db.rkt ~a" subcommand))

(define (run-init args)
  (command-line
   #:program (make-program-name "init")
   #:argv args
   #:args ()
   (define db (open-db 'create))
   (parameterize ((current-db db))
     (db-init!))
   (disconnect db)))

(define (run-catalog args)
  (define the-label #"")
  (command-line
   #:program (make-program-name "catalog")
   #:argv args
   #:once-each
   [("-x" "--exclude")
    regexp
    "Exclude files and directories matching regular expression"
    (current-exclude (cons (pregexp regexp) (current-exclude)))]
   [("--xh" "--exclude-hidden")
    "Exclude hidden files and directories"
    (current-exclude (cons dotfile-rx (current-exclude)))]
   [("-l" "--label")
    label "Set label for catalog entries"
    (set! the-label (string->bytes/utf-8 label))]
   #:args file-or-directory
   (define db (open-db 'create))
   (define roots file-or-directory)
   (parameterize ((current-db db)
                  (current-label the-label))
     (db-init!)
     (for ([path (in-list roots)])
       (define cpath (path->complete-path (string->path path)))
       (catalog-path (simplify-path cpath #f))))
   (disconnect db)))

(define (run-uncatalog args)
  (define the-label #"")
  (define dry-run? #f)
  (command-line
   #:program (make-program-name "uncatalog")
   #:argv args
   #:once-each
   [("--dry-run") "Do not delete entries" (set! dry-run? #t)]
   [("-l" "--label")
    label "Set label for catalog entries"
    (set! the-label (string->bytes/utf-8 label))]
   #:args file-or-directory
   (define db (open-db 'create))
   (define roots file-or-directory)
   (parameterize ((current-db db)
                  (current-label the-label))
     (db-init!)
     (for ([root (in-list roots)])
       (define path (simplify-path (path->complete-path root) #f))
       (uncatalog-path path #:dry-run? dry-run?)))))

(define (run-check args)
  (command-line
   #:program (make-program-name "check")
   #:argv args
   #:once-any
   [("--rd" "--report-detail") "Report both content and path status (default)"
                               (current-check-report report:detail)]
   [("--rc" "--report-content") "Report content status"
                                (current-check-report report:content)]
   [("--rp" "--report-path") "Report path status"
                             (current-check-report report:path)]
   #:args file-or-directory
   (define db (open-db 'create))
   (parameterize ((current-db db))
     (db-init!)
     (for ([root (in-list file-or-directory)])
       #;(define path1 (path->complete-path root))
       (define path (simplify-path root #f))
       (define found? (check-path path))
       (when found?
         (report-check 'found-tree path))))
   (disconnect db)))

(define (run-record args)
  (define the-b2sum-file #f)
  (command-line
   #:argv args
   #:once-each
   [("-p" "--progress")
    "Show progress"
    (current-progress-port (current-output-port))]
   [("--name") b2sum-file
    "Name of b2sum file (default: 'dir.b2sum')"
    (let ([name (string->path b2sum-file)])
      (unless (path-element? name)
        (raise-user-error "invalid name: ~s" b2sum-file))
      (set! the-b2sum-file name))]
   [("--xh" "--exclude-hidden")
    "Exclude hidden files and directories"
    (current-exclude (cons dotfile-rx (current-exclude)))]
   #:args directory
   (define dirs directory)
   (for ([dir (in-list dirs)])
     (unless (directory-exists? dir)
       (raise-user-error "directory does not exist: ~a" dir))
     (parameterize ((current-directory dir))
       (record-b2sum the-b2sum-file)))))

(define (run-dump-catalog args)
  (command-line
   #:argv args
   #:args ()
   (define db (open-db 'read-only))
   (parameterize ((current-db db))
     (pretty-write
      (query-rows (get-db 'dump-catalog)
        (select #:from b2sums #:values prefix path mtime b2
                #:order-by prefix path))))
   (disconnect db)))

;; ----------------------------------------
;; Parameters

(define current-db-path
  (make-parameter
   (build-path (find-system-path 'pref-dir) "b2cat.db")))

(define report:detail '(unmodified
                        modified/found modified/not-found
                        new/found new-not-found))
(define report:content '(found not-found))
(define report:path '(unmodified modified new))
(define current-check-report (make-parameter report:detail))

(define current-follow-links? (make-parameter #t))
(define current-ignore-unreadable? (make-parameter #f))
(define current-trust-mtime? (make-parameter #t))

;; When traversing a directory (for catalog or scan), read "dir.b2sum" (or
;; alternates listed below) and trust an entry for `subpath` when
;; - (current-trust-dir-b2sum?) is true, AND
;; - (current-trust-mtime?) is true, AND
;; - `subpath` is an existing file, AND
;; - its mtime is no later than the mtime of "dir.b2sum".
(define current-trust-dir-b2sum? (make-parameter #t))
(define default-dir-b2sum-names '("dir.b2sum" ".b2sum"))
(define current-dir-b2sum-files
  (make-parameter (map string->path default-dir-b2sum-names)))

;; When traversing a directory for catalog, read .b2sum files (other than
;; "dir.b2sum" or alternates) and catalog its contents with .b2sum file path as
;; a prefix.
(define current-read-b2sum-files? (make-parameter #f))

;; When traversing a directory (for catalog or scan), exclude directory entries
;; appearing in `(current-exclude)`.
(define current-exclude (make-parameter '())) ;; (Listof (U Regexp PathElem))
(define dotfile-rx #rx#"^[.]")

(define current-db (make-parameter #f))
(define current-label (make-parameter #""))

;; current-b2hash : Parameter of Hash[Path => FileInfo]
(define current-b2hash (make-parameter (hash)))

;; get-db : -> Connection
(define (get-db [who 'get-db])
  (or (current-db)
      (error who "db connection not set")))

;; get-dir-b2sum-file : (Listof PathElement) -> PathElement/#f
;; Get b2sum file for directory contents (if trusted).
(define (get-dir-b2sum-file entries)
  (and (current-trust-dir-b2sum?)
       (for/or ([b2sum-file (in-list (current-dir-b2sum-files))])
         (and (member b2sum-file entries) b2sum-file))))

;; exclude? : Path PathElem -> Boolean
;; Exclude directory entry from processing?
(define (exclude? dir path)
  (for/or ([exclude (in-list (current-exclude))])
    (cond [(path? exclude) (equal? path exclude)]
          [(byte-regexp? exclude) (regexp-match? exclude path)]
          [else (error 'exclude? "bad: ~e" exclude)])))

;; ----------------------------------------
;; Data

;; Label = Bytes
;; Represents a medium in which a catalogued path is located.
;; - #"" represents "on permanent filesystem"
;; - other labels represent removable media, etc

;; CatPath = Path | Bytes
;; Represents catalogued item, relative to some medium.
;; - absolute path (starts with "/") -- represents file (label is #"")
;; - absolute path || 0 || path -- represents entry in .b2sum file
;;   (1) absolute path indicates the .b2sum file
;;   (2) path of entry within .b2sum file (usually relative)
;;   Note: dir.b2sum file entries are stored as ordinary paths

;; catpath->bytes : CatPath -> Bytes
(define (catpath->bytes cpath)
  (cond [(path? cpath) (path->bytes cpath)]
        [(bytes? cpath) cpath]
        [else (raise-argument-error 'catpath->bytes "(or/c path? bytes?)" cpath)]))

;; catpath-join : CatPath Catpath -> Bytes
(define (catpath-join b2file subpath)
  (bytes-append (catpath->bytes b2file) #"\0" (catpath->bytes subpath)))

;; catpath-split : CatPath -> (U Path (cons Path Path))
(define (catpath-split cpath)
  (cond [(path? cpath) cpath]
        [(bytes? cpath)
         (cond [(for/first ([i (in-naturals)] [b (in-bytes cpath)] #:when (= b 0))
                  i)
                => (lambda (i)
                     (cons (bytes->path (subbytes cpath 0 i))
                           (bytes->path (subbytes cpath (add1 i)))))]
               [else (bytes->path cpath)])]
        [else (raise-argument-error 'catpath-split "(or/c path? bytes?)" cpath)]))

;; B2 = Bytes[B2HEXLEN], hex encoded
(define B2HEXLEN (* 2 (quotient 512 8)))

(define (b2? v)
  (and (bytes? v) (= (bytes-length v B2HEXLEN))))

(define (b2=? x y)
  (unless (b2? x) (raise-argument-error 'b2=? "b2?" x))
  (unless (b2? y) (raise-argument-error 'b2=? "b2?" y))
  (equal? x y))

;; FileInfo = (fileinfo Integer B2)
(struct fileinfo (mtime b2) #:prefab)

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

;; fs-get-fileinfo : Path -> FileInfo
;; Get file info, using b2hash (if trusted) or filesystem.
(define (fs-get-fileinfo path)
  (define now-mtime (file-or-directory-modify-seconds path))
  (or (b2hash-get-fileinfo path now-mtime)
      (fileinfo now-mtime (file-b2sum path))))

;; b2hash-get-fileinfo : Path Integer -> (U FileInfo #f)
(define (b2hash-get-fileinfo path now-mtime)
  (cond [(and (current-trust-mtime?) (hash-ref (current-b2hash) path #f))
         => (lambda (b2fi)
              (define b2fi-mtime (fileinfo-mtime b2fi))
              (and (<= now-mtime b2fi-mtime) b2fi))]
        [else #f]))

;; b2hash-get-b2 : Path Integer -> (U B2 #f)
(define (b2hash-get-b2 path now-mtime)
  (cond [(b2hash-get-fileinfo path now-mtime) => fileinfo-b2]
        [else #f]))

;; ----------------------------------------
;; Database

(define (open-db [mode 'read-only])
  (sqlite3-connect #:mode mode #:database (current-db-path)))

(define (db-init!)
  (define db (get-db 'db-init))
  (query-exec db
    (string-append
     "CREATE TABLE IF NOT EXISTS b2sums ("
     " label BLOB NOT NULL, path BLOB NOT NULL,"
     " mtime INTEGER NOT NULL, b2 BLOB NOT NULL,"
     " PRIMARY KEY (label, path))"))
  (query-exec db
    "CREATE INDEX IF NOT EXISTS b2sums_b2 ON b2sums (b2)")
  (void))

(define (db-lookup-b2 b2)
  (query-rows (get-db 'db-lookup-b2)
    "SELECT label, path FROM b2sums WHERE b2 = ?" b2))

(define (db-get-fileinfo cpath #:label [label (current-label)])
  (define db (get-db 'db-get-fileinfo))
  (match (query-maybe-row db
           "SELECT mtime, b2 FROM b2sums WHERE label = ? AND path = ?"
           label (catpath->bytes cpath))
    [(vector mtime b2)
     (fileinfo mtime b2)]
    [#f #f]))

(define (db-set-fileinfo! cpath info #:mode [mode #f] #:label [label (current-label)])
  (define db (get-db 'db-set-fileinfo!))
  (match-define (fileinfo mtime b2) info)
  (let loop ([mode mode])
    (case mode
      [(update)
       (query-exec db
         "UPDATE b2sums SET mtime = ?, b2 = ? WHERE label = ? AND path = ?"
         mtime b2 label (catpath->bytes cpath))]
      [(insert)
       (query-exec db
         "INSERT INTO b2sums (label, path, mtime, b2) VALUES (?, ?, ?, ?)"
         label (catpath->bytes cpath) mtime b2)]
      [else (loop (if (db-get-fileinfo cpath #:label label) 'update 'insert))])))

;; ----------------------------------------

;; uncatalog-path : CompletePath -> Void
(define (uncatalog-path rootp
                        #:label [label (current-label)]
                        #:dry-run? [dry-run? #f])
  (define db (get-db 'uncatalog-path))
  (define root (path->bytes rootp))
  (define root/ (if (regexp-match? #rx#"/$" root) root (bytes-append root #"/")))
  (define root0 (bytes-append root #"\0"))
  (when #t ;; dry-run?
    (pretty-print
     (query-rows db
       (string-append "SELECT label, path FROM b2sums WHERE label = ? AND ("
                      "path = ? OR substr(path, ?) = ? OR substr(path, ?) = ?)")
       label root (bytes-length root/) root/ (bytes-length root0) root0)))
  (unless dry-run?
    (query-exec db
      "DELETE FROM b2sums WHERE label = ? AND path = ?"
      label root)
    (query-exec db
      "DELETE FROM b2sums WHERE label = ? AND substr(path,?) = ?"
      label (bytes-length root/) root/)
    (query-exec db
      "DELETE FROM b2sums WHERE label = ? AND substr(path,?) = ?"
      label (bytes-length root0) root0)))

;; ----------------------------------------
;; Catalog -- read filesystem, write to db

;; Paths are absolute if label is empty (usual case), but may be relative if
;; label is non-empty (note: must set current directory, then).

;; catalog-path : Path -> Void
(define (catalog-path path)
  (cond [(and (not (current-follow-links?)) (link-exists? path))
         (void)]
        [(directory-exists? path)
         (cond [(path-permits? path '(read execute))
                (catalog-directory path)]
               [else
                (log-b2cat-error "unreadable directory: ~e" path)
                (void)])]
        [(file-exists? path)
         (cond [(path-permits? path '(read))
                (catalog-file path)]
               [else
                (log-b2cat-error "unreadable file: ~e" path)
                (void)])]
        [else (error 'catalog-path "path does not exist: ~e" path)]))

;; catalog-directory : Path -> Void
(define (catalog-directory dir)
  (define entries (directory-list dir #:build? #f))
  (cond [(get-dir-b2sum-file entries)
         => (lambda (b2sum-file)
              (call/b2sum (build-path dir b2sum-file) dir
                          (lambda () (catalog-directory* dir entries))))]
        [else (catalog-directory* dir entries)]))

;; catalog-directory* : Path (Listof PathElem) -> Void
(define (catalog-directory* dir entries)
  (for ([entry (in-list entries)] #:unless (exclude? dir entry))
    (catalog-path (build-path dir entry))))

;; catalog-file : Path -> Void
(define (catalog-file path)
  (when (and (current-read-b2sum-files?)
             (regexp-match? #rx#"[.]b2sum$" path)
             (not (member (file-name-from-path path) (current-dir-b2sum-files))))
    (log-b2cat-debug "catalog-file: including b2sum file: ~e" path)
    (catalog-b2sum-file path))
  (catalog-normal-file path))

;; catalog-b2sum-file : Path -> Void
(define (catalog-b2sum-file b2filepath)
  (log-b2cat-debug "catalog-b2sum: processing ~e" b2filepath)
  (define now-mtime (file-or-directory-modify-seconds b2filepath))
  (define entries (read-b2sum-file b2filepath #f))
  (for ([entry (in-list entries)])
    (match-define (list lineno subpath b2) entry)
    (define joinedpath (catpath-join b2filepath subpath))
    (match (db-get-fileinfo joinedpath)
      [(fileinfo rec-mtime rec-b2)
       (when (> now-mtime rec-mtime)
         (log-b2cat-debug "catalog-b2sum: update ~e > ~e" b2filepath subpath)
         (db-set-fileinfo! joinedpath (fileinfo now-mtime b2) #:mode 'update))]
      [#f
       (log-b2cat-debug "catalog-b2sum: add ~e > ~e" b2filepath subpath)
       (db-set-fileinfo! joinedpath (fileinfo now-mtime b2) #:mode 'insert)])))

;; catalog-normal-file : CompletePath -> Void
(define (catalog-normal-file path)
  (define now-mtime (file-or-directory-modify-seconds path))
  (define (recatalog! #:mode mode #:b2 now-b2)
    (let ([now-b2 (or now-b2 (file-b2sum path))])
      (define info (fileinfo now-mtime now-b2))
      (db-set-fileinfo! path info #:mode mode)))
  (match (db-get-fileinfo path)
    [(fileinfo rec-mtime rec-b2)
     (cond [(and (current-trust-mtime?) (<= now-mtime rec-mtime))
            (void)]
           [else
            (define now-b2 (file-b2sum/cache path now-mtime))
            (unless (equal? rec-b2 now-b2)
              (log-b2cat-debug "catalog-file update ~e" path)
              (recatalog! #:mode 'update #:b2 now-b2))])]
    [#f
     (log-b2cat-debug "catalog-file add ~e" path)
     (recatalog! #:mode 'insert #:b2 (file-b2sum/cache path now-mtime))]))

;; call/b2sum : Path Path/#f (-> X) -> X
(define (call/b2sum b2sum-path dirprefix proc)
  (define mtime (file-or-directory-modify-seconds b2sum-path))
  (define b2entries (read-b2sum-file b2sum-path dirprefix))
  (define new-b2hash (b2hash-merge (current-b2hash) mtime b2entries))
  (parameterize ((current-b2hash new-b2hash)) (proc)))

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

;; path-permits? : Path (Listof Symbol) -> Boolean
(define (path-permits? path need-perms)
  (define path-perms
    (with-handlers ([exn:fail:filesystem? (lambda (e) '())])
      (file-or-directory-permissions path)))
  (for/and ([p (in-list need-perms)]) (and (memq p path-perms) #t)))

;; file-b2sum/cache : Path Integer -> B2
(define (file-b2sum/cache path now-mtime)
  (or (b2hash-get-b2 path now-mtime)
      (file-b2sum path)))

;; file-b2sum : CompletePath -> String
(define (file-b2sum path)
  (define out (open-output-bytes))
  (unless (parameterize ((current-output-port out))
            (system* "/usr/bin/b2sum" path))
    (error 'file-b2sum "failed: ~e" path))
  (get-output-bytes out #f 0 B2HEXLEN))

;; ----------------------------------------
;; Check -- read filesystem & db, compare

;; Paths are relative to current directory.

;; check-path-root : Path -> Void
(define (check-path-root path)
  (call/delayed-report
   (lambda ()
     (define found? (check-path path))
     (report-check (if found? 'tree-found 'tree-not-found) path))))

;; check-path : Path -> Boolean
(define (check-path path)
  (cond [(and (not (current-follow-links?)) (link-exists? path))
         #t]
        [(directory-exists? path)
         (cond [(path-permits? path '(read execute))
                (check-directory path)]
               [else
                (unless (current-ignore-unreadable?)
                  (log-b2cat-error "unreadable directory: ~e" path))
                #t])]
        [(file-exists? path)
         (cond [(path-permits? path '(read))
                (check-file path)]
               [else
                (unless (current-ignore-unreadable?)
                  (log-b2cat-error "unreadable file: ~e" path))
                #t])]
        [else (error 'check-path "path does not exist: ~e" path)]))

;; check-directory : Path -> Boolean
(define (check-directory dir)
  (define entries (directory-list dir #:build? #f))
  (cond [(get-dir-b2sum-file)
         => (lambda (b2sum-file)
              (define b2sum-path (build-path dir b2sum-file))
              (call/b2sum b2sum-path dir (lambda () (check-directory* dir entries))))]
        [else (check-directory* dir entries)]))

;; check-directory* : Path (Listof PathElem) -> Boolean
(define (check-directory* dir entries)
  (call/delayed-report
   (lambda ()
     (for ([entry (in-list entries)] #:unless (exclude? entry))
       (define path (build-path dir entry))
       (define found? (check-path path))
       (report-check (if found? 'tree-found 'tree-not-found) path)))))

;; check-file : Path -> Boolean
(define (check-file path)
  ;; (log-b2cat-debug "checking file ~a" path)
  (define file-mtime (file-or-directory-modify-seconds path))
  (define now-fi (or (b2hash-get-fileinfo path file-mtime)
                     (fileinfo file-mtime (file-b2sum path))))
  (define rec-fi (db-get-fileinfo (simplify-path (path->complete-path path) #f)))
  (define (get-found?) (pair? (db-lookup-b2 (fileinfo-b2 now-fi))))
  (define status (fileinfo-change rec-fi now-fi get-found? #:path path))
  (report-check status path))

;; fileinfo-change : (U FileInfo #f) FileInfo (-> Boolean) -> Symbol
(define (fileinfo-change rec-fi now-fi get-found? #:path [path #f])
  (match now-fi
    [(fileinfo now-mtime now-b2)
     (match rec-fi
       [(fileinfo rec-mtime rec-b2)
        (when (> rec-mtime now-mtime)
          (log-b2cat-error "recorded mtime later than current mtime for ~a"
                           (or path "<unknown path>")))
        (cond [(b2=? now-b2 rec-b2) 'unmodified]
              [(get-found?) 'modified/found]
              [else 'modified/not-found])]
       [#f
        (cond [(get-found?) 'new/found]
              [else 'new/not-found])])]))

;; Delayed Reporting

;; current-delayed-found : Parameter of (Listof (Boxof (U #f (Listof Path))))
(define current-delayed-found (make-parameter null))

;; call/delayed-report : (-> Void) -> Boolean
(define (call/delayed-report proc)
  (define b (box null))
  (parameterize ((current-delayed-found (cons b (current-delayed-found))))
    (proc)
    (and (unbox b) #t)))

(define (flush-delayed-found!)
  (define report? (memq 'tree-found (current-check-report)))
  (for ([b (in-list (reverse (current-delayed-found)))])
    (define rfound (unbox b))
    (when rfound
      (when report?
        (for ([found (in-list (reverse rfound))])
          (report-check* 'tree-found found))))
    (set-box! b #f)))

(define (report-check mode path)
  (case mode
    [(tree-found)
     (define b (car (current-delayed-found)))
     (define rfound (unbox b))
     (cond [rfound (begin (set-box! b (cons path rfound)) #t)]
           [else (report-check* 'tree-found path)])]
    [(tree-not-found)
     (begin (flush-delayed-found!) #f)]
    [else (report-check* mode path)]))

(define (report-check* mode path)
  (match (assoc mode report-modes)
    [(list _ indicator submodes found?)
     (cond [(memq mode (current-check-report))
            (define dir-suffix?
              (and (memq mode '(tree-found tree-not-found))
                   (not (regexp-match? #rx"/$" path))
                   (directory-exists? path)))
            (printf "~a ~a~a\n" indicator path (if dir-suffix? "/" ""))]
           [else
            ;; Note: want to execute all submodes, avoid short-circuit
            (for/fold ([found? #f]) ([submode (in-list submodes)])
              (or (report-check* mode path) found?))])]
    [#f (error 'report-check* "invalid mode: ~e" mode)]))

(define report-modes
  '(;; Detail
    (unmodified/found   "==" (unmodified found)   #t)
    (modified/found     "=!" (modified found)     #t)
    (modified/not-found "+!" (modified not-found) #f)
    (new/found          "=+" (new found)          #t)
    (new/not-found      "++" (new not-found)      #f)
    ;; Tree Content
    (tree-found         "= " () #t)
    (tree-not-found     "+ " () #f)
    ;; Content
    (found              "= " () #t)
    (not-found          "+ " () #f)
    ;; Path
    (unmodified         " =" () #f)
    (modified           " !" () #f)
    (new                " +" () #f)))

;; ----------------------------------------
;; Record -- write to filesystem (read from db)

(define current-progress-port (make-parameter #f))
(define current-record-report (make-parameter '(add same update)))

;; record-b2sum : Path/#f -> Void
;; If b2sum-file is #f, try to choose from directory contents.
;; Works on current directory.
(define (record-b2sum b2sum-file0)
  (define entries (directory-list (current-directory) #:build? #f))
  (define b2sum-file
    (or b2sum-file0
        (get-dir-b2sum-file entries)
        (let ([fs (current-dir-b2sum-files)]) (and (pair? fs) (car fs)))))
  (define in-mtime
    (if (file-exists? b2sum-file) (file-or-directory-modify-seconds b2sum-file) 0))
  (define b2entries
    (if (file-exists? b2sum-file) (read-b2sum-file b2sum-file #f) null))
  (define new-b2hash (b2hash-merge (current-b2hash) in-mtime b2entries))
  (parameterize ((current-b2hash new-b2hash))
    (call-with-output-file b2sum-file #:exists 'truncate/replace
      (lambda (out)
        (parameterize ((current-output-port out))
          (for ([entry (in-list entries)]
                #:when (and (not (equal? entry b2sum-file))
                            (not (exclude? (current-directory) entry))))
            (record-path entry)))))))

;; record-path : Path -> Void
(define (record-path path)
  (cond [(and (not (current-follow-links?)) (link-exists? path))
         (void)]
        [(directory-exists? path)
         (cond [(path-permits? path '(read execute))
                (record-directory path)]
               [else
                (log-b2cat-error "unreadable directory: ~e" path)
                (void)])]
        [(file-exists? path)
         (cond [(path-permits? path '(read))
                (record-file path)]
               [else
                (log-b2cat-error "unreadable file: ~e" path)
                (void)])]
        [else (error 'record-path "path does not exist: ~e" path)]))

;; record-directory : Path -> Void
(define (record-directory dir)
  (define entries (directory-list dir #:build? #f))
  ;; FIXME: option to extend b2hash with local dir-b2sum files?
  ;; FIXME: option to exclude files listed in sub-dir-b2sum files?
  (for ([entry (in-list entries)] #:unless (exclude? entry))
    (record-path (build-path dir entry))))

;; record-file : Path -> Void
(define (record-file path)
  (define now-mtime (file-or-directory-modify-seconds path))
  (match (hash-ref (current-b2hash) path #f)
    [(fileinfo rec-mtime rec-b2)
     (cond [(and (current-trust-mtime?)
                 (>= rec-mtime now-mtime))
            ;; Note: rec-mtime might be from this file or from b2sum file
            (record! path rec-b2 'same)]
           [else
            (define now-b2 (file-b2sum path))
            (record! path now-b2 (if (equal? rec-b2 now-b2) 'same 'update))])]
    [#f (record! path (file-b2sum path) 'add)]))

;; record! : Path String Symbol -> Void
(define (record! path b2 mode)
  (printf "~a  ~a\n" b2 path)
  (flush-output)
  (let ([out (current-progress-port)])
    (when (and out (memq mode (current-record-report)))
      (define indicator
        (case mode
          [(add) "+"]
          [(same) "="]
          [(update) "!"]))
      (fprintf out "~a ~a\n" indicator path))))
