#lang racket/base

;; Adapter around `compiler/cm`, Racket `.dep` metadata, and module source/zo
;; loading. Encapsulates `compiler/cm` parameters, kill-safe compile locking,
;; read-only directory handling, and `.dep` decoding so callers implement pure
;; caching policy.
(require compiler/cm
         compiler/compilation-path
         racket/contract
         (only-in racket/list drop)
         racket/path
         setup/collects
         (only-in srfi/2 and-let*)
         "../common/path-util.rkt")

(provide Compile-Cache-Lock?
         (struct-out Recorded-Dep)
         (contract-out
           [make-compile-cache-lock (-> Compile-Cache-Lock?)]
           [call-with-cm-compiler
            (->* (path?
                   (-> (-> path? (or/c 'compiled 'read-only))
                       (-> path-string? any/c any)
                       any)
                   #:compile? (-> path? boolean?))
                 (#:lock (or/c #f Compile-Cache-Lock?))
                 any)]
           [make-dep-reader (-> path? (-> path? (listof Recorded-Dep?)))]
           [load-module-from-source (-> path? any/c any)]))

;; One entry decoded from a `.dep` file. `external?` is #t for `(ext . ...)`
;; entries (e.g., `include` or `register-external-file`).
(struct Recorded-Dep (path external?) #:transparent #:authentic)

;; Per-thread re-entrancy tokens `(cons lock thread)` so nested `for-syntax`
;; compilations re-enter without channel traffic, while child threads that
;; inherit the parameter do not falsely inherit lock ownership.
(define current-held-locks (make-parameter '()))

;; Opaque kill-safe, re-entrant compile gate backed by a single manager thread.
(struct Compile-Cache-Lock (manager acquire-ch release-ch) #:authentic)

;; Bind the gate manager thread to `(current-custodian)` once so killed worker
;; threads release their compile ownership without leaking monitor threads.
(define (make-compile-cache-lock)
  (define acquire-ch (make-channel))
  (define release-ch (make-channel))
  (define manager
    (thread
      (lambda ()
        (let idle ()
          (define holder (channel-get acquire-ch))
          (sync release-ch (thread-dead-evt holder))
          (idle)))))
  (Compile-Cache-Lock manager acquire-ch release-ch))

(define (call-with-compile-lock lock proc)
  (define token (cons lock (current-thread)))
  (cond
    [(or (not lock) (member token (current-held-locks)))
     (proc)]
    [else
     (dynamic-wind
       (lambda ()
         (sync (channel-put-evt (Compile-Cache-Lock-acquire-ch lock) (current-thread))
               (handle-evt (thread-dead-evt (Compile-Cache-Lock-manager lock))
                           (lambda (_) (error 'call-with-compile-lock "compile lock is closed")))))
       (lambda () (parameterize ([current-held-locks (cons token (current-held-locks))])
                    (proc)))
       (lambda ()
         (parameterize-break #f
           (sync (channel-put-evt (Compile-Cache-Lock-release-ch lock) #t)
                 (thread-dead-evt (Compile-Cache-Lock-manager lock))))))]))

;; Configure `compiler/cm` to write `.zo`/`.dep` files under `subpath` for
;; modules matching `compile?`, serialize compilations with `lock`, and invoke
;; `(proc compile-module! load-compiled-only)`.
;; `compile-module!` returns `'compiled` on success or `'read-only` on a
;; read-only directory (syntax/read and other errors raise as usual).
(define (call-with-cm-compiler subpath proc
                               #:compile? compile?
                               #:lock [lock #f])
  (define ordinary-load (current-load/use-compiled))
  (define compile-zo (make-caching-managed-compile-zo))

  (define (compile-module! source-path)
    (with-handlers ([exn:fail:filesystem:errno?
                     (lambda (e)
                       (if (read-only-errno? (exn:fail:filesystem:errno-errno e))
                           'read-only
                           (raise e)))])
      ;; Run `managed-compile-zo` directly under the compile gate rather than
      ;; wrapping CM's load handler, which skips compilation when the namespace
      ;; registry or `current-load/use-compiled` identity changes.
      (call-with-compile-lock lock (lambda () (compile-zo source-path)))
      'compiled))

  (define (load-compiled-only file expected-module)
    (parameterize ([use-compiled-file-paths (list subpath)])
      (ordinary-load file expected-module)))

  (parameterize ([use-compiled-file-paths (prepend-subpath subpath (use-compiled-file-paths))]
                 [current-path->mode #f]
                 [manager-skip-file-handler (make-skip-file-handler compile?)])
    (proc compile-module! load-compiled-only)))

(define (prepend-subpath subpath paths)
  (if (and (pair? paths) (equal? (car paths) subpath))
      paths
      (cons subpath paths)))

;; Return #f for compilable modules so `compiler/cm` compiles them, or a
;; `(mtime . sha1)` skip stamp for all other files.
;; `compiler/cm` only exports `(file-stamp-in-paths path dirs)`, which returns #f
;; unless `path` lies under one of `dirs`, and otherwise returns the stamp
;; telling `compiler/cm` to skip compiling `path`. Passing `(list parent-dir)`
;; guarantees the prefix check matches for any non-compilable file.
(define (make-skip-file-handler compile?)
  (lambda (path)
    (define source-path (normalize-source-path (if (path? path) path (string->path path))))
    (and-let* ([(not (compile? source-path))]
               [parent-dir (path-only source-path)])
      (file-stamp-in-paths source-path (list parent-dir)))))

;; POSIX EPERM/EACCES/EROFS; Windows ERROR_ACCESS_DENIED/ERROR_WRITE_PROTECT.
(define (read-only-errno? errno)
  (pair? (member errno '((1 . posix) (13 . posix) (30 . posix) (5 . windows) (19 . windows)))))

(define (load-module-from-source source-path expected-module)
  (parameterize ([current-load-relative-directory (path-only source-path)]
                 [current-module-declare-source source-path])
    ((current-load) source-path expected-module)))

;; Return a single-hop reader for `.dep` files under `subpath`.
(define (make-dep-reader subpath)
  (define collection-cache (make-hash))
  (lambda (source-path)
    (for*/list ([entry (in-list (read-raw-deps subpath source-path))]
                [dep (in-value (decode-dep-entry entry collection-cache))]
                #:when dep)
      dep)))

(define (dep-file-path subpath source-path)
  (parameterize ([use-compiled-file-paths (list subpath)])
    (define-values (dir name) (get-compilation-dir+name source-path))
    (path-add-extension (build-path dir name) #".dep")))

;; Read raw dependency entries after `(version machine sha1-pair)` from `.dep`,
;; returning `'()` when the `.dep` file is absent or unreadable.
(define (read-raw-deps subpath source-path)
  (define deps
    (with-handlers ([exn:fail:filesystem? (lambda (_) #f)]
                    [exn:fail:read? (lambda (_) #f)])
      (parameterize ([current-readtable #f])
        (call-with-input-file* (dep-file-path subpath source-path) read))))
  (if (and (list? deps) (>= (length deps) 3))
      (drop deps 3)
      '()))

;; Decode a `.dep` entry into `Recorded-Dep`, or `#f` if unrecognized.
(define (decode-dep-entry entry collection-cache)
  (define without-indirect
    (if (and (pair? entry) (eq? 'indirect (car entry)))
        (cdr entry)
        entry))
  (define-values (encoded external?)
    (if (and (pair? without-indirect) (eq? 'ext (car without-indirect)))
        (values (cdr without-indirect) #t)
        (values without-indirect #f)))
  (define raw-path (encoded-dep->path encoded collection-cache))
  (and raw-path (Recorded-Dep raw-path external?)))

(define (encoded-dep->path encoded collection-cache)
  (cond
    [(bytes? encoded) (bytes->path encoded)]
    [(and (pair? encoded) (eq? 'collects (car encoded)))
     (hash-ref! collection-cache encoded (lambda () (collects-relative->path encoded)))]
    [else #f]))
