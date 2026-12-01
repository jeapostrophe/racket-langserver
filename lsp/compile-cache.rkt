#lang racket/base

;; Compiled bytecode loading for on-disk project modules via `compiler/cm`
;; (used when no other open buffer has unsaved edits). Writes `.zo`/`.dep`
;; files into `compiled/racket-langserver` using a kill-safe compile lock,
;; leaving ordinary `compiled/` directories untouched and keeping installed
;; libraries on ordinary compiled loading.
(require compiler/cm
         compiler/depend
         racket/contract
         racket/match
         racket/path
         racket/set
         syntax/modread
         "../common/path-util.rkt"
         "source-snapshot.rkt")

(define compile-cache-lock/c (-> (or/c 'lock 'unlock) path? any))

(provide compile-cache-lock/c
         (contract-out
           [make-compile-cache-lock (-> compile-cache-lock/c)]
           [call-with-compile-cache
            (->* ((-> any) #:cache? (-> path? boolean?))
                 (#:on-load (-> path? any)
                  #:compile-lock (or/c #f compile-cache-lock/c))
                 any)]))

(define compile-cache-subpath (build-path "compiled" "racket-langserver"))

;; Bind the lock monitor to `(current-custodian)` once so killed worker
;; threads release their compile locks without leaking monitor threads.
(define (make-compile-cache-lock)
  (compile-lock->parallel-lock-client (make-compile-lock) (current-custodian)))

;; Run `proc` with `compiled/racket-langserver` enabled for project modules.
;;
;; proc: thunk executed under the configured compilation/loading parameters.
;; cache?: predicate receiving a normalized path; returns #t for project files
;;   eligible for compiled caching (installed libraries are always skipped).
;; on-load: observer called with the resolved path of each loaded module file
;;   and each cacheable transitive dependency recorded in its `.dep` file.
;; compile-lock: shared lock client from `make-compile-cache-lock` to serialize
;;   concurrent worker writes per `.zo`, or `#f` for single-worker callers.
(define (call-with-compile-cache proc
                                 #:cache? cache?
                                 #:on-load [on-load void]
                                 #:compile-lock [compile-lock #f])
  (define (cacheable-module? source-path)
    (and (cache? source-path) (not (installed-library? source-path))))

  ;; `compiler/cm` only deletes stale `.zo` files on `exn:get-module-code?`, not
  ;; on syntax/read errors, yet still unlocks and returns `#f` to waiters.
  ;; Re-run `managed-compile-zo` whenever `'lock` waited (`#f`) so a waiter
  ;; re-checks/re-compiles instead of loading a stale `.zo` left by a failure.
  ;; Use a monotonic counter so nested `for-syntax` compilations do not clear
  ;; an outer wait observation.
  (define lock-wait-count 0)
  (define effective-lock (or compile-lock (parallel-lock-client)))
  (define lock-client
    (and effective-lock
         (lambda (cmd zo-path)
           (define result (effective-lock cmd zo-path))
           (when (and (eq? cmd 'lock) (not result))
             (set! lock-wait-count (add1 lock-wait-count)))
           result)))

  (define compile-zo (make-caching-managed-compile-zo))

  (define (compile-cached! source-path)
    (let loop ()
      (define before lock-wait-count)
      (compile-zo source-path)
      (when (> lock-wait-count before)
        (set! compile-zo (make-caching-managed-compile-zo))
        (loop))))

  (define load-cached
    (make-cached-loader (current-load/use-compiled) cacheable-module? compile-cached! on-load))
  (parameterize ([use-compiled-file-paths (prepend-cache-path (use-compiled-file-paths))]
                 [current-path->mode #f]
                 [manager-skip-file-handler (make-skip-file-handler cacheable-module?)]
                 [parallel-lock-client lock-client]
                 [current-load/use-compiled load-cached])
    (proc)))

(define (prepend-cache-path paths)
  (if (and (pair? paths) (equal? (car paths) compile-cache-subpath))
      paths
      (cons compile-cache-subpath paths)))

;; Return #f for cacheable project modules so `compiler/cm` compiles them, or a
;; `(mtime . sha1)` skip stamp for all other files.
;; `compiler/cm` only exports `(file-stamp-in-paths path dirs)`, which returns #f
;; unless `path` lies under one of `dirs`, and otherwise returns the stamp
;; telling `compiler/cm` to skip compiling `path`. Passing `(list parent-dir)`
;; guarantees the prefix check matches for any non-cacheable file.
(define (make-skip-file-handler cacheable-module?)
  (lambda (path)
    (define source-path (normalize-source-path (if (path? path) path (string->path path))))
    (and (not (cacheable-module? source-path))
         (let ([parent-dir (path-only source-path)])
           (and parent-dir (file-stamp-in-paths source-path (list parent-dir)))))))

;; Build a `current-load/use-compiled` handler that refreshes cacheable project
;; bytecode before delegating to the underlying loader, and reports transitive
;; cacheable `.dep` dependencies to `on-load` so warm `.zo` hits still expose
;; indirect project modules (such as `for-syntax` and `include` dependencies).
;;
;; ordinary-load: underlying `current-load/use-compiled` handler to invoke.
;; cacheable-module?: predicate selecting project modules compiled via `compile-cached!`.
;; compile-cached!: compiles `source-path` and re-verifies if another worker held the lock.
;; on-load: observer called with each loaded module and cacheable `.dep` path.
(define (make-cached-loader ordinary-load cacheable-module? compile-cached! on-load)
  (define checked (mutable-set))
  (define walked-deps (mutable-set))
  (define reported-deps (mutable-set))

  (define (report-dep! path)
    (unless (set-member? reported-deps path)
      (set-add! reported-deps path)
      (on-load path)))

  (define (report-transitive-deps! source-path)
    (unless (set-member? walked-deps source-path)
      (set-add! walked-deps source-path)
      ;; `compiler/depend` already walks normal `.rkt` chains transitively, so
      ;; recursing on unchanged paths causes O(N^2) `.dep` reads. Only recurse
      ;; when `resolve-legacy-ss` rewrites `.rkt` -> `.ss` across a boundary
      ;; `compiler/depend` could not follow.
      (for ([raw-path (in-list (recorded-cache-deps source-path))])
        (define normalized (normalize-source-path raw-path))
        (when (cacheable-module? normalized)
          (define dep-path (resolve-legacy-ss normalized))
          (report-dep! dep-path)
          (if (equal? dep-path normalized)
              (set-add! walked-deps dep-path)
              (report-transitive-deps! dep-path))))))

  ;; `expected-module` is the module name Racket expects `file` to declare, or
  ;; `#f` for non-module loads (see `load-module-source?`).
  (lambda (file expected-module)
    (define requested (normalize-source-path (if (path? file) file (string->path file))))
    (define source-path (if expected-module (resolve-legacy-ss requested) requested))
    (cond
      [(not (cacheable-module? source-path))
       (when expected-module
         (report-dep! source-path))
       (ordinary-load file expected-module)]
      [(not expected-module)
       (ordinary-load file expected-module)]
      [(not (file-exists? source-path))
       (report-dep! source-path)
       ;; Never fall back to orphaned `.zo` files when the source is gone.
       (load-module-from-source source-path expected-module)]
      [(not (load-module-source? expected-module))
       ;; Only satisfy `(#f submod)` probes from cache after `source-path` has
       ;; been checked; otherwise return without declaring so Racket requests
       ;; the enclosing module instead of reading stale `compiled/` bytecode.
       (when (set-member? checked source-path)
         (parameterize ([use-compiled-file-paths (list compile-cache-subpath)])
           (ordinary-load file expected-module)))]
      [else
       (report-dep! source-path)
       (define cached?
         (with-handlers ([exn:fail:filesystem:errno?
                          (lambda (e)
                            (if (read-only-errno? (exn:fail:filesystem:errno-errno e))
                                #f
                                (raise e)))])
           (unless (set-member? checked source-path)
             ;; Run `managed-compile-zo` directly rather than wrapping CM's load
             ;; handler, which skips compilation when the namespace registry or
             ;; `current-load/use-compiled` identity changes.
             (compile-cached! source-path)
             (set-add! checked source-path))
           #t))
       (cond
         [cached?
          (report-transitive-deps! source-path)
          (parameterize ([use-compiled-file-paths (list compile-cache-subpath)])
            (ordinary-load file expected-module))]
         [else
          ;; Unwritable cache directory: load from source without clearing
          ;; `use-compiled-file-paths` so nested libraries stay compiled.
          (load-module-from-source source-path expected-module)])])))

(define (load-module-from-source source-path expected-module)
  (parameterize ([current-load-relative-directory (path-only source-path)]
                 [current-module-declare-source source-path])
    ((current-load) source-path expected-module)))

;; POSIX EPERM/EACCES/EROFS; Windows ERROR_ACCESS_DENIED/ERROR_WRITE_PROTECT.
(define (read-only-errno? errno)
  (member errno '((1 . posix) (13 . posix) (30 . posix) (5 . windows) (19 . windows))))

;; `expected-module` has one of three forms:
;; - `#f`: non-module `load` (skip)
;; - `(cons #f submod-path)`: compiled-only submodule probe (skip compiling)
;; - symbol or `(cons symbol submod-path)`: normal module load (may compile)
(define (load-module-source? expected-module)
  (match expected-module
    [#f #f]
    [(cons #f _) #f]
    [_ #t]))

;; Query transitive `.dep` entries strictly under `compile-cache-subpath` so
;; traversal stops at installed libraries (which have no `.dep` files there)
;; and never reads stale ordinary `compiled/` `.dep` files.
(define (recorded-cache-deps source-path)
  (parameterize ([use-compiled-file-paths (list compile-cache-subpath)])
    (with-module-reading-parameterization
      (lambda ()
        (module-recorded-dependencies source-path)))))
