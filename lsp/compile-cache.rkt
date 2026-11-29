#lang racket/base

;; Compiled bytecode loading for on-disk project modules via `compiler/cm`
;; (used when no other open buffer has unsaved edits). Writes `.zo`/`.dep`
;; files into `compiled/racket-langserver` using a kill-safe compile lock,
;; leaving ordinary `compiled/` directories untouched and keeping installed
;; libraries on ordinary compiled loading.
(require compiler/cm
         racket/contract
         racket/match
         racket/path
         racket/set
         "../common/path-util.rkt"
         "source-snapshot.rkt")

(define compile-cache-lock/c (-> (or/c 'lock 'unlock) path? any))

(provide compile-cache-subpath
         compile-cache-lock/c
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
;; on-load: observer called with the resolved path of each loaded module file.
;; compile-lock: shared lock client from `make-compile-cache-lock` to serialize
;;   concurrent worker writes per `.zo`, or `#f` for single-worker callers.
(define (call-with-compile-cache proc
                                 #:cache? cache?
                                 #:on-load [on-load void]
                                 #:compile-lock [compile-lock #f])
  (define (cacheable-module? source-path)
    (and (cache? source-path) (not (installed-library? source-path))))
  (define load-cached
    (make-cached-loader (current-load/use-compiled) cacheable-module? on-load))
  (parameterize ([use-compiled-file-paths (prepend-cache-path (use-compiled-file-paths))]
                 [manager-skip-file-handler (make-skip-file-handler cacheable-module?)]
                 [parallel-lock-client (or compile-lock (parallel-lock-client))]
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
    (define source-path (normalize-source-path path))
    (and (not (cacheable-module? source-path))
         (let ([parent-dir (path-only source-path)])
           (and parent-dir (file-stamp-in-paths source-path (list parent-dir)))))))

;; Build a `current-load/use-compiled` handler that refreshes cacheable project
;; bytecode before delegating to the underlying loader.
;;
;; ordinary-load: underlying `current-load/use-compiled` handler to invoke.
;; cacheable-module?: predicate selecting project modules compiled via `managed-compile-zo`.
;; on-load: observer called with the resolved path of each loaded module file.
(define (make-cached-loader ordinary-load cacheable-module? on-load)
  (define checked (mutable-set))
  ;; `expected-module` is the module name Racket expects `file` to declare, or
  ;; `#f` for non-module loads (see `load-module-source?`).
  (lambda (file expected-module)
    (define source-path (resolve-module-path file expected-module))
    (when expected-module
      (on-load source-path))
    (when (and (load-module-source? expected-module)
               (file-exists? source-path)
               (cacheable-module? source-path)
               (not (set-member? checked source-path)))
      ;; Run `managed-compile-zo` directly rather than wrapping CM's load
      ;; handler, which skips compilation when the namespace registry or
      ;; `current-load/use-compiled` identity changes.
      (managed-compile-zo source-path)
      (set-add! checked source-path))
    (ordinary-load file expected-module)))

;; `expected-module` has one of three forms:
;; - `#f`: non-module `load` (skip)
;; - `(cons #f submod-path)`: compiled-only submodule probe (skip compiling)
;; - symbol or `(cons symbol submod-path)`: normal module load (may compile)
(define (load-module-source? expected-module)
  (match expected-module
    [#f #f]
    [(cons #f _) #f]
    [_ #t]))

;; Normalize `file` and apply Racket's `.rkt` -> `.ss` fallback when the
;; requested `.rkt` file does not exist on disk.
(define (resolve-module-path file expected-module)
  (define requested (simple-form-path file))
  (define legacy (path-replace-extension requested #".ss"))
  (if (and expected-module
           (equal? (path-get-extension requested) #".rkt")
           (not (file-exists? requested))
           (file-exists? legacy))
      legacy
      requested))
