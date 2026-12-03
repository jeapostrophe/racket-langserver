#lang racket/base

;; Compiled bytecode loading policy for on-disk project modules (used when no
;; other open buffer has unsaved edits). Writes `.zo`/`.dep` files into
;; `compiled/racket-langserver`, leaving ordinary `compiled/` directories
;; untouched and keeping installed libraries on ordinary compiled loading.
(require racket/contract
         racket/set
         "../common/path-util.rkt"
         "cm-wrapper.rkt"
         "source-snapshot.rkt")

(provide Compile-Cache-Lock?
         make-compile-cache-lock
         (contract-out
           [call-with-compile-cache
            (->* ((-> any) #:cache? (-> path? boolean?))
                 (#:on-load (-> path? any)
                  #:compile-lock (or/c #f Compile-Cache-Lock?))
                 any)]))

(define compile-cache-subpath (build-path "compiled" "racket-langserver"))

;; Run `proc` with `compiled/racket-langserver` enabled for project modules.
;;
;; proc: thunk executed under the configured compilation/loading parameters.
;; cache?: predicate receiving a normalized path; returns #t for project files
;;   eligible for compiled caching (installed libraries are always skipped).
;; on-load: observer called with the resolved path of each loaded module file
;;   and each non-installed transitive dependency recorded in its `.dep` file.
;; compile-lock: shared compile gate from `make-compile-cache-lock` to
;;   serialize concurrent worker compilations, or `#f` for single-worker callers.
(define (call-with-compile-cache proc
                                 #:cache? cache?
                                 #:on-load [on-load void]
                                 #:compile-lock [compile-lock #f])
  (define (cacheable-module? source-path)
    (and (cache? source-path) (not (installed-library? source-path))))

  (define ordinary-load (current-load/use-compiled))
  (call-with-cm-compiler
    compile-cache-subpath
    #:compile? cacheable-module?
    #:lock compile-lock
    (lambda (compile-module! load-compiled-only)
      (define load-cached
        (make-cached-loader ordinary-load cacheable-module? compile-module! load-compiled-only
                            on-load))
      (parameterize ([current-load/use-compiled load-cached])
        (proc)))))

(define (make-cached-loader ordinary-load cacheable-module? compile-module! load-compiled-only
                            on-load)
  ;; Modules whose `compiled/racket-langserver` bytecode has been verified up to
  ;; date in this session.
  (define verified-modules (mutable-set))
  (define-values (notify-loaded! notify-cached-deps!)
    (make-dep-reporter cacheable-module? on-load))

  (define (ensure-compiled! source-path)
    (cond
      [(set-member? verified-modules source-path) 'compiled]
      [else
       (define status (compile-module! source-path))
       (when (eq? status 'compiled)
         (set-add! verified-modules source-path))
       status]))

  (define (load-module file source-path expected-module)
    (cond
      [(not (cacheable-module? source-path))
       (notify-loaded! source-path)
       (ordinary-load file expected-module)]
      [(not (file-exists? source-path))
       (notify-loaded! source-path)
       ;; Never fall back to orphaned `.zo` files when the source is gone.
       (load-module-from-source source-path expected-module)]
      [(compiled-only-probe? expected-module)
       ;; Only satisfy `(#f submod)` probes from cache after `source-path` has
       ;; been verified; otherwise return without declaring so Racket requests
       ;; the enclosing module instead of reading stale `compiled/`.
       (when (set-member? verified-modules source-path)
         (load-compiled-only file expected-module))]
      [else
       ;; Record the file before compiling so syntax errors still track it.
       (notify-loaded! source-path)
       (case (ensure-compiled! source-path)
         [(compiled)
          (notify-cached-deps! source-path)
          (load-compiled-only file expected-module)]
         [(read-only)
          ;; Unwritable cache directory: load from source without clearing
          ;; `use-compiled-file-paths` so nested libraries stay compiled.
          (load-module-from-source source-path expected-module)])]))

  ;; Racket's `current-load/use-compiled` receives `expected-module` as:
  ;; - `#f`: non-module `load` (delegate directly, skip normalization/caching)
  ;; - `(#f submod ...)`: compiled-only submodule probe
  ;; - symbol or `(symbol submod ...)`: normal module load
  (lambda (file expected-module)
    (if expected-module
        (load-module file (resolve-legacy-ss (normalize-load-path file)) expected-module)
        (ordinary-load file expected-module))))

(define (make-dep-reporter cacheable-module? on-load)
  (define walked-dep-files (mutable-set))
  (define notified-paths (mutable-set))
  (define read-deps (make-dep-reader compile-cache-subpath))

  (define (notify-loaded! path)
    (unless (set-member? notified-paths path)
      (set-add! notified-paths path)
      (on-load path)))

  ;; Warm `.zo` hits skip invoking `current-load/use-compiled` for compile-time
  ;; and indirect dependencies (such as `for-syntax` and `include`), so read
  ;; `.dep` metadata to report them anyway.
  (define (notify-cached-deps! source-path)
    (unless (set-member? walked-dep-files source-path)
      (set-add! walked-dep-files source-path)
      (for ([dep (in-list (read-deps source-path))])
        (define normalized (normalize-source-path (Recorded-Dep-path dep)))
        (define external? (Recorded-Dep-external? dep))
        (unless (installed-library? normalized)
          ;; External files (`include` / `register-external-file`) do not use
          ;; `.rkt` -> `.ss` module fallback and have no `.dep` file of their own.
          (define dep-path (if external? normalized (resolve-legacy-ss normalized)))
          (notify-loaded! dep-path)
          (when (and (not external?) (cacheable-module? dep-path))
            (notify-cached-deps! dep-path))))))

  (values notify-loaded! notify-cached-deps!))

(define (normalize-load-path path)
  (normalize-source-path (if (path? path) path (string->path path))))

;; `(#f submod-path)` asks to load a submodule only if compiled bytecode exists.
(define (compiled-only-probe? expected-module)
  (and (pair? expected-module) (not (car expected-module))))
