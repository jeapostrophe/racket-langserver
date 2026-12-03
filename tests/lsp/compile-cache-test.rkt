#lang racket/base

(module+ test
  (require rackunit
           racket/async-channel
           racket/file
           racket/path
           racket/port
           racket/set
           compiler/cm
           "../../lsp/compile-cache.rkt"
           "../../common/path-util.rkt")

  (define (with-temp-dir name proc)
    (define root (make-temporary-file (format "~a~~a" name) 'directory))
    (dynamic-wind
      void
      (lambda () (proc root))
      (lambda () (delete-directory/files root))))

  (define (write-text path text)
    (make-parent-directory* path)
    (call-with-output-file path #:exists 'replace
      (lambda (out) (display text out))))

  (define (require-in-fresh-namespace path)
    (parameterize ([current-namespace (make-base-namespace)])
      (dynamic-require path 'stamp)))

  ;; Record raw `p` values from `#:on-load` without re-normalizing them so
  ;; callers catch lexical-vs-symlink path mismatches directly.
  (define (load-cached-stamp root target)
    (define loaded (mutable-set))
    (define val
      (call-with-compile-cache
        #:cache? (lambda (p) (directory-contains? root p))
        #:on-load (lambda (p) (set-add! loaded p))
        (lambda () (require-in-fresh-namespace target))))
    (values val loaded))

  (test-case "writes cache to compiled/racket-langserver and leaves compiled untouched"
    (with-temp-dir
      "compile-cache-isolated"
      (lambda (root)
        (define dep (build-path root "dep.rkt"))
        (define consumer (build-path root "consumer.rkt"))
        (write-text dep "#lang racket/base\n(provide val)\n(define val 'ok)\n")
        (write-text consumer "#lang racket/base\n(require \"dep.rkt\")\n(provide stamp)\n(define stamp val)\n")
        (define-values (result loaded) (load-cached-stamp root consumer))
        (check-equal? result 'ok)
        (check-true (file-exists? (build-path root "compiled" "racket-langserver" "dep_rkt.zo")))
        (check-true (file-exists? (build-path root "compiled" "racket-langserver" "dep_rkt.dep")))
        (check-false (file-exists? (build-path root "compiled" "dep_rkt.zo")))
        (check-true (set-member? loaded (normalize-source-path dep)))
        (check-true (set-member? loaded (normalize-source-path consumer))))))

  (test-case "ignores stale compiled/ and recompiles transitively on disk changes"
    (with-temp-dir
      "compile-cache-transitive"
      (lambda (root)
        (define (leaf-text sym)
          (format "#lang racket/base\n(provide stamp)\n(define stamp '~a)\n" sym))

        (define leaf (build-path root "leaf.rkt"))
        (define bridge (build-path root "bridge.rkt"))
        (define consumer (build-path root "consumer.rkt"))
        (write-text leaf (leaf-text 'old))
        (write-text bridge
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base \"leaf.rkt\"))\n"
                      "(provide stamp)\n"
                      "(define-syntax (bake stx) (datum->syntax stx (list 'quote stamp)))\n"
                      "(define stamp (bake))\n"))
        (write-text consumer
                    "#lang racket/base\n(require \"bridge.rkt\")\n(provide stamp)\n")
        (parameterize ([current-namespace (make-base-namespace)])
          (managed-compile-zo bridge))
        (check-true (file-exists? (build-path root "compiled" "bridge_rkt.zo")))

        (define (backdate! path [seconds 10])
          (when (file-exists? path)
            (file-or-directory-modify-seconds
              path (- (current-seconds) seconds))))

        (define (backdate-compiled! dir)
          (for ([sub (in-list (list (build-path dir "compiled")
                                    (build-path dir "compiled" "racket-langserver")))]
                #:when (directory-exists? sub))
            (for ([f (in-list (directory-list sub #:build? #t))]
                  #:when (file-exists? f))
              (backdate! f))))

        (write-text leaf (leaf-text 'v1))
        (backdate-compiled! root)
        (define-values (v1 _) (load-cached-stamp root consumer))
        (check-equal? v1 'v1)

        (write-text leaf (leaf-text 'v2))
        (backdate-compiled! root)
        (define-values (v2 _2) (load-cached-stamp root consumer))
        (check-equal? v2 'v2))))

  (test-case "skips installed libraries and late-added collection paths"
    (with-temp-dir
      "compile-cache-collections"
      (lambda (root)
        (define lib (build-path root "late-lib.rkt"))
        (write-text lib "#lang racket/base\n(provide stamp)\n(define stamp 'lib)\n")
        (parameterize ([current-library-collection-paths
                        (cons root (current-library-collection-paths))])
          (check-equal?
            (call-with-compile-cache
              #:cache? (lambda (_) #t)
              (lambda () (require-in-fresh-namespace lib)))
            'lib))
        (check-false (directory-exists? (build-path root "compiled" "racket-langserver"))))))

  (test-case "kill-safe compile lock releases when a worker is killed mid-compile"
    (with-temp-dir
      "compile-cache-lock"
      (lambda (root)
        (define-values (pipe-in pipe-out) (make-pipe))
        (define target (build-path root "target.rkt"))
        (write-text target
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base))\n"
                      "(begin-for-syntax\n"
                      "  (display \"locked\\n\")\n"
                      "  (flush-output)\n"
                      "  (sync never-evt))\n"))
        (define lock-custodian (make-custodian))
        (dynamic-wind
          void
          (lambda ()
            (define compile-lock
              (parameterize ([current-custodian lock-custodian])
                (make-compile-cache-lock)))
            (define worker1-custodian (make-custodian lock-custodian))
            (parameterize ([current-custodian worker1-custodian])
              (thread
                (lambda ()
                  (parameterize ([current-output-port pipe-out])
                    (call-with-compile-cache
                      #:cache? (lambda (p) (directory-contains? root p))
                      #:compile-lock compile-lock
                      (lambda () (require-in-fresh-namespace target)))))))
            (check-equal? (sync/timeout 10 (read-line-evt pipe-in 'any)) "locked")
            (custodian-shutdown-all worker1-custodian)

            (write-text target "#lang racket/base\n(provide stamp)\n(define stamp 'recovered)\n")

            (define done (make-async-channel))
            (define worker2-custodian (make-custodian lock-custodian))
            (parameterize ([current-custodian worker2-custodian])
              (thread
                (lambda ()
                  (async-channel-put
                    done
                    (with-handlers ([exn:fail? values])
                      (call-with-compile-cache
                        #:cache? (lambda (p) (directory-contains? root p))
                        #:compile-lock compile-lock
                        (lambda () (require-in-fresh-namespace target))))))))
            (check-equal? (sync/timeout 10 done) 'recovered))
          (lambda () (custodian-shutdown-all lock-custodian))))))

  (test-case "reports transitive for-syntax and include dependencies on cold and warm loads"
    (with-temp-dir
      "compile-cache-deps"
      (lambda (root)
        (define deep (build-path root "deep.rkt"))
        (define leaf (build-path root "leaf.rkt"))
        (define inc (build-path root "inc.rkt"))
        (define bridge (build-path root "bridge.rkt"))
        (define consumer (build-path root "consumer.rkt"))
        (write-text deep "#lang racket/base\n(provide deep-val)\n(define deep-val 'deep)\n")
        (write-text leaf
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base \"deep.rkt\"))\n"
                      "(provide leaf-val)\n"
                      "(define-syntax (bake-deep stx) (datum->syntax stx (list 'quote deep-val)))\n"
                      "(define leaf-val (bake-deep))\n"))
        (write-text inc "(define inc-val 'inc)\n")
        (write-text bridge
                    (string-append
                      "#lang racket/base\n"
                      "(require racket/include (for-syntax racket/base \"leaf.rkt\"))\n"
                      "(include \"inc.rkt\")\n"
                      "(provide stamp)\n"
                      "(define-syntax (bake-leaf stx) (datum->syntax stx (list 'quote leaf-val)))\n"
                      "(define stamp (list (bake-leaf) inc-val))\n"))
        (write-text consumer
                    "#lang racket/base\n(require \"bridge.rkt\")\n(provide stamp)\n")

        (for ([pass (in-list '(cold warm))])
          (define-values (val loaded) (load-cached-stamp root consumer))
          (check-equal? val '(deep inc) (format "~a pass value" pass))
          (for ([expected (in-list (list consumer bridge leaf deep inc))])
            (check-true (set-member? loaded (normalize-source-path expected))
                        (format "~a pass should report ~a" pass expected)))))))

  (test-case "resolves linked-package (collects ...) dependencies from cached .dep files"
    (with-temp-dir
      "compile-cache-linked-pkg"
      (lambda (root)
        (define pkg-dir (build-path root "my-linked-pkg"))
        (define links-file (build-path root "links.rktd"))
        (define leaf (build-path pkg-dir "leaf.rkt"))
        (define bridge (build-path pkg-dir "bridge.rkt"))
        (define consumer (build-path root "consumer.rkt"))
        (write-text links-file (format "~s\n" (list (list "my-linked-pkg" (path->string pkg-dir)))))
        (write-text leaf "#lang racket/base\n(provide val)\n(define val 'linked)\n")
        (write-text bridge
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base my-linked-pkg/leaf))\n"
                      "(provide stamp)\n"
                      "(define-syntax (bake stx) (datum->syntax stx (list 'quote val)))\n"
                      "(define stamp (bake))\n"))
        (write-text consumer
                    "#lang racket/base\n(require my-linked-pkg/bridge)\n(provide stamp)\n")

        (parameterize ([current-library-collection-links
                        (cons links-file (current-library-collection-links))])
          ;; Cold pass compiles into compiled/racket-langserver and reports `leaf.rkt`.
          (define-values (cold-val cold-loaded) (load-cached-stamp root consumer))
          (check-equal? cold-val 'linked)
          (check-true (set-member? cold-loaded (normalize-source-path leaf)))
          ;; Verify the `.dep` file recorded a `(collects ...)` entry for `leaf.rkt`.
          (define bridge-dep
            (call-with-input-file
              (build-path pkg-dir "compiled" "racket-langserver" "bridge_rkt.dep")
              read))
          (check-not-false (member '(collects #"my-linked-pkg" #"leaf.rkt") (cdddr bridge-dep)))
          ;; Warm pass must resolve `(collects ...)` and report `leaf.rkt`.
          (define-values (warm-val warm-loaded) (load-cached-stamp root consumer))
          (check-equal? warm-val 'linked)
          (check-true (set-member? warm-loaded (normalize-source-path leaf)))))))

  (test-case "reports indirect module dependencies from cached .dep files"
    (with-temp-dir
      "compile-cache-indirect"
      (lambda (root)
        (define extra (build-path root "extra.rkt"))
        (define target (build-path root "target.rkt"))
        (write-text extra "#lang racket/base\n")
        (write-text target
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base compiler/cm-accomplice))\n"
                      "(provide stamp)\n"
                      "(begin-for-syntax\n"
                      "  (register-external-module\n"
                      "    (build-path (current-load-relative-directory) \"extra.rkt\")\n"
                      "    #:indirect? #t))\n"
                      "(define stamp 'ok)\n"))
        ;; Cold pass builds target_rkt.dep with an `(indirect . ...)` entry.
        (define-values (cold-val cold-loaded) (load-cached-stamp root target))
        (check-equal? cold-val 'ok)
        (check-true (set-member? cold-loaded (normalize-source-path extra)))
        (define target-dep
          (call-with-input-file
            (build-path root "compiled" "racket-langserver" "target_rkt.dep")
            read))
        (check-true
          (for/or ([entry (in-list (cdddr target-dep))])
            (and (pair? entry) (eq? 'indirect (car entry)))))
        ;; Warm pass must unwrap `(indirect . ...)` and report `extra.rkt`.
        (define-values (warm-val warm-loaded) (load-cached-stamp root target))
        (check-equal? warm-val 'ok)
        (check-true (set-member? warm-loaded (normalize-source-path extra))))))

  (test-case "preserves lexical paths under a symlinked project root"
    (with-temp-dir
      "compile-cache-symlink"
      (lambda (root)
        (define real-proj (build-path root "real-proj"))
        (define link-proj (build-path root "link-proj"))
        (make-directory real-proj)
        (make-file-or-directory-link real-proj link-proj)
        (define dep (build-path link-proj "dep.rkt"))
        (define consumer (build-path link-proj "consumer.rkt"))
        (write-text dep "#lang racket/base\n(provide val)\n(define val 'symlink-ok)\n")
        (write-text consumer
                    "#lang racket/base\n(require \"dep.rkt\")\n(provide stamp)\n(define stamp val)\n")
        (define-values (val loaded) (load-cached-stamp link-proj consumer))
        (check-equal? val 'symlink-ok)
        (check-true (file-exists? (build-path link-proj "compiled" "racket-langserver" "dep_rkt.zo")))
        (check-true (set-member? loaded (normalize-source-path dep))))))

  (test-case "compiled-only submodule probe does not load stale compiled/ or poison .dep tracking"
    (with-temp-dir
      "compile-cache-submod-probe"
      (lambda (root)
        (define leaf (build-path root "leaf.rkt"))
        (define mod (build-path root "mod.rkt"))
        (write-text leaf "#lang racket/base\n(provide val)\n(define val 'new)\n")
        (write-text mod
                    (string-append
                      "#lang racket/base\n"
                      "(module sub racket/base\n"
                      "  (provide stamp)\n"
                      "  (define stamp 'old))\n"))
        (parameterize ([current-namespace (make-base-namespace)])
          (managed-compile-zo mod))
        (write-text mod
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base \"leaf.rkt\"))\n"
                      "(define-syntax (bake stx) (datum->syntax stx (list 'quote val)))\n"
                      "(module sub racket/base\n"
                      "  (require (for-syntax racket/base \"leaf.rkt\"))\n"
                      "  (provide stamp)\n"
                      "  (define-syntax (bake-sub stx) (datum->syntax stx (list 'quote val)))\n"
                      "  (define stamp (bake-sub)))\n"
                      "(define unused (bake))\n"))
        (define loaded (mutable-set))
        (define result
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            #:on-load (lambda (p) (set-add! loaded p))
            (lambda ()
              (parameterize ([current-namespace (make-base-namespace)])
                (dynamic-require `(submod ,mod sub) 'stamp)))))
        (check-equal? result 'new)
        (check-true (set-member? loaded (normalize-source-path leaf))))))

  (test-case "deleted source file does not load orphaned compiled .zo"
    (with-temp-dir
      "compile-cache-deleted-source"
      (lambda (root)
        (define dep (build-path root "dep.rkt"))
        (write-text dep "#lang racket/base\n(provide stamp)\n(define stamp 'orphan)\n")
        (define-values (val _) (load-cached-stamp root dep))
        (check-equal? val 'orphan)
        (delete-file dep)
        (check-exn exn:fail:filesystem?
                   (lambda () (load-cached-stamp root dep))))))

  (test-case "concurrent syntax error does not let waiting worker load stale .zo"
    (with-temp-dir
      "compile-cache-concurrent-syntax-error"
      (lambda (root)
        (define leaf (build-path root "leaf.rkt"))
        (define dep (build-path root "dep.rkt"))
        (write-text leaf "#lang racket/base\n(provide val)\n(define val 'old)\n")
        (write-text dep "#lang racket/base\n(require \"leaf.rkt\")\n(provide stamp)\n(define stamp val)\n")
        (define-values (old-val _) (load-cached-stamp root dep))
        (check-equal? old-val 'old)
        (for ([f (in-list (directory-list (build-path root "compiled" "racket-langserver") #:build? #t))]
              #:when (file-exists? f))
          (file-or-directory-modify-seconds f (- (current-seconds) 10)))

        (write-text leaf
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base))\n"
                      "(begin-for-syntax\n"
                      "  (displayln \"ready\")\n"
                      "  (flush-output)\n"
                      "  (read-line)\n"
                      "  (raise-syntax-error 'leaf \"boom\"))\n"))
        (define-values (ready-in ready-out) (make-pipe))
        (define-values (gate-in gate-out) (make-pipe))
        (define lock-custodian (make-custodian))
        (dynamic-wind
          void
          (lambda ()
            (define compile-lock
              (parameterize ([current-custodian lock-custodian])
                (make-compile-cache-lock)))
            (define w1-done (make-async-channel))
            (define w2-done (make-async-channel))
            (define (run-worker ch lock pipe-out pipe-in)
              (parameterize ([current-custodian (make-custodian lock-custodian)])
                (thread
                  (lambda ()
                    (async-channel-put
                      ch
                      (with-handlers ([exn:fail? values])
                        (parameterize ([current-output-port (or pipe-out (current-output-port))]
                                       [current-input-port (or pipe-in (current-input-port))])
                          (call-with-compile-cache
                            #:cache? (lambda (p) (directory-contains? root p))
                            #:compile-lock lock
                            (lambda () (require-in-fresh-namespace dep))))))))))

            (run-worker w1-done compile-lock ready-out gate-in)
            (check-equal? (sync/timeout 10 (read-line-evt ready-in 'any)) "ready")
            (run-worker w2-done compile-lock (open-output-string) (open-input-string "go\n"))
            (sync (system-idle-evt))
            (displayln "go" gate-out)
            (flush-output gate-out)
            (check-pred exn:fail:syntax? (sync/timeout 10 w1-done))
            (check-pred exn:fail:syntax? (sync/timeout 10 w2-done)))
          (lambda () (custodian-shutdown-all lock-custodian))))))

  (test-case "reports transitive dependencies across .rkt -> .ss fallback on warm loads"
    (with-temp-dir
      "compile-cache-legacy-ss-chain"
      (lambda (root)
        (define leaf (build-path root "leaf.rkt"))
        (define mid (build-path root "mid.ss"))
        (define bridge (build-path root "bridge.rkt"))
        (define consumer (build-path root "consumer.rkt"))
        (write-text leaf "#lang racket/base\n(provide leaf-val)\n(define leaf-val 'legacy-chain)\n")
        (write-text mid
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base \"leaf.rkt\"))\n"
                      "(provide mid-val)\n"
                      "(define-syntax (bake-leaf stx) (datum->syntax stx (list 'quote leaf-val)))\n"
                      "(define mid-val (bake-leaf))\n"))
        (write-text bridge
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base \"mid.rkt\"))\n"
                      "(provide stamp)\n"
                      "(define-syntax (bake-mid stx) (datum->syntax stx (list 'quote mid-val)))\n"
                      "(define stamp (bake-mid))\n"))
        (write-text consumer
                    "#lang racket/base\n(require \"bridge.rkt\")\n(provide stamp)\n")
        (for ([pass (in-list '(cold warm))])
          (define-values (val loaded) (load-cached-stamp root consumer))
          (check-equal? val 'legacy-chain (format "~a pass value" pass))
          (for ([expected (in-list (list consumer bridge mid leaf))])
            (check-true (set-member? loaded (normalize-source-path expected))
                        (format "~a pass should report ~a" pass expected)))))))

  (when (eq? (system-type 'os) 'unix)
    (test-case "falls back to source loading in read-only directories"
      (with-temp-dir
        "compile-cache-readonly"
        (lambda (root)
          (define ro-dir (build-path root "ro"))
          (define dep (build-path ro-dir "dep.rkt"))
          (define consumer (build-path root "consumer.rkt"))
          (write-text dep "#lang racket/base\n(provide val)\n(define val 'ro-ok)\n")
          (write-text consumer
                      "#lang racket/base\n(require \"ro/dep.rkt\")\n(provide stamp)\n(define stamp val)\n")
          (dynamic-wind
            (lambda () (file-or-directory-permissions ro-dir #o555))
            (lambda ()
              (define-values (val loaded) (load-cached-stamp root consumer))
              (check-equal? val 'ro-ok)
              (check-true (set-member? loaded (normalize-source-path dep)))
              (check-true (set-member? loaded (normalize-source-path consumer)))
              (check-false (directory-exists? (build-path ro-dir "compiled"))))
            (lambda () (file-or-directory-permissions ro-dir #o755)))))))

  (test-case "reports non-installed sibling dependencies outside cache? on cold and warm loads"
    (with-temp-dir
      "compile-cache-outside-root"
      (lambda (root)
        (define proj (build-path root "proj"))
        (define shared (build-path root "shared"))
        (define helper (build-path shared "helper.rkt"))
        (define bridge (build-path proj "bridge.rkt"))
        (define consumer (build-path proj "consumer.rkt"))
        (write-text helper "#lang racket/base\n(provide val)\n(define val 'sibling)\n")
        (write-text bridge
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base \"../shared/helper.rkt\"))\n"
                      "(provide stamp)\n"
                      "(define-syntax (bake stx) (datum->syntax stx (list 'quote val)))\n"
                      "(define stamp (bake))\n"))
        (write-text consumer
                    "#lang racket/base\n(require \"bridge.rkt\")\n(provide stamp)\n")
        (for ([pass (in-list '(cold warm))])
          (define-values (val loaded) (load-cached-stamp proj consumer))
          (check-equal? val 'sibling (format "~a pass value" pass))
          (check-true (set-member? loaded (normalize-source-path helper))
                      (format "~a pass should report ~a" pass helper))
          (check-false (directory-exists? (build-path shared "compiled")))))))

  (test-case "external dependency on a compiled module does not suppress its transitive deps"
    (with-temp-dir
      "compile-cache-ext-and-module"
      (lambda (root)
        (define leaf (build-path root "leaf.rkt"))
        (define b (build-path root "b.rkt"))
        (define a (build-path root "a.rkt"))
        (define consumer (build-path root "consumer.rkt"))
        (write-text leaf "#lang racket/base\n(provide leaf-val)\n(define leaf-val 'leaf-ok)\n")
        (write-text b
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base \"leaf.rkt\"))\n"
                      "(provide b-val)\n"
                      "(define-syntax (bake stx) (datum->syntax stx (list 'quote leaf-val)))\n"
                      "(define b-val (bake))\n"))
        (write-text a
                    (string-append
                      "#lang racket/base\n"
                      "(require (for-syntax racket/base compiler/cm-accomplice))\n"
                      "(provide a-val)\n"
                      "(begin-for-syntax\n"
                      "  (register-external-file\n"
                      "    (build-path (current-load-relative-directory) \"b.rkt\")))\n"
                      "(define a-val 'a-ok)\n"))
        (write-text consumer
                    (string-append
                      "#lang racket/base\n"
                      "(require \"a.rkt\" \"b.rkt\")\n"
                      "(provide stamp)\n"
                      "(define stamp (list a-val b-val))\n"))
        (for ([pass (in-list '(cold warm))])
          (define-values (val loaded) (load-cached-stamp root consumer))
          (check-equal? val '(a-ok leaf-ok) (format "~a pass value" pass))
          (for ([expected (in-list (list consumer a b leaf))])
            (check-true (set-member? loaded (normalize-source-path expected))
                        (format "~a pass should report ~a" pass expected))))))))
