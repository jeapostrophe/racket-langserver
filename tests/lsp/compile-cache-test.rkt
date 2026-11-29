#lang racket/base

(module+ test
  (require rackunit
           racket/async-channel
           racket/file
           racket/path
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

  (test-case "writes cache to compiled/racket-langserver and leaves compiled untouched"
    (with-temp-dir
      "compile-cache-isolated"
      (lambda (root)
        (define dep (build-path root "dep.rkt"))
        (define consumer (build-path root "consumer.rkt"))
        (write-text dep "#lang racket/base\n(provide val)\n(define val 'ok)\n")
        (write-text consumer "#lang racket/base\n(require \"dep.rkt\")\n(provide stamp)\n(define stamp val)\n")
        (define loaded (make-hash))
        (define result
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            #:on-load (lambda (p) (hash-set! loaded (normalize-source-path p) #t))
            (lambda () (require-in-fresh-namespace consumer))))
        (check-equal? result 'ok)
        (check-true (file-exists? (build-path root "compiled" "racket-langserver" "dep_rkt.zo")))
        (check-true (file-exists? (build-path root "compiled" "racket-langserver" "dep_rkt.dep")))
        (check-false (file-exists? (build-path root "compiled" "dep_rkt.zo")))
        (check-true (hash-has-key? loaded (normalize-source-path dep)))
        (check-true (hash-has-key? loaded (normalize-source-path consumer))))))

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
        (check-equal?
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            (lambda () (require-in-fresh-namespace consumer)))
          'v1)

        (write-text leaf (leaf-text 'v2))
        (backdate-compiled! root)
        (check-equal?
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            (lambda () (require-in-fresh-namespace consumer)))
          'v2))))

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
            (check-equal? (read-line pipe-in) "locked")
            (custodian-shutdown-all worker1-custodian)

            (write-text target "#lang racket/base\n(provide stamp)\n(define stamp 'recovered)\n")

            (define done (make-async-channel))
            (define worker2-custodian (make-custodian lock-custodian))
            (parameterize ([current-custodian worker2-custodian])
              (thread
                (lambda ()
                  (async-channel-put
                    done
                    (call-with-compile-cache
                      #:cache? (lambda (p) (directory-contains? root p))
                      #:compile-lock compile-lock
                      (lambda () (require-in-fresh-namespace target)))))))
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

        (define (load-and-collect)
          (define loaded (make-hash))
          (define val
            (call-with-compile-cache
              #:cache? (lambda (p) (directory-contains? root p))
              #:on-load (lambda (p) (hash-set! loaded (normalize-source-path p) #t))
              (lambda () (require-in-fresh-namespace consumer))))
          (values val loaded))

        (for ([pass (in-list '(cold warm))])
          (define-values (val loaded) (load-and-collect))
          (check-equal? val '(deep inc) (format "~a pass value" pass))
          (for ([expected (in-list (list consumer bridge leaf deep inc))])
            (check-true (hash-has-key? loaded (normalize-source-path expected))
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
          ;; Cold pass compiles into compiled/racket-langserver.
          (check-equal?
            (call-with-compile-cache
              #:cache? (lambda (p) (directory-contains? root p))
              (lambda () (require-in-fresh-namespace consumer)))
            'linked)
          ;; Verify the `.dep` file recorded a `(collects ...)` entry for `leaf.rkt`.
          (define bridge-dep
            (call-with-input-file
              (build-path pkg-dir "compiled" "racket-langserver" "bridge_rkt.dep")
              read))
          (check-not-false (member '(collects #"my-linked-pkg" #"leaf.rkt") (cdddr bridge-dep)))
          ;; Warm pass must resolve `(collects ...)` and report `leaf.rkt`.
          (define loaded (make-hash))
          (check-equal?
            (call-with-compile-cache
              #:cache? (lambda (p) (directory-contains? root p))
              #:on-load (lambda (p) (hash-set! loaded (normalize-source-path p) #t))
              (lambda () (require-in-fresh-namespace consumer)))
            'linked)
          (check-true (hash-has-key? loaded (normalize-source-path leaf)))))))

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
        (check-equal?
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            (lambda () (require-in-fresh-namespace target)))
          'ok)
        (define target-dep
          (call-with-input-file
            (build-path root "compiled" "racket-langserver" "target_rkt.dep")
            read))
        (check-true
          (for/or ([entry (in-list (cdddr target-dep))])
            (and (pair? entry) (eq? 'indirect (car entry)))))
        ;; Warm pass must unwrap `(indirect . ...)` and report `extra.rkt`.
        (define loaded (make-hash))
        (check-equal?
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            #:on-load (lambda (p) (hash-set! loaded (normalize-source-path p) #t))
            (lambda () (require-in-fresh-namespace target)))
          'ok)
        (check-true (hash-has-key? loaded (normalize-source-path extra))))))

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
        (define loaded (make-hash))
        (check-equal?
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? link-proj p))
            #:on-load (lambda (p) (hash-set! loaded p #t))
            (lambda () (require-in-fresh-namespace consumer)))
          'symlink-ok)
        (check-true (file-exists? (build-path link-proj "compiled" "racket-langserver" "dep_rkt.zo")))
        (check-true (hash-has-key? loaded (normalize-source-path dep))))))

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
        (define loaded (make-hash))
        (define result
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            #:on-load (lambda (p) (hash-set! loaded p #t))
            (lambda ()
              (parameterize ([current-namespace (make-base-namespace)])
                (dynamic-require `(submod ,mod sub) 'stamp)))))
        (check-equal? result 'new)
        (check-true (hash-has-key? loaded (normalize-source-path leaf))))))

  (test-case "deleted source file does not load orphaned compiled .zo"
    (with-temp-dir
      "compile-cache-deleted-source"
      (lambda (root)
        (define dep (build-path root "dep.rkt"))
        (write-text dep "#lang racket/base\n(provide stamp)\n(define stamp 'orphan)\n")
        (check-equal?
          (call-with-compile-cache
            #:cache? (lambda (p) (directory-contains? root p))
            (lambda () (require-in-fresh-namespace dep)))
          'orphan)
        (delete-file dep)
        (check-exn exn:fail:filesystem?
                   (lambda ()
                     (call-with-compile-cache
                       #:cache? (lambda (p) (directory-contains? root p))
                       (lambda () (require-in-fresh-namespace dep)))))))

    (test-case "concurrent syntax error does not let waiting worker load stale .zo"
      (with-temp-dir
        "compile-cache-concurrent-syntax-error"
        (lambda (root)
          (define leaf (build-path root "leaf.rkt"))
          (define dep (build-path root "dep.rkt"))
          (write-text leaf "#lang racket/base\n(provide val)\n(define val 'old)\n")
          (write-text dep "#lang racket/base\n(require \"leaf.rkt\")\n(provide stamp)\n(define stamp val)\n")
          (check-equal?
            (call-with-compile-cache
              #:cache? (lambda (p) (directory-contains? root p))
              (lambda () (require-in-fresh-namespace dep)))
            'old)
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
              (define w2-locking (make-semaphore 0))
              (define w2-waited? #f)
              (define (w2-lock cmd zo-path)
                (when (eq? cmd 'lock)
                  (semaphore-post w2-locking))
                (define res (compile-lock cmd zo-path))
                (when (and (eq? cmd 'lock) (not res))
                  (set! w2-waited? #t))
                res)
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
              (check-equal? (read-line ready-in) "ready")
              (run-worker w2-done w2-lock (open-output-string) (open-input-string "go\n"))
              (check-not-false (sync/timeout 10 w2-locking))
              (sync (system-idle-evt))
              (displayln "go" gate-out)
              (flush-output gate-out)
              (check-pred exn:fail:syntax? (sync/timeout 10 w1-done))
              (check-pred exn:fail:syntax? (sync/timeout 10 w2-done))
              (check-true w2-waited?))
            (lambda () (custodian-shutdown-all lock-custodian)))))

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
              (define loaded (make-hash))
              (define val
                (call-with-compile-cache
                  #:cache? (lambda (p) (directory-contains? root p))
                  #:on-load (lambda (p) (hash-set! loaded p #t))
                  (lambda () (require-in-fresh-namespace consumer))))
              (check-equal? val 'legacy-chain (format "~a pass value" pass))
              (for ([expected (in-list (list consumer bridge mid leaf))])
                (check-true (hash-has-key? loaded (normalize-source-path expected))
                            (format "~a pass should report ~a" pass expected))))))))))
