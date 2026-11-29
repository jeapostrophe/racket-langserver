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
          (lambda () (custodian-shutdown-all lock-custodian)))))))
