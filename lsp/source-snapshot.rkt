#lang racket/base

;; Module loading for one analysis that reads open editor buffers instead of
;; disk files. Project dependencies are read from source so compiled
;; intermediates cannot retain an older macro expansion. Libraries outside the
;; project keep their ordinary compiled loading policy.
(require racket/contract
         racket/path
         setup/dirs
         (only-in srfi/2 and-let*)
         syntax/modcode
         "../common/path-util.rkt")

(provide call-with-source-snapshot
         (contract-out
           [installed-library? (-> path? boolean?)]
           [resolve-legacy-ss (->* (path?) ((-> path? boolean?)) path?)]))

;; sources: complete normalized path -> buffer text, or #f when two buffers
;;   claim the same path.
;; source?: whether a file outside `sources` loads from source.
;; on-load: receives each module file the expansion loads.
;; Installed collections keep compiled loading even below a project folder,
;; for example when a workspace folder contains the Racket installation.
;; The setup roots are found when this module is instantiated, outside analysis
;; workers in the server. Some finders can force shared `delay/sync` promises;
;; killing an unfinished initial computation can leave later forces blocked.
;; Collection paths are read at each call, since callers may parameterize them.
(define installed-roots
  (map normalize-source-path
       (filter values (list (find-collects-dir) (find-pkgs-dir)
                            (find-user-collects-dir) (find-user-pkgs-dir)))))

(define (installed-library? file)
  (or (for/or ([root (in-list installed-roots)])
        (directory-contains? root file))
      (for/or ([root (in-list (current-library-collection-paths))])
        (directory-contains? (normalize-source-path root) file))))

(define (path-string->path file)
  (if (path? file) file (string->path file)))

;; Apply Racket's `.rkt` -> `.ss` fallback when the requested `.rkt` file is
;; absent and a `.ss` file exists.
(define (resolve-legacy-ss path [exists? file-exists?])
  (or (and-let* ([(equal? (path-get-extension path) #".rkt")]
                 [(not (exists? path))]
                 [legacy (path-replace-extension path #".ss")]
                 [(exists? legacy)])
        legacy)
      path))

(define (call-with-source-snapshot sources proc
                                   #:source? [source? (lambda (_) #f)]
                                   #:on-load [on-load void])
  (define ordinary-load (current-load/use-compiled))
  (define ordinary-open (moddep-current-open-input-file))
  (define (load-snapshot file expected)
    (define requested (normalize-source-path (path-string->path file)))
    (define full
      (if expected
          (resolve-legacy-ss requested
                             (lambda (p) (or (hash-has-key? sources p) (file-exists? p))))
          requested))
    (when expected (on-load full))
    (cond
      [(and expected (or (hash-has-key? sources full)
                         (and (file-exists? full) (source? full) (not (installed-library? full)))))
       ;; A #f-headed request permits independent compiled loading only. Let
       ;; the resolver request the enclosing source module instead.
       (unless (and (pair? expected) (not (car expected)))
         (parameterize ([current-load-relative-directory (path-only full)]
                        [current-module-declare-source full])
           (eval (get-module-code full #:rkt-try-ss? #f
                                  #:choose (lambda _ 'src)))))]
      [else (ordinary-load file expected)]))
  (parameterize ([current-load/use-compiled load-snapshot]
                 [moddep-current-open-input-file
                  (lambda (file)
                    (define full (normalize-source-path (path-string->path file)))
                    (cond
                      [(hash-has-key? sources full)
                       (define text (hash-ref sources full))
                       (unless text (error 'source-snapshot "conflicting buffers for ~a" full))
                       (open-input-string text full)]
                      [else (ordinary-open file)]))])
    (proc)))
