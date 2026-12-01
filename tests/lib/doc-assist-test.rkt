#lang racket/base

(module+ test
  (require "doc-test-support.rkt"
           rackunit
           racket/class
           racket/list
           racket/match
           racket/string
           "../../common/interfaces.rkt"
           "../../common/json-util.rkt"
           "../../common/source.rkt"
           "../../doclib/doc.rkt"
           "../../doclib/doc-trace.rkt"
           "../../doclib/editor.rkt"
           "../../doclib/lexer.rkt")

  (for ([spec (in-list (list (list "exact range" (Pos 2 8) (Pos 2 9))
                             (list "overlapping range" (Pos 2 7) (Pos 2 9))))])
    (match-define (list label start end) spec)
    (test-case (format "Document code action for ~a" label)
      (define d (make-doc "file:///tmp/code-action-test.rkt" "#lang racket/base\n\n(define x 0)\n"))
      (doc-expand! d)
      (define actions (doc-code-action d (Range start end)))
      (check-false (empty? actions) "actions should not be empty")
      (check-equal? (CodeAction-title (first actions)) "Add prefix `_` to ignore")))

  (for ([spec (in-list
                (list
                  (list "basic call" "#lang racket/base\n\n(list )\n" (Pos 2 6) "list")
                  (list "single-character function" "#lang racket/base\n\n(+ )\n" (Pos 2 3) "+")
                  (list "spaces after open paren" "#lang racket/base\n\n(  list )\n" (Pos 2 8) "list")
                  (list "newline after open paren" "#lang racket/base\n\n(\n  list )\n" (Pos 3 7) "list")
                  (list "comment after open paren" "#lang racket/base\n\n( ; comment\n  list )\n" (Pos 3 7) "list")
                  (list "after nested closing paren" "#lang racket/base\n\n(list (+ 1 2))\n" (Pos 2 13) "list")))])
    (match-define (list label text pos expected-callee) spec)
    (test-case (format "Document signature help: ~a" label)
      (define d (make-doc "file:///tmp/signature-help-test.rkt" text))
      (doc-expand! d)
      (define help (doc-signature-help d pos))
      (check-not-false help)
      (define sigs (SignatureHelp-signatures help))
      (check-false (empty? sigs))
      (check-true (string-contains? (SignatureInformation-label (first sigs)) expected-callee))))

  (for ([spec (in-list
                (list
                  (list "outside closed form" "#lang racket/base\n\n(list)\n" (Pos 2 6))
                  (list "non-symbol callee expression" "#lang racket/base\n\n((lambda (x) x) )\n" (Pos 2 16))
                  (list "at buffer start" "#lang racket/base\n\n(list )\n" (Pos 0 0))))])
    (match-define (list label text pos) spec)
    (test-case (format "Document signature help returns #f: ~a" label)
      (define d (make-doc "file:///tmp/signature-help-none-test.rkt" text))
      (doc-expand! d)
      (check-false (doc-signature-help d pos))))

  (define (make-doc-with-online-completions text prefix->completions)
    (define uri "file:///tmp/completion-prefix-test.rkt")
    (define d (make-doc uri text))
    (define test-trace%
      (class build-trace%
        (super-new [source (path->source (string->path "/tmp/completion-prefix-test.rkt"))]
                   [doc-text (new lsp-editor%)]
                   [lexer-state (build-lexer-state text uri)])
        (define/override (get-completions) '())
        (define/override (get-online-completions str-before-cursor)
          (hash-ref prefix->completions str-before-cursor '()))))
    (define trace (new test-trace%))
    (doc-update-trace! d trace (send trace get-contribution) (Doc-version d))
    d)

  (define (make-hyphen-completion-doc)
    (define d
      (make-expanded-doc "file:///tmp/completion-hyphen-test.rkt"
                         "#lang racket/base\n(define long-var-name 1)\n"))
    (doc-apply-edit! d (Range (Pos 2 0) (Pos 2 0)) "(long-var-)\n")
    d)

  (define (find-completion-item completion-list label)
    (findf (lambda (i) (equal? (CompletionItem-label i) label))
           (CompletionList-items completion-list)))

  (test-case "doc-completion returns x in items"
    (define d (make-expanded-doc))
    (define result (doc-completion d (Pos 2 1)))
    (check-equal? (CompletionList-isIncomplete result) #t)
    (check-not-false (find-completion-item result "x")
                     "x should be in completions"))

  (test-case "doc-completion at buffer start returns a list"
    (define d (make-expanded-doc))
    (check-pred CompletionList? (doc-completion d (Pos 0 0))))

  (test-case "doc-completion forwards prefixes and computes textEdit ranges"
    (for ([spec (in-list
                  (list (list "buffer start"
                              "foo"
                              (hash "" '(alpha beta))
                              (Pos 0 0)
                              '("alpha" "beta")
                              omitted)
                        (list "bare module path symbol"
                              "#lang racket/base\n(require foo/bar)\n"
                              (hash "foo/bar" '(foo/bar))
                              (Pos 1 16)
                              '("foo/bar")
                              (Range (Pos 1 9) (Pos 1 16)))
                        (list "cursor mid-identifier"
                              "#lang racket/base\n(long-bar)\n"
                              (hash "long-" '(long-var-name))
                              (Pos 1 6)
                              '("long-var-name")
                              (Range (Pos 1 1) (Pos 1 6)))
                        (list "quoted module path"
                              "#lang racket/base\n(require \"foo/bar\")\n"
                              (hash "foo/bar" '(foo/bar))
                              (Pos 1 17)
                              '("foo/bar")
                              (Range (Pos 1 10) (Pos 1 17)))
                        (list "non-BMP Unicode identifier"
                              "#lang racket/base\n(😀-foo-)\n"
                              (hash "😀-foo-" '(😀-foo-bar))
                              (Pos 1 8)
                              '("😀-foo-bar")
                              (Range (Pos 1 1) (Pos 1 8)))
                        (list "right after open paren"
                              "#lang racket/base\n()"
                              (hash "" '(alpha))
                              (Pos 1 1)
                              '("alpha")
                              omitted)
                        (list "inside empty string quotes"
                              "#lang racket/base\n(require \"\")\n"
                              (hash "" '(alpha))
                              (Pos 1 10)
                              '("alpha")
                              omitted)
                        (list "after closing quote"
                              "#lang racket/base\n(require \"foo/bar\")\n"
                              (hash "" '(alpha))
                              (Pos 1 18)
                              '("alpha")
                              omitted)
                        (list "after quote token"
                              "#lang racket/base\n(require 'foo/bar)\n"
                              (hash "" '(alpha) "'" '(quote-prefix))
                              (Pos 1 10)
                              '("alpha")
                              omitted)
                        (list "after keyword token"
                              "#lang racket/base\n(require #:only-in racket/base)\n"
                              (hash "" '(alpha) "#:only-in" '(keyword-prefix))
                              (Pos 1 18)
                              '("alpha")
                              omitted)
                        (list "byte string literal"
                              "#lang racket/base\n(bytes-ref #\"foo/bar\" 0)\n"
                              (hash "" '(alpha) "\"foo" '(bad) "foo" '(bad))
                              (Pos 1 16)
                              '("alpha")
                              omitted)
                        (list "regexp literal"
                              "#lang racket/base\n(regexp-match #rx\"foo/bar\" \"\")\n"
                              (hash "" '(alpha) "rx\"foo" '(bad) "foo" '(bad))
                              (Pos 1 22)
                              '("alpha")
                              omitted)
                        (list "multi-line symbol"
                              "#lang racket/base\n(|a\nb|)\n"
                              (hash "|a\nb" '(alpha))
                              (Pos 2 1)
                              '("alpha")
                              omitted)))])
      (match-define (list label text prefix->completions pos expected-labels expected-range) spec)
      (define d (make-doc-with-online-completions text prefix->completions))
      (define items (CompletionList-items (doc-completion d pos)))
      (check-equal? (map CompletionItem-label items) expected-labels label)
      (for ([item (in-list items)])
        (if (omitted? expected-range)
            (check-pred omitted? (CompletionItem-textEdit item) label)
            (check-equal? (CompletionItem-textEdit item)
                          (TextEdit expected-range (CompletionItem-label item))
                          label)))))

  (test-case "doc-completion sets textEdit for hyphenated symbol prefix after expand"
    (define d (make-hyphen-completion-doc))
    (define result (doc-completion d (Pos 2 10)))
    (check-pred omitted? (CompletionList-itemDefaults result))
    (define item (find-completion-item result "long-var-name"))
    (check-not-false item)
    (check-equal? (CompletionItem-textEdit item)
                  (TextEdit (Range (Pos 2 1) (Pos 2 10)) "long-var-name")))

  (test-case "doc-completion uses itemDefaults.editRange when enabled"
    (define d (make-hyphen-completion-doc))
    (define result (doc-completion d (Pos 2 10) #:use-item-defaults? #t))
    (check-equal? (CompletionList-itemDefaults result)
                  (CompletionListItemDefaults #:editRange (Range (Pos 2 1) (Pos 2 10))))
    (define item (find-completion-item result "long-var-name"))
    (check-not-false item)
    (check-pred omitted? (CompletionItem-textEdit item)))

  (test-case "doc-completion omits itemDefaults when cursor has no prefix"
    (define d (make-hyphen-completion-doc))
    (define result (doc-completion d (Pos 2 1) #:use-item-defaults? #t))
    (check-pred omitted? (CompletionList-itemDefaults result))
    (define items (CompletionList-items result))
    (check-false (null? items))
    (check-pred omitted? (CompletionItem-textEdit (first items))))

  (test-case "doc-completion omits identifier completions inside string literals"
    (define d
      (make-expanded-doc "file:///tmp/completion-string-policy-test.rkt"
                         "#lang racket/base\n(define long-var-name 1)\n"))
    (doc-apply-edit! d
                     (Range (Pos 2 0) (Pos 2 0))
                     "(define s \"long-\")\n(regexp-match #rx\"long-\" \"\")\n")
    (for* ([pos (in-list (list (Pos 2 16) (Pos 3 23)))]
           [use-defaults? (in-list '(#f #t))])
      (define result (doc-completion d pos #:use-item-defaults? use-defaults?))
      (check-equal? (CompletionList-items result) '())
      (check-pred omitted? (CompletionList-itemDefaults result)))))
