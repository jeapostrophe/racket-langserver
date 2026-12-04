#lang racket/base

(module+ test
  (require rackunit
           "../../../common/interfaces.rkt"
           "../../../common/json-util.rkt"
           "../../json-dsl.rkt"
           "../with-document.rkt")

  (define uri "file:///test.rkt")
  (define code "#lang racket/base\n\n(define x 0)\n")

  (define target-range (Range (Pos 2 8) (Pos 2 9)))

  (define prefix-action
    (CodeAction
      "Add prefix `_` to ignore"
      "quickfix"
      (list (Diagnostic target-range DiagnosticSeverity-Information uri "unused variable"))
      #f
      (WorkspaceEdit
        (hasheq (string->symbol uri)
                (list (TextEdit (Range (Pos 2 8) (Pos 2 8)) "_"))))))

  (define (code-actions lsp context)
    (jsexpr-> (listof CodeAction)
              (lsp-result! lsp
                           "textDocument/codeAction"
                           uri
                           (json {#:range (->jsexpr target-range)
                                  #:context context}))))

  (test-case "textDocument/codeAction suggests prefixing unused variable with _"
    (with-document uri code
      (lambda (lsp)
        (check-equal? (code-actions lsp (json {#:diagnostics []}))
                      (list prefix-action)))))

  (test-case "textDocument/codeAction accepts client diagnostics without optional fields"
    (with-document uri code
      (lambda (lsp)
        ; LSP only requires `range` and `message`; `severity` and `source` are optional.
        (check-equal? (code-actions lsp (json {#:diagnostics [{#:range (->jsexpr target-range)
                                                               #:message "from another tool"}]}))
                      (list prefix-action)))))

  (test-case "textDocument/codeAction filters actions by context.only"
    (with-document uri code
      (lambda (lsp)
        (define (actions-for only)
          (code-actions lsp (json {#:diagnostics [] #:only only})))
        (check-equal? (actions-for (json ["quickfix"])) (list prefix-action))
        (check-equal? (actions-for (json ["refactor" "quickfix"])) (list prefix-action))
        (check-equal? (actions-for (json ["refactor"])) '())
        ; Kinds are open, dot-separated strings: kinds outside the predefined
        ; set must be accepted, not rejected as invalid params.
        (check-equal? (actions-for (json ["refactor.extract.function"])) '())
        (check-equal? (actions-for (json ["quickfix.custom"])) '())))))
