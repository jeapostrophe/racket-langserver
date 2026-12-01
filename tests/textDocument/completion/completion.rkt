#lang racket/base

(module+ test
  (require rackunit
           "../../../common/interfaces.rkt"
           "../../../common/json-util.rkt"
           "../../json-dsl.rkt"
           "../with-document.rkt")

  (define uri "file:///test.rkt")

  (test-case "textDocument/completion returns non-empty labeled items after edit"
    (with-document uri "#lang racket/base\n"
      (lambda (lsp)
        ;; Completion requires an edit at the cursor line; moving cursor alone is insufficient.
        (notify lsp "textDocument/didChange"
                (json {#:textDocument (->jsexpr (DocIdentifier 1 uri))
                       #:contentChanges [(->jsexpr
                                           (ContentChangeEvent-Incremental
                                             (Range (Pos 0 17) (Pos 0 17))
                                             0
                                             "\n()"))]}))
        (client-wait-notification lsp)

        (define result
          (lsp-result! lsp
                       "textDocument/completion"
                       uri
                       (json {#:position (->jsexpr (Pos 1 1))
                              #:context {#:triggerCharacter "(" #:triggerKind 2}})))
        (define completion-list (jsexpr-> CompletionList result))
        (define items (CompletionList-items completion-list))
        (check-false (null? items))
        (for ([item (in-list items)])
          (check-false (string=? "" (CompletionItem-label item)))
          (check-pred omitted? (CompletionItem-textEdit item))))))

  (define (completion-after-hyphen-edit [capabilities (hasheq)])
    (define completion-list #f)
    (with-document uri "#lang racket/base\n(define long-var-name 1)\n"
      #:capabilities capabilities
      (lambda (lsp)
        (notify lsp "textDocument/didChange"
                (json {#:textDocument (->jsexpr (DocIdentifier 1 uri))
                       #:contentChanges [(->jsexpr
                                           (ContentChangeEvent-Incremental
                                             (Range (Pos 2 0) (Pos 2 0))
                                             0
                                             "(long-var-)\n"))]}))
        (client-wait-notification lsp)
        (define result
          (lsp-result! lsp
                       "textDocument/completion"
                       uri
                       (json {#:position (->jsexpr (Pos 2 10))})))
        (set! completion-list (jsexpr-> CompletionList result))))
    completion-list)

  (test-case "textDocument/completion returns textEdit covering hyphenated prefix"
    (define completion-list (completion-after-hyphen-edit))
    (check-pred omitted? (CompletionList-itemDefaults completion-list))
    (define item
      (findf (lambda (i) (equal? (CompletionItem-label i) "long-var-name"))
             (CompletionList-items completion-list)))
    (check-not-false item)
    (check-equal? (CompletionItem-textEdit item)
                  (TextEdit (Range (Pos 2 1) (Pos 2 10)) "long-var-name")))

  (test-case "textDocument/completion uses itemDefaults.editRange when client supports it"
    (define completion-list
      (completion-after-hyphen-edit
        (json {#:textDocument {#:completion {#:completionList {#:itemDefaults ["editRange"]}}}})))
    (check-equal? (CompletionList-itemDefaults completion-list)
                  (CompletionListItemDefaults #:editRange (Range (Pos 2 1) (Pos 2 10))))
    (define items (CompletionList-items completion-list))
    (check-not-false
      (findf (lambda (i) (equal? (CompletionItem-label i) "long-var-name")) items))
    (for ([item (in-list items)])
      (check-pred omitted? (CompletionItem-textEdit item)))))
