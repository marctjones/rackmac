#lang rackmac/part
;; The panel Version History: what the document in front was each time it was saved (rackmac #847). An earlier version is opened to be read, compared with what the document
;; is now, put back in one step of Undo, or given a name. The service `versions` has them; nothing here knows where they are kept, or reaches a file.
(require racket/list racket/string rackmac/docx rackmac/documents rackmac/shell rackmac/text)
(provide start)

(define (start _grants)
  (add-command! 'open-version "Open Version" "Shows this version in a tab of its own, to read and to copy from." open-version! has-document? 10)
  (add-command! 'compare-version "Compare with Now" "Shows in a new document what was changed since this version, as tracked changes." compare! text? 20)
  (add-command! 'restore-version "Restore Version" "Makes the document what it was in this version. Undo takes that back." restore! text? 30)
  (add-command! 'name-version "Name Version\u2026" "Gives this version a name, such as Sent to the client. One with a name is never thinned out. No name takes it away." name! has-document? 40
                (make-argument 'name string-type #:prompt "Name of the version"))
  (register! 'panel 'versions
             (panel "Version History" 'right versions #:type 'kept-version #:columns '(("Saved" 170) ("Name" #f))
                    #:empty "No earlier versions. One is kept when you save, unless that is turned off.")))

(define (add-command! name title help run applies? order . more)
  (register! 'command name
             (make-command name run #:title title #:help help #:applies applies? #:repeatable? #f
                           #:arguments (cons (make-argument 'version kept-version-type #:from-subject? #t) more))))
(define (has-document? ctx) (and (context-document ctx) #t))
(define (text? ctx) (document? (context-value ctx)))

(define (versions ctx) (if (context-document ctx) (call-service 'versions 'list (context-document ctx)) '()))
(define (file-of ctx version) (call-service 'versions 'file (context-document ctx) (kept-version-id version)))
(define (document-of ctx version) (call-service 'versions 'document (context-document ctx) (kept-version-id version)))

;; ---- what is done with one --------------------------------------------------------------------------------

;; Colons cannot be in the name of a file.
(define (open-version! ctx version)
  (define name (call-service 'versions 'file-name (context-document ctx)))
  (define ending (first (regexp-match #rx"(?:[.][^.]*)?$" name)))
  (void (run-named-command 'open-copy ctx (format "~a (~a)~a" (string-trim name ending #:left? #f) (string-replace (time-in-words (kept-version-time version)) ":" ".") ending) (file-of ctx version) #t)))

;; Two notes are compared as documents with a paragraph for each line.
(define (compare! ctx version)
  (define earlier (file-of ctx version))
  (define (whole-text document) (text->docx (rope->string (document-text document))))
  (define compared
    (cond [(open-text? earlier) (let ([now (or-told (open-text->docx (call-service 'versions 'now (context-document ctx))))]) (docx-compared (or-told (open-text->docx earlier)) now (author ctx)))]
          [(regexp-match? #rx#"^PK\3\4" earlier) (docx-compared earlier (call-service 'versions 'now (context-document ctx)) (author ctx))]
          [else (docx-compared (whole-text (document-of ctx version)) (whole-text (context-value ctx)) (author ctx))]))
  (void (run-named-command 'open-copy ctx "Comparison.docx" (or-told compared))))
(define (open-text? bytes) (regexp-match? #rx#"^PK.*mimetypeapplication/vnd.oasis.opendocument.text" (subbytes bytes 0 (min 100 (bytes-length bytes)))))
(define (or-told v) (if (string? v) (error v) v))
(define (author ctx) (let ([name (string-trim (context-setting ctx 'author.name))]) (if (string=? name "") "Author" (string->immutable-string name))))

;; It is not a change that is tracked: it takes away what was tracked since, too.
(define (restore! ctx version)
  (define change (document-difference (context-value ctx) (document-of ctx version)))
  (define base (snapshot-version (call-service 'documents 'read (context-document ctx))))
  (unless (call-service 'documents 'commit-one (context-document ctx) base change (hasheq 'label "Restore Version" 'wordprocessor-structure #t))
    (error "This document can be read here, and not changed.")))

(define (name! ctx version name)
  (define its (string-trim name))
  (call-service 'versions 'name (context-document ctx) (kept-version-id version) (if (string=? its "") #f (string->immutable-string its))))
