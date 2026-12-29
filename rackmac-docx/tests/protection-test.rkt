#lang racket/base
;; Protection: what is detected, what each override writes, and what is refused.
(require racket/list racket/runtime-path racket/string rackunit
         "../xml.rkt" "../package.rkt" "../model.rkt" "../protection.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")

(define (settings . kids)
  (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:settings " wml-namespaces ">"
                 "<w:zoom w:percent=\"100\"/>" (string-append* kids) "<w:defaultTabStop w:val=\"720\"/><w:compat/></w:settings>"))
(define (doc-with settings-xml #:extra [extra '()])
  (open-docx (make-package (doc-xml "<w:p><w:r><w:t>Text</w:t></w:r></w:p>")
                           #:parts (append (list (cons "word/settings.xml" settings-xml)) extra))))
(define tracked-only "<w:documentProtection w:edit=\"trackedChanges\" w:enforcement=\"1\" w:cryptAlgorithmSid=\"14\" w:hashValue=\"abc=\" w:saltValue=\"def=\" w:spinCount=\"100000\"/>")

(test-case "the restrictions Word writes, and their reasons"
  (for ([c '(("readOnly" "reading only") ("comments" "comments only") ("trackedChanges" "every change is tracked") ("forms" "filling in forms"))])
    (define p (docx-protection (doc-with (settings (format "<w:documentProtection w:edit=\"~a\" w:enforcement=\"1\"/>" (car c))))))
    (check-equal? (protection-edit p) (car c))
    (check-true (protection-enforced? p))
    (check-false (protection-password? p))
    (check-regexp-match (regexp (cadr c)) (car (protection-reasons p))))
  (define unenforced (docx-protection (doc-with (settings "<w:documentProtection w:edit=\"readOnly\" w:enforcement=\"0\"/>"))))
  (check-false (protection-enforced? unenforced))
  (check-equal? (protection-reasons unenforced) '() "an unenforced restriction is no restriction"))

(test-case "a password, track changes on, the read-only recommendation, Mark as Final"
  (define custom (string-append "<?xml version=\"1.0\"?><Properties xmlns=\"http://schemas.openxmlformats.org/officeDocument/2006/custom-properties\" "
                                "xmlns:vt=\"http://schemas.openxmlformats.org/officeDocument/2006/docPropsVTypes\">"
                                "<property fmtid=\"{D5CDD505-2E9C-101B-9397-08002B2CF9AE}\" pid=\"2\" name=\"_MarkAsFinal\"><vt:bool>true</vt:bool></property>"
                                "<property fmtid=\"{D5CDD505-2E9C-101B-9397-08002B2CF9AE}\" pid=\"3\" name=\"DocID\"><vt:lpwstr>NY-123456</vt:lpwstr></property></Properties>"))
  (define d (doc-with (settings "<w:writeProtection w:recommended=\"1\"/>" "<w:trackRevisions/>" tracked-only)
                      #:extra (list (cons "docProps/custom.xml" custom))))
  (define p (docx-protection d))
  (check-true (protection-password? p))
  (check-true (protection-track-revisions? p))
  (check-true (protection-recommend-read-only? p))
  (check-true (protection-marked-final? p))
  (check-equal? (length (protection-reasons p)) 4)
  ;; Removing protection: the restriction, the recommendation and Mark as Final go; the rest stays.
  (define parts (remove-protection-parts d))
  (define d2 (open-docx (docx->package d #:parts parts)))
  (define p2 (docx-protection d2))
  (check-false (protection-edit p2))
  (check-false (protection-recommend-read-only? p2))
  (check-false (protection-marked-final? p2))
  (check-true (protection-track-revisions? p2) "Word's own track-changes setting is kept by default")
  (define names (map x-name (x-elements (xdoc-root (package-xdoc (docx-pkg d2) "word/settings.xml")))))
  (check-equal? names '(w:zoom w:trackRevisions w:defaultTabStop w:compat))
  (check-true (string-contains? (bytes->string/utf-8 (package-ref (docx-pkg d2) "docProps/custom.xml")) "NY-123456")
              "other custom properties (a DMS document ID) are kept")
  (check-false (protection-track-revisions? (docx-protection (open-docx (docx->package d #:parts (remove-protection-parts d #:track-revisions 'off)))))))

(test-case "Word's track-changes setting is turned on in its place in the schema, and off again"
  (define d (doc-with (settings "<w:documentProtection w:edit=\"comments\" w:enforcement=\"1\"/>")))
  (define on (open-docx (docx->package d #:parts (track-revisions-parts d #t))))
  (check-equal? (map x-name (x-elements (xdoc-root (package-xdoc (docx-pkg on) "word/settings.xml"))))
                '(w:zoom w:trackRevisions w:documentProtection w:defaultTabStop w:compat)
                "before w:documentProtection, as the schema orders them")
  (check-equal? (protection-edit (docx-protection on)) "comments" "turning tracking on overrides nothing")
  (define off (open-docx (docx->package on #:parts (track-revisions-parts on #f))))
  (check-false (protection-track-revisions? (docx-protection off))))

(test-case "a signed document's protection is not removed"
  (define d (open-docx (package-set (docx->package (doc-with (settings tracked-only)))
                                    "_xmlsignatures/sig1.xml" #"<Signature/>")))
  (check-true (protection-signed? (docx-protection d)))
  (check-regexp-match #rx"digitally signed" (car (protection-reasons (docx-protection d))))
  (check-exn #rx"digitally signed" (lambda () (remove-protection-parts d))))

(test-case "what cannot be changed, and what the author asks of others"
  (define (its xml #:extra [extra '()]) (docx-protection (doc-with (settings xml) #:extra extra)))
  (define (only edit) (format "<w:documentProtection w:edit=\"~a\" w:enforcement=\"1\"/>" edit))
  (define signature (list (cons "_xmlsignatures/sig1.xml" "<Signature/>")))
  (check-equal? (protection-restriction (its (only "readOnly"))) '("Its author restricted it to reading only." #t))
  (check-equal? (protection-restriction (its (only "comments"))) '("Its author restricted it to comments only." #t))
  (check-equal? (protection-restriction (its tracked-only)) '("Its author restricted it so that every change is tracked." #f) "it is edited, with its changes tracked")
  (check-equal? (protection-restriction (its "<w:writeProtection w:recommended=\"1\"/>")) '("Its author recommends opening it read-only." #t))
  (check-false (protection-restriction (its "")))
  (for ([xml (list (only "readOnly") tracked-only "")]) (check-false (protection-only-to-read (its xml))))
  (define signed (its (only "readOnly") #:extra signature))
  (check-regexp-match #rx"digitally signed" (first (protection-only-to-read signed)))
  (check-false (second (protection-only-to-read signed)))
  (check-false (protection-restriction signed)))

(test-case "the password of a restriction or of a recommendation"
  (define its "w:cryptAlgorithmSid=\"4\" w:cryptSpinCount=\"10000\" w:hash=\"QiDOcpia1YzSVJPiKPwWebl9p/0=\" w:salt=\"uq81pJRRGFIY5U+E9gt8tA==\"")
  (for ([xml (list (format "<w:documentProtection w:edit=\"readOnly\" w:enforcement=\"1\" ~a/>" its) (format "<w:writeProtection w:recommended=\"1\" ~a/>" its))])
    (define d (doc-with (settings xml)))
    (check-true (protection-opened-by? d "test"))
    (check-false (protection-opened-by? d "tests")))
  (check-equal? (protection-opened-by? (doc-with (settings tracked-only)) "test") #f))

(test-case "the override warning names what is at stake"
  (check-regexp-match #rx"will not see them" override-warning))

(test-case "the corpus has no restrictions"
  (for ([f (in-list (directory-list corpus-dir #:build? #t))] #:when (regexp-match? #rx"[.]docx$" (path->string f)))
    (check-equal? (protection-reasons (docx-protection (open-docx (path->string f)))) '() (path->string f))))
