#lang racket/base
;; Protection a document carries, and the owner's overrides (docs/RICH-DOCUMENTS-DESIGN.md §0).
;;
;; What Word calls Restrict Editing (w:documentProtection in settings.xml: read only, comments
;; only, tracked changes only, forms only), Mark as Final (the _MarkAsFinal custom property) and
;; "recommend read-only" (w:writeProtection) are flags in the file, not encryption: Word itself
;; lets anyone who knows the password, or none, stop them. Rackmac shows them and honours them by
;; default, and lets the person override them on purpose, in one of two ways:
;;   - edit anyway and keep the restriction in the saved file: a session decision, nothing here
;;     writes it (for tracked changes only, Rackmac simply edits in track mode, as Word does);
;;   - remove the restriction: `remove-protection-parts` rewrites settings.xml (and the Mark as
;;     Final property). This is the ethically sensitive one -- see `override-warning`.
;; A password on a restriction is detected, and `protection-opened-by?` checks one against the hash in the
;; file (password.rkt). Word's own "track changes on" (w:trackRevisions) is a separate, ordinary setting:
;; `track-revisions-parts` turns it on or off with no override. A digitally signed document is
;; broken by any save, so the core refuses to remove its protection; an encrypted document
;; (password to open) is not a zip at all, and package.rkt refuses it with a plain message.
(require racket/list racket/string "xml.rkt" "package.rkt" "password.rkt" "model.rkt" "content.rkt")
(provide (struct-out protection) docx-protection protection-reasons protection-only-to-read protection-opened-by? protection-content-items
         remove-protection-parts track-revisions-parts with-track-revisions override-warning tracked-only?)

;; edit: #f or "readOnly" "comments" "trackedChanges" "forms"; enforced?: whether Word enforces it.
(struct protection (edit enforced? password? track-revisions? recommend-read-only? marked-final? signed?) #:transparent)

(define override-warning
  (string-append
   "Its author wanted every change to be tracked. If you send it back with changes that are not tracked, the other side will not see them, "
   "which can be taken as misleading them."))

(define (on? e) (and e (not (member (x-attr e 'w:val) '("0" "false" "off")))))

(define (settings-name d)
  (define r (for/first ([r (in-list (part-rels (docx-pkg d) (docx-main d)))] #:when (regexp-match? #rx"/settings$" (or (rel-type r) ""))) r))
  (and r (resolve-target (docx-main d) (rel-target r))))
(define (custom-name d)
  (define r (for/first ([r (in-list (part-rels (docx-pkg d) ""))] #:when (regexp-match? #rx"/custom-properties$" (or (rel-type r) ""))) r))
  (cond [r (resolve-target "" (rel-target r))] [(package-ref (docx-pkg d) "docProps/custom.xml") "docProps/custom.xml"] [else #f]))

(define (final-property? e)
  (and (x? e) (regexp-match? #rx"(^|:)property$" (symbol->string (x-name e))) (equal? (x-attr e 'name) "_MarkAsFinal")))

(define (docx-protection d)
  (define sn (settings-name d))
  (define settings (and sn (package-xdoc (docx-pkg d) sn)))
  (define root (and settings (xdoc-root settings)))
  (define dp (and root (x-kid root 'w:documentProtection)))
  (define wp (and root (x-kid root 'w:writeProtection)))
  (define cn (custom-name d))
  (define custom (and cn (package-xdoc (docx-pkg d) cn)))
  (define final? (and custom (for/or ([p (in-list (x-elements (xdoc-root custom)))])
                               (and (final-property? p) (regexp-match? #rx"^(true|1)$" (string-trim (x-text p)))))))
  (protection (and dp (x-attr dp 'w:edit))
              (and dp (member (x-attr dp 'w:enforcement) '("1" "true" "on")) #t)
              (and (or (and dp (or (x-attr dp 'w:hashValue) (x-attr dp 'w:hash)))
                       (and wp (or (x-attr wp 'w:hashValue) (x-attr wp 'w:hash))))
                   #t)
              (and root (on? (x-kid root 'w:trackRevisions)) #t)
              (and wp (on? (let ([v (x-attr wp 'w:recommended)]) (and v (x 'r `((w:val . ,v)) '())))) #t)
              (and final? #t)
              ;; "signed" is what rackmac-odf writes for a signed OpenDocument text; no file of Word's has it
              (or (and dp (equal? (x-attr dp 'w:edit) "signed"))
                  (for/or ([n (in-list (package-names (docx-pkg d)))]) (regexp-match? #rx"^_xmlsignatures/" n))
                  (for/or ([r (in-list (part-rels (docx-pkg d) ""))]) (regexp-match? #rx"/digital-signature/origin$" (or (rel-type r) ""))))))

;; Plain sentences for the read-only-with-a-reason state and the banner, most binding first.
(define (protection-reasons p)
  (filter values
          (list (and (protection-signed? p) "It is digitally signed: saving it would break the signature.")
                (and (protection-enforced? p)
                     (case (protection-edit p)
                       [("readOnly") "Its author restricted it to reading only."]
                       [("comments") "Its author restricted it to comments only."]
                       [("trackedChanges") "Its author restricted it so that every change is tracked."]
                       [("forms") "Its author restricted it to filling in forms."]
                       [else #f]))
                (and (protection-enforced? p) (protection-password? p) "The restriction has a password.")
                (and (protection-marked-final? p) "Its author marked it as final.")
                (and (protection-recommend-read-only? p) "Its author recommends opening it read-only."))))

;; Whether the document is to be read and not changed until the person says so: #f, or (list why anyway?), where anyway? is #f when it cannot be changed at all.
;; One whose changes are to be tracked can be edited, as in Word, with tracking that stays on.
(define (protection-only-to-read p)
  (define why
    (protection-reasons (struct-copy protection p [password? #f] [enforced? (and (protection-enforced? p) (not (tracked-only? p)))])))
  (and (pair? why) (list (string->immutable-string (string-join why)) (not (protection-signed? p)))))
(define (tracked-only? p) (and (protection-enforced? p) (equal? (protection-edit p) "trackedChanges")))

;; Whether this is a password of the document's restriction, or of its read-only recommendation: #t, #f, or 'unknown when it cannot be checked.
(define (protection-opened-by? d password)
  (define-values (_sn sx) (settings-of d))
  (define answers
    (for*/list ([name (in-list '(w:documentProtection w:writeProtection))] [e (in-value (x-kid (xdoc-root sx) name))]
                #:when (and e (or (x-attr e 'w:hashValue) (x-attr e 'w:hash))))
      (password-of? e password)))
  (cond [(memv #t answers) #t] [(memq 'unknown answers) 'unknown] [else #f]))

;; For the content report: one 'restricted entry per reason.
(define (protection-content-items p)
  (for/list ([r (in-list (protection-reasons p))])
    (content-item 'restriction "Restriction" 'restricted 1 (list (cons #f r)))))

;; ---- overrides -----------------------------------------------------------------------------

;; Elements of w:settings that come after w:trackRevisions in the schema's sequence; extensions
;; (other prefixes) come last too.
(define after-track-revisions
  '(w:doNotTrackMoves w:doNotTrackFormatting w:documentProtection w:autoFormatOverride w:styleLockTheme
    w:styleLockQFSet w:defaultTabStop w:autoHyphenation w:consecutiveHyphenLimit w:hyphenationZone
    w:doNotHyphenateCaps w:showEnvelope w:summaryLength w:clickAndTypeStyle w:defaultTableStyle
    w:evenAndOddHeaders w:bookFoldRevPrinting w:bookFoldPrinting w:bookFoldPrintingSheets
    w:drawingGridHorizontalSpacing w:drawingGridVerticalSpacing w:displayHorizontalDrawingGridEvery
    w:displayVerticalDrawingGridEvery w:doNotUseMarginsForDrawingGridOrigin w:drawingGridHorizontalOrigin
    w:drawingGridVerticalOrigin w:doNotShadeFormData w:noPunctuationKerning w:characterSpacingControl
    w:printTwoOnOne w:strictFirstAndLastChars w:noLineBreaksAfter w:noLineBreaksBefore w:savePreviewPicture
    w:doNotValidateAgainstSchema w:saveInvalidXml w:ignoreMixedContent w:alwaysShowPlaceholderText
    w:doNotDemarcateInvalidXml w:saveXmlDataOnly w:useXSLTWhenSaving w:saveThroughXslt w:showXMLTags
    w:alwaysMergeEmptyNamespace w:updateFields w:hdrShapeDefaults w:footnotePr w:endnotePr w:compat
    w:docVars w:rsids w:attachedSchema w:themeFontLang w:clrSchemeMapping w:doNotIncludeSubdocsInStats
    w:doNotAutoCompressPictures w:forceUpgrade w:captions w:readModeInkLockDown w:smartTagType
    w:schemaLibrary w:shapeDefaults w:doNotEmbedSmartTags w:decimalSymbol w:listSeparator))
(define (comes-after-track? k)
  (and (x? k) (or (memq (x-name k) after-track-revisions) (not (regexp-match? #rx"^w:" (symbol->string (x-name k)))))))

(define (settings-of d)
  (define sn (settings-name d))
  (unless sn (raise-user-error 'protection "this document has no settings part"))
  (values sn (package-xdoc (docx-pkg d) sn)))

;; -> parts for docx->package #:parts: settings.xml without the restriction (and the read-only
;; recommendation), and the custom properties without Mark as Final.
(define (remove-protection-parts d #:track-revisions [track 'keep])
  (define p (docx-protection d))
  (when (protection-signed? p)
    (raise-user-error 'remove-protection "this document is digitally signed; removing its protection would break the signature"))
  (define-values (sn sx) (if (settings-name d) (settings-of d) (values #f #f)))
  (define root (and sx (xdoc-root sx)))
  (define cleared (and root (struct-copy x root [kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) '(w:documentProtection w:writeProtection)))))
                                                    (x-kids root))])))
  (define settings-part (and sx (cons sn (struct-copy xdoc sx [root (if (eq? track 'keep) cleared (set-track cleared (eq? track 'on)))]))))
  (define cn (custom-name d))
  (define custom (and cn (protection-marked-final? p) (package-xdoc (docx-pkg d) cn)))
  (append (if settings-part (list settings-part) '())
          (if custom
              (list (cons cn (struct-copy xdoc custom [root (struct-copy x (xdoc-root custom)
                                                                         [kids (filter (lambda (k) (not (final-property? k))) (x-kids (xdoc-root custom)))])])))
              '())))

(define (set-track root on?)
  (define without (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:trackRevisions)))) (x-kids root)))
  (struct-copy x root
               [kids (if on?
                         (let-values ([(head tail) (splitf-at without (lambda (k) (not (comes-after-track? k))))])
                           (append head (list (x 'w:trackRevisions '() '())) tail))
                         without)]))

;; The document with Word's own "track changes" on or off, also when it has no settings yet.
(define (with-track-revisions d on?)
  (define d1
    (if (settings-name d)
        d
        (struct-copy docx d
                     [pkg (package-with-part (docx-pkg d) (docx-main d) (resolve-target (docx-main d) "settings.xml") empty-settings
                                             "http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings"
                                             "application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml")])))
  (for/fold ([d d1]) ([p (in-list (track-revisions-parts d1 on?))])
    (struct-copy docx d [pkg (package-set (docx-pkg d) (car p) (cdr p))])))
(define empty-settings
  (string->bytes/utf-8 (string-append "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n"
                                      "<w:settings xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"/>")))

;; Word's own "track changes on": an ordinary setting, no override.
(define (track-revisions-parts d on?)
  (define-values (sn sx) (settings-of d))
  (list (cons sn (struct-copy xdoc sx [root (set-track (xdoc-root sx) on?)]))))
