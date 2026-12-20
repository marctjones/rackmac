#lang racket/base
;; The Word document's banner (docs/RICH-DOCUMENTS-DESIGN.md §8, rd-banner; §2.4): an InfoBar row
;; above the view (docs/UI-DESIGN.md: border 8, spacing 8, one line of text) that says why the
;; document is read-only and what in it is not shown as editable text -- the content report's
;; warnings (charts, equations, embedded objects, hidden text, restrictions) -- so nobody works on a
;; document unaware of what it holds. Show Details lists each item and where it is, and choosing one
;; selects its place; Open in Word hands the file to Word. Both are parameters, so tests answer them.
;; Its label and buttons are Rackmac's own controls (ui/controls/; docs/TEXT-ENGINE-DESIGN.md §8,
;; "The chrome", step 2); the buttons take no keyboard focus, so a click leaves it in the document.
(require racket/class racket/gui/base racket/list racket/string racket/system
         "../../picker.rkt" "../../editor.rkt" "../../ui/layout.rkt" "../../ui/controls/main.rkt"
         (only-in "docx-lib.rkt" content-item-message content-item-label content-item-examples))
(provide docx-banner% banner-text banner-detail-items pick-banner-detail open-in-word)

;; The banner's line, or #f when there is nothing to say.
(define (banner-text reason warnings)
  (define about
    (cond [(null? warnings) #f]
          [(null? (cdr warnings)) (content-item-message (car warnings))]
          [else (format "~a things in this document are not shown as editable text." (length warnings))]))
  (cond [(and reason about) (string-append reason " " about)]
        [else (or reason about)]))

;; Show Details' rows: (list title where value), value the (block-id . offset) to select or #f.
(define (banner-detail-items warnings)
  (append*
   (for/list ([w (in-list warnings)])
     (define examples (content-item-examples w))
     (if (null? examples)
         (list (list (content-item-message w) "" #f))
         (for/list ([ex (in-list examples)])
           (list (content-item-message w)
                 (let ([d (cdr ex)]) (if (and (string? d) (not (string=? d ""))) d ""))
                 (car ex)))))))

;; items -> the chosen row's value, or #f.
(define pick-banner-detail
  (make-parameter (lambda (items) (pick "Not Shown as Editable Text" items #:detail-heading "Where"))))

;; path -> #t when Word took the file.
(define open-in-word
  (make-parameter
   (lambda (path)
     (and (find-executable-path "open")
          (system* (find-executable-path "open") "-b" "com.microsoft.Word" (path->string path))))))

;; document: a docx-document%. Hidden when there is nothing to say.
(define docx-banner%
  (class horizontal-panel%
    (init-field document)
    ;; Each control's canvas carries its focus ring's room on every side (focus-margin): the border
    ;; and spacing give it back, keeping 8 px between the boxes.
    (super-new [border (- bar-border focus-margin)] [spacing (- bar-spacing (* 2 focus-margin))]
               [stretchable-height #f] [alignment '(left center)])
    (define warnings (send document content-warnings))
    (define text (banner-text (send document typing-refusal) warnings))   ; read-only, else why typing waits
    ;; A bar label: its width is the row's, never its sentence's. A message% as wide as a long
    ;; sentence made the window wider when the Comments panel opened (seen in the app at 1,100 pt);
    ;; this one takes the room there is and shortens the sentence with "…" where there is less.
    (define label (new bar-label-control% [parent this] [label (or text "")] [stretchable-width #t]))
    (define details
      (and (pair? warnings)
           (new button-control% [parent this] [label "Show Details…"] [takes-focus? #f]
                [callback (lambda (b e) (show-details!))])))
    (define word (new button-control% [parent this] [label "Open in Word"] [takes-focus? #f]
                      [callback (lambda (b e) (open-word!))]))
    (define/public (banner-label) text)
    (define/public (details-button) details)
    (define/public (word-button) word)
    (define/public (shown?) (and text #t))

    (define/public (show-details!)
      (define loc ((pick-banner-detail) (banner-detail-items warnings)))
      (define pos (and loc (send document locator->position loc)))
      (when pos
        (send document set-position pos (min (send document last-position) (add1 pos)))
        (send document take-focus!)))

    (define/public (open-word!)
      (define p (send (send document get-tab) get-path))
      (cond [(not p) (message "Save the document first, so Word can open it.")]
            [((open-in-word) p) (message "Opening ~a in Word." (send (send document get-tab) get-name))]
            [else (message "Word did not open ~a. Is Microsoft Word installed?" (send (send document get-tab) get-name))]))))
