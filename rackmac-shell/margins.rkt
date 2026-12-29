#lang racket/base
;; Headers, footers and footnotes that are edited where they stand on the page (rally #622). Rally opens them, draws them and has a text view of its own there. What is typed is a change of
;; the document that they belong to, so Undo, saving and the recovery copies have it like any other: the document's kind says which change it is.
;;
;;   (register! 'margin-typing 'wordprocessor (lambda (record place edits note) change-or-#f) #:scope (in-kind 'docx))
;;
;; The pages show the document then as it is, and so the text that is edited (paper.rkt).
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon signal-peek)
         (only-in "../rally/rally/element.rkt" element-root-of)
         (only-in "../rally/rally/editor.rkt" changes-replacements editor-state-text editor-state? margin-text margin-text? text-view-document text-view-margin-view text-view-select! text-view-selection text-view? transaction-changes)
         (only-in "../rackmac-kernel/part/text.rkt" document-change? rope->string)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-elements/owners.rkt" element-after-layout!) "commands.rkt" "margin-places.rkt" "workspace.rkt")
(provide margin-typing-kind
         (contract-out
          [edits-margins? (-> workspace? view-id? boolean?)]     ; whether the kind of what the view shows has a way for it
          ;; Gives a text of a page as one that can be edited there, for setup-of: from its document, its place, its name and its decorations. element: gives the text view.
          [margin-texts (-> view-id? (-> any/c) (-> editor-state? pair? string? list? margin-text?))]
          [margin-opened! (-> view-id? (or/c #f text-view?) void?)]))      ; as the text view's #:on-margin tells it

(define-registry-kind margin-typing
  #:key symbol?
  ;; place: as margin-of has it. edits: as edit-text has them, in the text that stands there.
  #:value (-> document-record? pair? list? hash? (or/c #f document-change?)) #:access '(documents change)
  #:doc "What typing in a header, a footer or a text at the foot of a page changes in a document of a kind.")

(define (typing-entry w view)
  (for/first ([e (in-list (resolve-every 'margin-typing (scope-chain w (current-registry) view)))]) e))

(define places (make-ephemeron-hasheq))      ; a text on a page -> its place

(define (edits-margins? w view) (and (typing-entry w view) #t))
(define ((margin-texts view element) state place name decorations)
  (hash-set! places state place)
  (margin-text state #:name name #:decorations decorations
               #:on-change (lambda (_new edit) (typed! view place state (changes-replacements (transaction-changes edit)) element))
               #:on-selection (lambda (from to) (when (margin-in view) (set-margin! view (list place (min from to) (max from to)))))))

(define (margin-opened! view inner)
  (define place (and inner (hash-ref places (text-view-document inner) #f)))
  (set-margin! view (and place (let-values ([(from to) (text-view-selection inner)]) (list place (min from to) (max from to))))))

(define (typed! view place state edits element)
  (define record (view-record (signal-peek shown-signal) view))
  (define selected (margin-in view))
  (when (and record (pair? edits) (memq (run-from-window! view 'edit-margin place edits (document-record-version record)) '(done running)))
    ;; as in the text itself (place-caret! in commands.rkt): what is deleted while changes are tracked stays, and the caret goes past it
    (define e (last edits))
    (define nothing-selected? (and selected (= (second selected) (third selected))))
    (define el (element))
    (define (place-caret!)
      (define inner (text-view-margin-view el))
      (define now (and inner (rope->string (editor-state-text (text-view-document inner)))))
      (when (and inner (equal? (first (or (margin-in view) '(#f))) place) (not (string=? now (with-edits (rope->string (editor-state-text state)) edits))))
        ;; what stands after the edit is as it was. The number of a note is not deleted, and the caret stays after it
        (define after (- (string-length now) (- (string-length (rope->string (editor-state-text state))) (second e))))
        (define at (cond [(or (not (string=? (third e) "")) (and nothing-selected? (= (second selected) (first e)))) after]
                         [(and (< (first e) after) (char=? (string-ref now (first e)) #\uFFFC)) (add1 (first e))]
                         [else (first e)]))
        (define most (sub1 (string-length now)))
        (text-view-select! inner (min at most) (min at most))))
    ;; the pages show what became of it with the next layout
    (when (and (text-view? el) (element-root-of el)) (element-after-layout! el (lambda () (call-soon place-caret!))))))
(define (with-edits s edits)
  (for/fold ([s s]) ([e (in-list (sort edits > #:key first))]) (string-append (substring s 0 (first e)) (third e) (substring s (second e)))))

;; version: of the document whose text was on the page.
(define-command (edit-margin [place value-type] [edits text-edits-type] [version number-type])
  #:title "Type" #:help "Changes a header, a footer or a note as it was typed, pasted or deleted." #:repeatable? #f
  (let* ([record (context-record ctx)]
         [entry (and record (typing-entry (context-workspace ctx) (context-view ctx)))])
    (unless entry (raise-user-error "This cannot be changed here."))
    (when (read-only-document? record) (raise-user-error "This document can be read here, and not changed."))
    (unless (= version (document-record-version record)) (raise-user-error "The document has moved on, and this was not typed in it."))
    (define note (hasheq 'typed-in place 'label "Typing" 'author (author ctx) 'typing? #t 'new-step? (not (document-modified? record))))
    (define change ((entry-value entry) record place edits note))
    (unless (and change (call-service 'documents 'commit-one (context-document ctx) version change note))
      (raise-user-error "That part of the document cannot be changed here."))))
