#lang racket/base
;; What every command that edits a text does it with, and the one that a text view sends as a person types. Undo and Redo are the
;; history part's.
(require racket/contract/base racket/list racket/string (only-in "entries.rkt" line-break-caret line-break-edits line-break-label line-break?) "workspace.rkt"
         (only-in "../rally/rally/editor.rkt" selection? sel-range-empty? sel-range-from selection-cursor selection-main)
         (only-in "../rally/rally/main.rkt" signal signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" "../rackmac-kernel/part/documents.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" document-change? document-change-edits text-change [document? text?]))
(provide edit-text replace-text text-edits-type switch-mode
         (contract-out [said-author (-> context? (or/c #f string?))]           ; the same, or #f when the person never said a name: the one of the login is not told to others
                       [author (-> context? string?)]                          ; what stands at the changes that the person makes there, where they are tracked
                       [read-only-here? (-> context? boolean?)]               ; the same of the document that a command was run in, for a part, whose context has no record
                       [document-to-change? (-> document-number? boolean?)]   ; whether it is open and may be changed, for what is done some time after a command
                       [read-only-document? (-> document-record? boolean?)]   ; whether its kind can only be shown, or it is one that is open only to be read
                       ;; before it is shown: nothing changes this document. why: what the person is told of it, and whether they may change it all the same.
                       [only-to-read! (->* (document-number?) ((or/c #f why-to-read/c)) void?)]
                       [why-to-read (-> document-number? (or/c #f why-to-read/c))]
                       [why-to-read/c flat-contract?]
                       [no-longer-only-to-read! (-> document-number? void?)]
                       [edit-document! (->* (context? edits/c #:label string?) (#:base exact-nonnegative-integer? #:typing? boolean? #:carets (or/c #f selection?) #:source any/c #:author string?) void?)]))

(define (read-only-document? record)
  (define kind (registry-lookup 'document-kind (document-record-kind record)))
  (or (hash-has-key? (signal-ref to-read) (document-record-ref record)) (and kind (document-kind-read-only? (entry-value kind)))))

(define (read-only-here? ctx) (let ([record (context-record ctx)]) (and record (read-only-document? record))))
(define (document-to-change? number)
  (define record (workspace-document (signal-peek workspace-signal) number))
  (and record (not (read-only-document? record))))

;; Such as an earlier version. Its view says so, and the filter refuses what a command would do to it all the same.
(define to-read (signal (hasheqv)))      ; document's number -> (cons the entry of its filter, why)
(define why-to-read/c (list/c string? boolean?))
(define (only-to-read! number [why #f])
  (define filter
    (register! 'change-filter 'only-to-read (lambda (e _value) (and (eq? (hash-ref (edit-note e) 'purpose 'edit) 'background) (edit-change e)))
               #:scope (in-document number)))
  (void (signal-set! to-read (hash-set (signal-peek to-read) number (cons filter why)))))
(define (no-longer-only-to-read! number)
  (define its (hash-ref (signal-peek to-read) number #f))
  (when its
    (unregister! (car its))
    (void (signal-set! to-read (hash-remove (signal-peek to-read) number)))))
(define (why-to-read number) (let ([its (hash-ref (signal-ref to-read) number #f)]) (and its (cdr its))))

;; Who the person is to others who get their documents: what stands at a comment or a tracked change that they make. Until they say it, the name that
;; they log in with.
(define login-name (string->immutable-string (or (getenv "USER") (getenv "USERNAME") "Author")))
(void (register! 'setting 'author.name
                 (make-setting-spec 'author.name string? login-name
                                    #:doc "The name that stands at your comments and tracked changes." #:scopes '(everywhere))))
(define (author ctx)
  (define name (string-trim (context-setting ctx 'author.name)))
  (if (string=? name "") "Author" (string->immutable-string name)))

(define (said-author ctx) (let ([name (author ctx)]) (and (not (member name (list login-name "Author"))) name)))

(define edits/c (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))

;; Makes the edits in the command's document. base: the version of the document they were made for; the documents service moves
;; them past what was changed since. Typing in a document with nothing to save begins a step, so that Undo can stop at what was saved:
;; a save is no commit, and the history knows only those. carets: where the view's go, when no view put them there itself. source: of what is not the person's own step, such as a
;; request to the assistant (rackmac/undo). author: who made it, where changes are tracked.
(define (edit-document! ctx edits #:label label #:base [base (document-record-version (context-record ctx))] #:typing? [typing? #f]
                        #:carets [carets #f] #:source [source #f] #:author [by (author ctx)])
  (define number (context-document ctx))
  (define record (context-record ctx))
  (when (read-only-document? record) (raise-user-error "This document can be read here, and not changed."))
  (define then
    (cond [(= base (document-record-version record)) (document-record-value record)]
          [(call-service 'documents 'since number base) => (lambda (missed) (and (pair? missed) (commit-before (first missed))))]
          [else #f]))
;; a kind that tracks changes asks who made them
  (define note (let ([n (hasheq 'label label 'author by)]) (if source (hash-set n 'source source) n)))
  (define version
    (and then (call-service 'documents 'commit-one number base (text-change then edits)
                            (if typing? (hash-set* note 'typing? #t 'new-step? (not (document-modified? record))) note))))
  (cond
    [version
     (define view (context-view ctx))
     (when (and carets view)
       (arrange! (lambda (w) (let ([now (view-of w view)]) (if now ((view-change view (with-view now #:selection carets)) w) w)))))
     (when (or typing? carets) (place-caret! ctx number base edits))]
    [else
     (raise-user-error (if (= base (document-record-version record))
                           "That part of the document cannot be changed here."      ; a change-filter refused it
                           (format "~a: the document has moved on" label)))]))

;; What was typed may have become another change: words that are deleted while changes are tracked stay and are struck through. The view has put its
;; caret where its own edit left it, or back where it was if the text is the same, so that Backspace would stay at one letter. It goes to the end of
;; what was typed, before a break that was added to it, or to the side of what was to be deleted that the person was going to. After the view is done with the key, as arrange! has it.
(define (place-caret! ctx number base edits)
  (define view (context-view ctx))
  (define missed (and view (call-service 'documents 'since number base)))
  (define change (and (pair? missed) (null? (rest missed)) (commit-change (first missed))))
  (define made (if (document-change? change) (document-change-edits change) #f))
  (when (and made (pair? edits) (not (equal? made (map (lambda (e) (list (first e) (second e) (string->immutable-string (third e)))) edits))))
    (define e (last edits))
    (define its (view-of (context-workspace ctx) view))
    (define selection (and its (view-state-selection its)))
    (define forward?           ; Delete, with nothing selected
      (and selection (let ([main (selection-main selection)]) (and (sel-range-empty? main) (= (sel-range-from main) (first e))))))
    (define typed (filter (lambda (m) (not (string=? (third m) ""))) made))
    (define (moved place)
      (for/fold ([at place]) ([m (in-list made)] #:when (< (first m) place)) (+ at (string-length (third m)) (- (first m) (min place (second m))))))
    (define place
      (cond [(pair? typed) (let ([m (last typed)])
                             (+ (moved (first m)) (string-length (if (string-prefix? (third m) (third e)) (third e) (third m)))))]
            [(not (string=? (third e) "")) #f]
            [else (moved (if forward? (second e) (first e)))]))
    (when place
      (arrange! (lambda (w) (let ([now (view-of w view)]) (if now ((view-change view (with-view now #:selection (selection-cursor place))) w) w)))))))

;; Not a value a person picks, so it has no parent among the types of things that can be shown.
(define-presentation-type text-edits
  #:contract edits/c
  #:noun "changes to a text" #:parent #f #:examples (list '((0 0 "a")))
  #:doc "Replacements in a text: from, to and what goes there, all in the text as it was.")

;; version: of the document the edits were made for.
(define-command (edit-text [edits text-edits-type] [version number-type #:optional])
  #:title "Type" #:help "Changes the text as it was typed, pasted or deleted."
  #:applies (lambda (ctx) (text? (context-value ctx)))
  (let* ([now (document-record-version (context-record ctx))]
         [place (and (or (not version) (= version now)) (line-break-place edits))]
         [instead (and place (at-line-break ctx place))])
    (if instead
        (edit-document! ctx (line-break-edits instead) #:label (line-break-label instead) #:carets (selection-cursor (line-break-caret instead)))
        (edit-document! ctx edits #:base (or version now) #:label "Typing" #:typing? #t))))

;; What a line break does in a text of some kind, where that is more than a line break: in a list of a note it begins the next item.
(define-registry-kind line-break
  #:key symbol? #:value (procedure-arity-includes/c 2) #:access '(documents read)
  #:doc "What a single line break does in a text of a kind: given the document's record and the place, a line-break to make instead, or #f.")
;; Where a single line break is put in, when that is all the edits do.
(define (line-break-place edits)
  (and (= (length edits) 1) (equal? (rest (first edits)) (list (first (first edits)) "\n")) (first (first edits))))
(define (at-line-break ctx place)
  (for/or ([e (in-list (resolve-every 'line-break (context-scope ctx)))])
    (define made (with-handlers ([exn:fail? (lambda (_) #f)]) ((entry-value e) (context-record ctx) place)))      ; its failure is reported, and Enter is still Enter
    (and (line-break? made) made)))

;; The same for what is replaced by a search, however many places: one step of undo, which no typing joins.
(define-command (replace-text [edits text-edits-type] [version number-type #:optional])
  #:title "Replace" #:help "Puts other text in the places that were found."
  #:applies (lambda (ctx) (text? (context-value ctx)))
  (edit-document! ctx edits #:base (or version (document-record-version (context-record ctx))) #:label "Replace"))

;; Nor is a mode a value that a person picks: whoever has one, a part or the shell, has a command of its own for it, which calls this.
(define-presentation-type mode-name
  #:contract symbol? #:noun "way to show a document" #:parent #f #:examples '(as-text)
  #:doc "The name of a mode, which is an entry of the kind `mode`.")
(define-command (switch-mode [mode mode-name-type])
  #:title "Show in Another Way" #:help "Turns a way of showing the document on in this view, or off again."
  #:applies (lambda (ctx) (and (context-view ctx) (context-record ctx) #t))
  (let ([spec (registry-lookup 'mode mode)] [kind (document-record-kind (context-record ctx))] [view (context-view ctx)])
    (unless (and spec (let ([kinds (mode-spec-applies-to (entry-value spec))]) (or (null? kinds) (memq kind kinds))))
      (raise-user-error "This document cannot be shown in this way."))
    (arrange! (mode-change view mode (not (memq mode (view-state-modes (view-of (context-workspace ctx) view))))))))
