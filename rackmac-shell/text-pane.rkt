#lang racket/base
;; A text document in a pane: the service `editor`, whose provider is a part (rackmac-parts/editor), and what it is given of the view
;; it shows. The document, its caret and its undo are in the workspace, and none of them in the pane. So when the part is ended,
;; or another one is chosen, the pane is made again and nothing is lost.
;;
;; What a person types is an edit-text command. The view shows the document that the service has, whoever changed it, with what was typed and waits for its
;; turn (typing.rkt).
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" column computed element? focus! set-property! signal signal-map signal-observe! signal-peek signal-ref signal-set! signal-view signal-view-child split-pane? text)
         (only-in "../rally/rally/element.rkt" element-descendants element-focusable? element-root-of root-focused)
         (only-in "../rally/rally/editor.rkt" line-number-source make-editor-state text-style)
         "../rackmac-elements/main.rkt" (only-in "../rackmac-elements/handed.rkt" handed)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" call-view)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text make-document rope-length rope-line-count string->rope)
         "arrivals.rkt" "at-caret.rkt" "commands.rkt" "completing.rkt" "decorations.rkt" "entries.rkt" (only-in "files.rkt" file-name) "fold-mark.rkt" "folding.rkt" "heard.rkt" "inside.rkt" "link-layer.rkt" "look.rkt" "margin-places.rkt" "margins.rkt" "menus.rkt" "paper.rkt" "pattern-search.rkt" "recording.rkt" "registry-changes.rkt" "typing.rkt" "typing-keys.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" element-after-layout! while-attached!))   ; commands.rkt registers edit-text too
(provide (contract-out
          ;; attach: is given the element that has the text, whenever one is made. link-at: gives the link at a place in the text, or #f;
          ;; follow: is given the place of one that was clicked with Mod.
          [keep-focus! (-> element? void?)]     ; before what is in it is replaced
          [text-pane (-> view-id? #:attach (-> element? any) #:link-at (-> exact-nonnegative-integer? (or/c #f document-link?))
                         #:follow (-> exact-nonnegative-integer? any) element?)]))

;; It sees the text and has it changed without asking the documents service, so it must hold what that would ask for.
(register! 'service-slot 'editor
           (make-service-slot 'editor (-> pane? element-view?) #f #:deadline 200
                              #:provider-needs '((view elements) (documents read) (documents change))
                              #:doc "Shows a text and has a person edit it.")
           #:doc "Shows a text and has a person edit it.")
(register! 'setting 'services.editor
           (make-setting-spec 'services.editor symbol? 'default #:doc "Which provider the service editor uses."))

;; The commands are the part's. Of an editor that has none of a name, its line is not shown.
(for ([command (in-list '(find-in-text find-next find-previous))] [order (in-naturals 1)])
  (void (register! 'menu-item command (menu-item command 'edit 30 (* 10 order)))))

(define (text-pane view #:attach attach #:link-at link-at #:follow follow)
  (define found (signal #f #:equal? eq?))
  (define given (pane-of view found (lambda (element)
                                (set-property! sections 'text-element element)
                                (set-property! links 'text-element element)
                                (set-property! arrivals 'text-element element)
                                (follow-name! element view)
                                (offer-completions! element view)
                                (text-shown! view element)
                                (attach element))))
  (define here
    (signal-view #:grow 1 (following (lambda (chain) (provider-of 'editor chain)) (lambda (w) (and (view-of w view) view)))
                 (lambda (_)
                   (keep-focus! here)
                   (editor-for given view))))
  (define sections (fold-layer here (fold-mark #:visible? #f #:cursor 'pointer) #:grow 1
                               #:heading-at (lambda (place) (heading-at (signal-peek shown-signal) view place))
                               #:on-toggle (lambda (place) (run-from-window! view 'toggle-section place))))
  (define links (link-layer sections #:grow 1 #:view view #:link-at link-at #:on-follow follow))
  (define marks (computed (lambda () (append (signal-ref (pane-decorations given)) (let ([its (signal-ref found)]) (if its (list its) '()))))))
  (set-property! links 'marks-of-text (lambda () marks))
  (define arrivals (arrival-layer links #:grow 1 #:view view))
  (signal-view-child here)   ; made now, so that the focus can go there before the first layout
  (column #:grow 1 #:align 'stretch arrivals (caret-heard view)))

;; Who hears the text and not sees its tab knows by this which one it is.
(define (follow-name! element view)
  (define name (file-name view))
  (define (name! its) (set-property! element 'name its))
  (while-attached! element (lambda ()
                             (name! (signal-peek name))
                             (signal-observe! name name!))))

;; When the focus is in the editor that goes, it goes to the one that comes.
(define (keep-focus! here)
  (define root (element-root-of here))
  (when (and root (memq (root-focused root) (element-descendants here)))
    (element-after-layout! here (lambda ()
                                  (define target (findf (lambda (el) (and (element-focusable? el) (not (split-pane? el)))) (element-descendants here)))      ; what divides the pane takes keys too
                                  (when target (focus! target))))))

;; A provider whose view cannot be made is passed over, and the next one asked.
(define (editor-for given view)
  (let ask ([more 2])
    (define chain (chain-at (signal-peek workspace-signal) view))
    (define made
      (with-handlers ([exn:fail? values])
        (call-view (element-view-build ((service-ref 'editor chain) given)))))
    (cond
      [(element? made) made]
      [(zero? more) (text "The text could not be shown. The document is still open, and can be saved." #:wrap? #t)]
      [else
       (set-provider-aside! 'editor chain (if (exn? made) (exn-message made) "its view is not an element"))
       (ask (sub1 more))])))

(define numbers (list (line-number-source)))
(define nothing (new-document-record 1 'text (make-document (string->rope "")) #f))

(define (pane-of view found attach)
  ;; Closed, a view is out of the workspace before its element is out of the window.
  (define record (signal-map (lambda (w) (or (view-record w view) nothing)) shown-signal #:equal? eq?))
  (define value (signal-map document-record-value record #:equal? eq?))
  (define modes (signal-map (lambda (w) (view-modes w view)) workspace-signal))
  (define look (text-look-in view))
  (define changes (registry-signal))
  (define paper
    (computed (lambda ()
                (signal-ref changes)
                (define w (signal-ref shown-signal))
                (define r (view-record w view))
                (and r (paper-in r w view)))
              #:equal? equal?))
  ;; On paper a text is in the lines of its document, and only how large the pages are is the person's.
  (define font (computed (lambda () (let ([l (signal-ref look)]) (if (signal-ref paper) (text-style #:size (paper-text-size (signal-ref letters))) (text-look-font l)))) #:equal? equal?))
  (define spacing (computed (lambda () (let ([p (signal-ref paper)]) (if p (paper-look-line-spacing p) (text-look-line-spacing (signal-ref look)))))))
  (define edge-looks
    (computed (lambda ()
                (signal-ref changes)
                (define w (signal-ref shown-signal))
                (define r (view-record w view))
                (and r (edge-looks-for r w view)))
              #:equal? eq?))
  ;; What stands at the foot of the pages. While it is the same, so is the setup of the pages, and typing lays nothing out for it.
  (define feet
    (computed (lambda ()
                (signal-ref changes)
                (define w (signal-ref shown-signal))
                (define r (view-record w view))
                (if (and r (signal-ref paper)) (feet-for r w view) (hash)))
              #:equal? equal?))
  (define in-margins (margin-texts view (lambda () element)))
  (define edits-margins (computed (lambda () (signal-ref changes) (edits-margins? (signal-ref shown-signal) view))))
  (define pages (computed (lambda () (let ([p (signal-ref paper)]) (and p (setup-of p (signal-ref letters) #:looks (signal-ref edge-looks) #:feet (signal-ref feet) #:editable (and (signal-ref edits-margins) in-margins))))) #:equal? eq?))
  (define zoom (computed (lambda () (if (signal-ref paper) (text-look-larger (signal-ref look)) 1))))
  (define paragraph-space
    (computed (lambda ()
                (signal-ref changes)
                (define w (signal-ref shown-signal))
                (define r (view-record w view))
                (if r (paragraph-space-in r w view) 'both))))
  ;; Room for the numbers of the lines, as wide as the last of them; for three figures at least, so that a text that is begun does not move at its tenth line.
  (define gutter
    (computed (lambda ()
                (if (text-look-line-numbers? (signal-ref look))
                    (list (cons 'numbers (max 3 (string-length (number->string (rope-line-count (document-text (signal-ref value))))))))
                    '()))
              #:equal? equal?))
  (define read-only? (computed (lambda () (read-only-document? (signal-ref record)))))
  (define typing-keys
    (computed (lambda ()
                (signal-ref changes)
                (signal-ref modes)
                (define r (signal-ref record))
                (if (and r (not (signal-ref read-only?))) (typing-keys-for (signal-peek shown-signal) view) '()))
              #:equal? equal?))
  ;; A header or a note types as any text.
  (define keys
    (signal-map (lambda (its) (for/hash ([k (in-list its)]) (values (car k) (handed (lambda (context) (and (not (margin-in view)) ((cdr k) (signal-peek record) context))))))) typing-keys))
  (define element #f)
  (define (page-moved!) (when element (note-page! view element (signal-peek paper))))
  (define its-own #f)      ; the selection of the text itself, while something in it has the keyboard (inside.rkt)
  (define (state) (view-of (signal-peek shown-signal) view))
  (define (record-length) (rope-length (document-text (signal-peek value))))
  ;; What a recording needs is where the edit is beside the caret, as it was before.
  (define (typed! edits)
    (define before (state))
    (open-where-edited! (signal-peek shown-signal) view edits)
    (send-edits! view 'edit-text edits (lambda () (note-typed! edits (and before (view-state-selection before))))))
  ;; Whose decorations there are, and how the functions that make them stand: a part that comes, goes or is changed while it runs shows at once.
  (define makers
    (computed (lambda ()
                (signal-ref changes)
                (cons (functions-now) (for*/list ([kind (in-list '(text-decorations page-decorations selection-decorations))] [e (in-list (registry-entries kind))]) (entry-id e))))
              #:equal? equal?))
  (define looks
    (computed (lambda ()
                (signal-ref makers)
                (signal-ref modes)
                (signal-ref paper)
                (decorations-for (signal-ref record) (signal-peek shown-signal) view))))
  (define selection (signal-map (lambda (w) (let ([v (view-of w view)]) (and v (view-state-selection v)))) shown-signal))
  (define selection-looks
    (computed (lambda ()
                (signal-ref makers)
                (signal-ref modes)
                (selection-decorations-for (signal-ref record) (signal-peek shown-signal) view (signal-ref selection)))))
  (define folds (signal-map (lambda (w) (let ([v (view-of w view)]) (if v (view-state-folds v) '()))) shown-signal))
  (define folded (signal-map (lambda (_folds) (let ([v (state)]) (if v (fold-looks v) '()))) folds))
  (pane view
        (signal-map (lambda (v) (make-editor-state (document-text v) #:properties (document-properties v))) value #:equal? eq?)
        (signal-map (lambda (w)
                      (define v (view-of w view))
                      (unless (inside? view) (set! its-own (and v (view-state-selection v))))
                      its-own)
                    shown-signal)
        (computed (lambda () (append (if (text-look-line-numbers? (signal-ref look)) numbers '()) (signal-ref looks) (signal-ref selection-looks) (signal-ref folded))))
        font (signal-map text-look-wrap? look) spacing paragraph-space pages zoom gutter keys read-only?
        (handed (lambda () (let ([place (let ([v (state)]) (and v (view-state-scroll v)))]) (and (exact-nonnegative-integer? place) place))))     ; or it is that of a table (document-pane.rkt)
        (handed typed!)
        (handed (lambda (edits) (send-edits! view 'replace-text edits)))
        (handed (lambda (search text with done) (handed (find-apart! search text with done))))
        (handed (lambda (source) (signal-set! found source)))
        (handed (lambda (words places) (run-from-window! view 'list-found words places)))
        ;; While something in the text has the keyboard only a program, such as Find, selects here, and then that is what is selected.
        (handed (lambda (selection)
                  (page-moved!)
                  (cond [(not (inside? view)) (let ([size (record-length)]) (after-typing! (lambda () (note-selected! selection size)))) (update-view! view #:selection selection)]
                        [(not (equal? selection its-own)) (back-outside! view selection)])))
        (handed (lambda (position) (update-view! view #:scroll position)))
        (handed (lambda (_count) (page-moved!)))
        (handed (lambda (inner) (margin-opened! view inner)))
        (handed zoom-text!)
        (handed (lambda (el) (set! element el) (attach el)))
        (handed (lambda (name extend?) (unless (margin-in view) (after-typing! (lambda () (note-key! name extend?))))))))
