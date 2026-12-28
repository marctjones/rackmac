#lang racket/base
;; What comes into a text from outside, by Paste or by being dropped on it: files, a picture, or words. A kind of document says what it does with
;; them, and what it leaves the text view pastes as it always does (rackmac #963).
;;
;;   (register! 'text-arrivals 'markdown (lambda (view form value from to version) (and (eq? form 'picture) (keep-it! ...) #t)) #:scope (in-kind 'markdown))
;;
;; And what goes out: Copy and Cut put the words in the clipboard as they always do, and with them the forms that the kind makes of the place, such as HTML, which
;; other programs take instead when they can show it.
;;
;;   (register! 'text-copies 'markdown (lambda (view from to) (list (as-html (lambda () ...)))) #:scope (in-kind 'markdown))
;;
;; What is copied from a document with formatting, or from a note, goes back into a document with formatting as it was, when a part of its kind says which of its commands puts
;; it there. The clipboard has only a mark for it, and the document itself stays here: so it is never read from what another program could have written.
;;
;;   (register! 'styled-paste 'wordprocessor 'wordprocessor-paste #:scope (in-kind 'docx))
;;
;; All three go from what has the keyboard outwards, so the layer hears them when the editor's own keys leave them alone, as those of rackmac-parts/editor do.
(require racket/contract/base racket/file racket/list
         (only-in "../rally/rally/main.rkt" as-html as-own as-rtf as-text clip clip-ref request-clipboard set-clipboard! signal-peek theme-color)
         (only-in "../rally/rally/element.rkt" define-element drag-data-files drag-data-forms drop-event-actions drop-event-data drop-event-x drop-event-y drop-target
                  element-absolute-bounds element-children element-data element-root-of element-theme element? event-type intrinsic-size invalidate! key-event-key key-event-mods layout-child! place-child!
                  properties property request-drag-data root-focused shortcut? takes/c)
         (only-in "../rally/rally/draw.rkt" fill-rect! rect-h rect-w rect-x rect-y)
         (only-in "../rally/rally/editor.rkt" sel-range-from sel-range-to selection-main selection-ranges text-view-position-at text-view-position-rect text-view-run! text-view-state-of
                  editor-state-properties editor-state-text empty-property-set html->styled-text property-set-paste rich-text rope->string rope-length rope-line-count rope-char-ref rope-ref-string
                  state-styled-text string->rope styled-text->html styled-text->rtf styled-text-plain? styled-text-properties styled-text-string rtf->styled-text text-view-document text-view-state-selection text-view?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text document?) "inside.rkt" "workspace.rkt")
(provide text-arrivals-kind text-copies-kind styled-paste-kind arrival-layer
         (contract-out ;; Puts words with their formatting where the selection of that view is, or gives #f where its kind has no way for it. from, to: in the document.
                       [paste-styled! (-> view-id? document? exact-nonnegative-integer? exact-nonnegative-integer? any/c)]
                       ;; Whether that view's kind has one: it shows formatting, and not the marks of Markdown.
                       [takes-styled? (-> view-id? boolean?)]
                       ;; What another program copied, as a document with Rally's own names for formatting, or #f.
                       [html->document (-> string? (or/c #f document?))]
                       [rtf->document (-> string? (or/c #f document?))]
                       [words->document (-> string? (or/c #f document?))]
                       [whole (-> document? (list/c document? exact-nonnegative-integer? exact-nonnegative-integer?))]
                       [taker-in (-> view-id? (or/c #f procedure?))]))

;; 'promised: files too, which another program, such as Mail or Photos, had only promised and wrote for this into a new folder. Who takes them has to keep them
;; somewhere else and delete that folder.
(define form/c (or/c 'files 'promised 'text 'picture))
(define-registry-kind text-arrivals
  #:key symbol?
  ;; What came, as Rally's clipboard gives that form, the place it is for, from and to, and the version of the document that they are of. On the window's
  ;; thread; gives whether it takes it.
  #:value (-> view-id? form/c any/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? any/c)
  #:access '(documents change)
  #:doc "What a kind of document does with files, pictures and words that are pasted or dropped into it.")

(define-registry-kind text-copies
  #:key symbol?
  ;; Of the stretch from and to, which has something in it: what as-html and the like of rally give, the best first. On the window's thread.
  #:value (-> view-id? exact-nonnegative-integer? exact-nonnegative-integer? list?)
  #:access '(documents read)
  #:doc "The further forms, such as HTML, in which a kind of document gives other programs what is copied from it.")

;; It is given the document, and from where to where.
(define-registry-kind styled-paste
  #:key symbol? #:value symbol?
  #:doc "The command of a kind of document that puts words there with the formatting they had where they were copied.")

;; The nearest of that kind of entry, or #f.
(define (nearest kind view)
  (define w (signal-peek workspace-signal))
  (define all (if (view-record w view) (resolve-every kind (scope-chain w (current-registry) view)) '()))
  (and (pair? all) (entry-value (first all))))
(define (taker-in view)
  (define take (nearest 'text-arrivals view))
  (define version (and take (document-record-version (view-record (signal-peek workspace-signal) view))))
  (and take (lambda (form value from to) (take view form value from to version))))

;; The first of these that there is. A program that copies words may give a picture of them too, and one that copies a file its name.
(define in-order '(files text picture))

(define-element arrival-layer
  #:properties (properties [view #f #:contract (or/c #f view-id?)]
                           [text-element #f #:contract (or/c #f element?)])
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define inside (car (element-children el)))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             its)
  #:edits (lambda (el)
            (define text (with-keyboard el))
            (define some? (and text (ormap (lambda (r) (< (sel-range-from r) (sel-range-to r))) (selection-ranges (selected text)))))
            (define writable? (and (typed-in el) #t))
            (if text (hasheq 'copy some? 'cut (and some? writable?) 'paste writable?) (hasheq)))
  #:on-event (lambda (el e)
               (case (event-type e)
                 [(focus) (heard-focus el) #f]
                 [(copy) (and (with-keyboard el) (copy! el 'copy))]
                 [(cut) (and (typed-in el) (copy! el 'cut))]
                 [(paste) (and (typed-in el) (paste! el))]
                 [(key-down)
                  (define key (and (shortcut? e) (null? (remq* '(meta control) (key-event-mods e))) (key-event-key e)))
                  (case key
                    [(#\c #\C) (and (with-keyboard el) (copy! el 'copy))]
                    [(#\x #\X) (and (typed-in el) (copy! el 'cut))]
                    [(#\v #\V) (and (typed-in el) (paste! el))]
                    [else #f])]
                 [else #f]))
  #:paint-over (lambda (el g _w _h) (paint-mark el g))
  #:drop (lambda (el) (drop-target #:over (lambda (e) (define place (drop-place el e)) (mark! el place) (and place 'copy))
                                   #:on-leave (lambda () (mark! el #f))
                                   #:on-drop (lambda (e _action) (dropped! el e)))))

(define (writable el)
  (define text (property el 'text-element))
  (and text (text-view? text) (not (property text 'read-only?)) text))
;; The text, while it is what has the keyboard, and not a field beside it or something in it. typed-in: when it can be changed, too.
(define (with-keyboard el)
  (define text (property el 'text-element))
  (and text (text-view? text) (eq? (root-focused (element-root-of el)) text) text))
(define (typed-in el) (and (writable el) (with-keyboard el)))
(define (selected text) (text-view-state-selection (text-view-state-of text)))

;; The text has the keyboard again, and not something in it.
(define (heard-focus el)
  (define text (property el 'text-element))
  (when (and text (property el 'view) (eq? (root-focused (element-root-of el)) text))
    (back-outside! (property el 'view) (selected text))
    (outside-focused! (property el 'view))))

;; how: 'copy or 'cut. Several places at once are their words alone.
(define (copy! el how)
  (define text (with-keyboard el))
  (define at (selection-main (selected text)))
  (define-values (from to) (values (sel-range-from at) (sel-range-to at)))
  (define words (and (< from to) (null? (rest (selection-ranges (selected text)))) (rope-ref-string (editor-state-text (text-view-document text)) from to)))
  (define forms-of (and words (property el 'view) (nearest 'text-copies (property el 'view))))
  (define forms (if forms-of (forms-of (property el 'view) from to) '()))      ; before the words are cut
  (define state (text-view-document text))
  (define styled (and words (null? forms) (state-styled-text state from to)))
  (text-view-run! text how)
  (define all
    (cond [(pair? forms) forms]
          [(and styled (not (styled-text-plain? styled))) (list (as-html (lambda () (styled-text->html styled))) (as-rtf (lambda () (styled-text->rtf styled))))]
          [else '()]))
  (when (or (pair? all) (and styled (pair? (styled-text-properties styled))))
    (define mark (string->bytes/utf-8 (format "~a-~a" (current-inexact-milliseconds) (random 1000000000))))
    (define kept (apply clip (append all (list (as-text words)))))
    (set! last-copied (list mark (if (pair? forms)
                                     (lambda () (let ([its (clip-ref kept 'html)]) (let ([d (and its (html->document its))]) (and d (whole d)))))
                                     (lambda () (list (rich-text (editor-state-text state) (editor-state-properties state)) from to)))))
    (set-clipboard! (apply clip (as-own own-form mark) (append all (list (as-text words))))))
  #t)

(define own-form "org.rackmac.copied-words")
(define last-copied #f)          ; #f, or (list mark procedure), which gives (list document from to), or #f when that cannot be read
(define (whole d) (cons d (all-of d)))
;; One paragraph is words for the middle of a line, and more than one are paragraphs of their own.
(define (all-of d)
  (define-values (text size) (values (document-text d) (rope-length (document-text d))))
  (list 0 (if (and (= (rope-line-count text) 2) (char=? (rope-char-ref text (sub1 size)) #\newline)) (sub1 size) size)))
(define (html->document html) (styled->document (html->styled-text html #:rich? #t)))
(define (rtf->document rtf) (styled->document (rtf->styled-text rtf #:rich? #t)))
(define (words->document words) (and (positive? (string-length words)) (rich-text (string->rope words) empty-property-set)))
(define (styled->document st)
  (and st (positive? (string-length (styled-text-string st)))
       (rich-text (string->rope (styled-text-string st)) (property-set-paste empty-property-set 0 (styled-text-properties st)))))
(define (takes-styled? view) (and (nearest 'styled-paste view) #t))
(define (paste-styled! view document from to)
  (define command (nearest 'styled-paste view))
  (and command (run-from-window! view command document from to) #t))

(define (paste! el)
  (define text (typed-in el))
  (define view (property el 'view))
  (define one? (null? (rest (selection-ranges (selected text)))))
  (define (still-there?) (and (eq? (writable el) text) (element-root-of text)))      ; the clipboard's owner can take its time
  (define (plainly!) (void (text-view-run! text 'paste)))
  (define (as-usual!)
    (if (and view one? (taker-in view))
        (request-clipboard in-order
                           (lambda (form value)
                             (when (and form (still-there?))
                               (define take (taker-in view))
                               (define at (selection-main (selected text)))
                               (unless (and take (take form value (sel-range-from at) (sel-range-to at))) (plainly!)))))
        (plainly!)))
  (if (and view one? last-copied (nearest 'styled-paste view))
      (request-clipboard (cons own-form in-order)
                         (lambda (form value)
                           (when (still-there?)
                             (define its (and (equal? form own-form) (equal? value (first last-copied)) ((second last-copied))))
                             (unless (and its (apply paste-styled! view its)) (as-usual!)))))
      (as-usual!))
  #t)

;; Where what is dragged would go, as a caret there.
(define (mark! el place)
  (unless (equal? place (hash-ref (element-data el) 'mark #f))
    (hash-set! (element-data el) 'mark place)
    (invalidate! el '(paint))))
(define (paint-mark el g)
  (define place (hash-ref (element-data el) 'mark #f))
  (define text (and place (writable el)))
  (define r (and text (text-view-position-rect text place)))
  (when r
    (define-values (mine its) (values (element-absolute-bounds el) (element-absolute-bounds text)))
    (fill-rect! g (theme-color (element-theme el) 'accent) (- (+ (rect-x its) (rect-x r)) (rect-x mine) 1) (- (+ (rect-y its) (rect-y r)) (rect-y mine)) 2 (rect-h r))))

;; Files and pictures are all that is taken here: words the text view takes itself.
(define (takes? forms) (or (memq 'files forms) (and (memq 'picture forms) (not (memq 'text forms)))))
(define (drop-place el e)
  (define text (writable el))
  (and text (property el 'view) (memq 'copy (drop-event-actions e)) (takes? (drag-data-forms (drop-event-data e))) (taker-in (property el 'view))
       (let* ([mine (element-absolute-bounds el)] [its (element-absolute-bounds text)]
              [x (- (+ (drop-event-x e) (rect-x mine)) (rect-x its))] [y (- (+ (drop-event-y e) (rect-y mine)) (rect-y its))])
         (and (< -1 x (rect-w its)) (< -1 y (rect-h its)) (text-view-position-at text x y)))))
(define (dropped! el e)
  (define place (drop-place el e))
  (define take (and place (taker-in (property el 'view))))
  (define d (drop-event-data e))
  (cond
    [(not take) (void)]
    [(pair? (drag-data-files d)) (void (take 'files (drag-data-files d) place place))]
    [(memq 'files (drag-data-forms d))
     (define folder (make-temporary-directory "rackmac~a"))
     (request-drag-data d '(files) #:folder folder
                        (lambda (form files)
                          (unless (and form (pair? files) (take 'promised files place place)) (delete-directory/files folder #:must-exist? #f))))]
    [else (request-drag-data d '(picture) (lambda (form picture) (when form (void (take 'picture picture place place)))))]))
