#lang racket/base
;; The Track Changes toggle on a Word document (docs/RICH-DOCUMENTS-DESIGN.md §3.3 and §8, rd-track, #497),
;; run as the person runs it: the command by name, its key, the menu item, the toolbar button and the status
;; bar's indicator in the real, hidden main window, then edits through the tab with the toggle on and off:
;; on, each is a revision by the `author-name` with a date; off, a plain edit that leaves existing revisions
;; alone. The core's rules, one test each, are in rackmac-docx/tests/track-test.rkt.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/ext/docling/lang-docling.rkt"))   ; docling-mode, checked below
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class racket/list racket/string racket/file
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/settings.rkt"
         "../rackmac/command.rkt" "../rackmac/keymap.rkt" "../rackmac/toolbar.rkt" "../rackmac/status.rkt"
         "../rackmac/ext/word/docx-document.rkt" "../rackmac/ext/word/docx-view.rkt" "../rackmac/ext/word/lang-docx.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/ext/word/docx-review.rkt" "../rackmac/ext/word/docx-format.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx docx-body all-paragraphs para-id [document-text docx-text] projection-suggestions)
         (only-in "../rackmac-docx/xml.rkt" x->string) (only-in "../rackmac-docx/model.rkt" block->x)
         "../rackmac-docx/tests/build.rkt")

(setting-set! 'author-name "Pat Lee")
(define f (open-test-window!))
(define (pump [n 8]) (for ([i n]) (pump-for! 0.01)))
(define dir (make-temporary-file "rackmac-docxtrack~a" 'directory))
(define (para id text)
  (format "<w:p w14:paraId=\"~a\"><w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" id text))
(define (open-sample)
  (define p (build-path dir (format "sample~a.docx" (current-milliseconds))))
  (call-with-output-file p #:exists 'truncate
    (lambda (o) (write-bytes (docx-bytes (string-append (para "00000001" "The Company shall pay the fee within thirty days.")
                                                        (para "00000002" "Notice must be given in writing.")))
                             o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  b)

(define (doc) (current-document))
(define (doc-text) (send (doc) document-text))
(define (select! a [b a]) (send (doc) set-position a b) (pump 2))
(define (xml-of id) (x->string (block->x (for/first ([p (in-list (all-paragraphs (docx-body (send (doc) get-model))))] #:when (equal? (para-id p) id)) p))))
(define (contains? s sub) (and (regexp-match? (regexp-quote sub) s) #t))
(define (run! name) (run-command name) (pump 3))
(define (key-command b str) (let-values ([(kind name) (lookup-key (send b get-keymaps) (list (parse-key str)))]) name))
(define (reread) (open-docx (send (doc) file-bytes)))
(define (saved-xml id)
  (x->string (block->x (for/first ([p (in-list (all-paragraphs (docx-body (reread))))] #:when (equal? (para-id p) id)) p))))
(define (segment) (for/first ([s (in-list (status-segments))] #:when (eq? (status-segment-name s) 'track-changes)) s))
(define (indicator) ((status-segment-thunk (segment))))
(define (checked?) (command-checked? (find-command 'docx-track-changes)))
(define (enabled?) (command-enabled? (find-command 'docx-track-changes)))
(define (type! at s) (send (doc) replace-text! at 0 s (cons at at)))
(define (at-of s) (car (car (regexp-match-positions (regexp-quote s) (doc-text)))))

(test-case "the toggle: off to begin with, on and off by the command, the key and the indicator"
  (define b (open-sample))
  (check-true (enabled?))
  (check-false (checked?) "a document starts with Track Changes off")
  (check-false (indicator))
  (check-equal? (key-command b "Mod-Shift-e") 'docx-track-changes)
  (run! 'docx-track-changes)
  (check-true (checked?))
  (check-true (send (doc) track-changes?))
  (check-equal? (indicator) "Track Changes")
  (check-not-false (status-segment-command (segment)) "a click turns it off")
  (run! 'docx-track-changes)
  (check-false (checked?))
  (check-false (indicator))
  (check-false (send b is-modified?) "the mode is not an edit of the document"))

(test-case "the mode belongs to the document: another tab is not recording, and a note has no indicator"
  (define a (open-sample))
  (run! 'docx-track-changes)
  (define b (open-sample))
  (check-false (checked?) "the second document is off")
  (check-false (indicator))
  (set-current-buffer! a)
  (pump)
  (check-true (checked?))
  (check-equal? (indicator) "Track Changes")
  (define note (new-buffer! "n.md" #:mode 'markdown-mode))
  (set-current-buffer! note)
  (check-false (enabled?) "not a Word document")
  (check-false (indicator)))

(test-case "off, an edit is plain; on, typing and deleting are revisions by the author with a date"
  (open-sample)
  (type! 4 "big ")
  (check-false (contains? (xml-of "00000001") "<w:ins") "no revision with Track Changes off")
  (check-true (contains? (doc-text) "The big Company"))
  (run! 'docx-track-changes)
  (type! (at-of "fee") "late ")
  (define x (xml-of "00000001"))
  (check-true (contains? x "<w:ins "))
  (check-true (contains? x "w:author=\"Pat Lee\""))
  (check-true (regexp-match? #px"w:date=\"\\d{4}-\\d\\d-\\d\\dT" x) "dated")
  (define n (string-length (doc-text)))
  (define a (at-of "thirty"))
  (send (doc) replace-text! a 6 "" (cons (+ a 6) (+ a 6)))
  (check-equal? (string-length (doc-text)) n "deleted text stays, struck through")
  (check-true (contains? (xml-of "00000001") "<w:del "))
  (check-true (contains? (xml-of "00000001") "<w:delText"))
  ;; turned off again: a plain edit, the revisions already there are left alone
  (run! 'docx-track-changes)
  (type! (at-of "Notice") "Written ")
  (check-false (contains? (xml-of "00000002") "<w:ins"))
  (check-true (contains? (xml-of "00000001") "<w:ins "))
  (check-true (contains? (xml-of "00000001") "<w:del ")))

(test-case "typing over a selection, and Return, are recorded; the file says so, and Reject All restores the original text"
  (open-sample)
  (define original (docx-text (reread) #:view 'accepted))
  (run! 'docx-track-changes)
  (define a (at-of "Company"))
  (send (doc) replace-text! a 7 "Client" (cons (+ a 7) (+ a 7)))
  (type! (at-of "Notice") "\n")
  (define saved (saved-xml "00000001"))
  (check-true (contains? saved "<w:ins ") "saved: an insertion")
  (check-true (contains? saved "<w:del ") "saved: a deletion")
  (check-true (contains? saved "w:author=\"Pat Lee\""))
  (check-true (for/or ([p (in-list (all-paragraphs (docx-body (reread))))]) (contains? (x->string (block->x p)) "<w:rPr><w:ins"))
              "the new paragraph mark is recorded (§3.3 rule 5)")
  (define after (docx-text (reread) #:view 'accepted))
  (check-true (contains? after "Client"))
  (check-false (contains? after "Company"))
  (run! 'docx-reject-all)
  (check-equal? (docx-text (reread) #:view 'accepted) original "Reject All gives the text back as it was")
  (check-equal? (length (projection-suggestions (send (doc) get-projection))) 0))

(test-case "Accept All with Track Changes on resolves without recording; formatting is recorded"
  (open-sample)
  (run! 'docx-track-changes)
  (type! 4 "big ")
  (select! 4 7)
  (run! 'toggle-bold)
  (check-true (contains? (xml-of "00000001") "<w:rPrChange"))
  (run! 'docx-accept-all)
  (check-false (contains? (xml-of "00000001") "Change"))
  (check-false (contains? (xml-of "00000001") "<w:ins "))
  (check-true (send (doc) track-changes?) "still recording"))

(test-case "Undo undoes a tracked edit; the toggle itself is not an undo step"
  (define b (open-sample))
  (define original (send (doc) file-bytes))
  (run! 'docx-track-changes)
  (type! 4 "big ")
  (run! 'docx-track-changes)
  (run! 'undo)
  (check-equal? (send (doc) file-bytes) original)
  (check-false (send (doc) track-changes?) "undo leaves the mode as the person set it"))

(test-case "dimmed where nothing can be edited: typing refused, or a read-only tab"
  (define b (open-sample))
  (check-true (enabled?))
  (send (doc) set-typing-refusal! "Typing is not available.")
  (check-false (enabled?))
  (run-command 'docx-track-changes)
  (check-false (send (doc) track-changes?) "run anyway: nothing happens")
  (send (doc) set-typing-refusal! #f)
  (send b set-read-only! "Read-only: locked.")
  (check-false (enabled?))
  (send b set-read-only! #f)
  (check-true (enabled?)))

(define (track-menu)
  (define edit (for/first ([m (send (send f get-menu-bar) get-items)] #:when (equal? (send m get-label) "Edit")) m))
  (send edit on-demand)
  (for/first ([i (send edit get-items)] #:when (and (is-a? i menu%) (equal? (send i get-label) "Track Changes"))) i))

(test-case "Edit > Track Changes: a checked first item, in step with the state"
  (open-sample)
  (define sub (track-menu))
  (send sub on-demand)
  (define first-item (car (send sub get-items)))
  (check-true (is-a? first-item checkable-menu-item%))
  (check-equal? (regexp-replace #px"(\t.*|  .*)$" (send first-item get-label) "") "Track Changes")
  (check-false (send first-item is-checked?))
  (check-true (send first-item is-enabled?))
  (send first-item command (new control-event% [event-type 'menu]))
  (pump 3)
  (check-true (send (doc) track-changes?) "the menu item runs the command")
  (send sub on-demand)
  (check-true (send (car (send sub get-items)) is-checked?)))

(test-case "the toolbar: first in the Track Changes group on a .docx, an editing button, on no other kind"
  (define group
    (for/first ([g (in-list (toolbar-items-for 'docx-mode))]
                #:when (memq 'docx-next-change (map toolbar-item-command g)))
      g))
  (check-equal? (toolbar-item-command (car group)) 'docx-track-changes)
  (check-true (toolbar-item-edits? (car group)) "gone from a read-only tab with the other editing buttons")
  (for ([m '(docling-mode markdown-mode text-mode)])   ; real Languages: an unregistered name would pass for the wrong reason
    (check-not-false (find-mode m) (format "~a is registered" m))
    (check-false (memq 'docx-track-changes (map toolbar-item-command (append* (toolbar-items-for m)))))))

(delete-directory/files dir #:must-exist? #f)
