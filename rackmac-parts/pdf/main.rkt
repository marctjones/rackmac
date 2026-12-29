#lang rackmac/part
;; PDF files, to read, and to mark and put notes on (docs/PDF.md). What reads and writes them is the library rackmac/pdf. This part draws the pages (view.rkt).
;;
;; A document's data is (list bytes changes): the file as it was read, and what was done to it since (changes.rkt). Changing it puts another list there.
(require racket/list racket/match racket/string rackmac/documents rackmac/elements rackmac/old-office rackmac/pdf rackmac/shell "changes.rkt" "view.rkt")
(provide start)

(define here (in-kind 'pdf))
(define (start _grants)
  (register! 'kind-words 'pdf (kind-words "PDF" #f #f 0))
  (register! 'document-kind 'pdf
             (make-document-kind 'pdf #:files '("*.pdf") #:doc "A PDF file, to read and to mark." #:keeps-file? #t
                                 #:empty (list #"%PDF-1.7\n" '())
                                 #:present (lambda (_data) "A PDF file.")
                                 #:apply (lambda (new data) (values (list (first data) new) (second data)))
                                 #:decode (lambda (bytes)
                                            (if (regexp-match? #rx#"%PDF-" bytes 0 (min 1024 (bytes-length bytes)))      ; other programs look as far for it
                                                (list (bytes->immutable-bytes bytes) '())
                                                "This is not a PDF file, whatever its name says."))
                                 #:encode (lambda (data _file) (apply write-changed-pdf data))))
  (register! 'change-filter 'pdf-writable (lambda (e value) (and (pair? (offered value)) (edit-change e))) #:scope here #:doc "Refuses changes to a file that cannot be written.")
  (register! 'derived 'pdf-state (derived state-now 0) #:scope here #:doc "What the pages show of the changes, and what saving them does to the file.")
  (register! 'derived 'pdf (derived read! 0) #:scope here #:doc "The pages of the file, or why it cannot be shown.")
  (register! 'derived 'pdf-headings (derived headings 0) #:scope here #:doc "The outline that is in the file.")
  (register! 'document-view 'pdf (lambda (p) (element-view "PDF" (lambda () (pdf-pane p)))) #:scope here #:doc "Shows the pages of the file.")
  ;; a heading's place is its number, from 1
  (register! 'text-outline 'pdf
             (lambda (record) (for/list ([h (in-list (or (hash-ref (document-record-derived record) 'pdf-headings #f) '()))] [n (in-naturals 1)])
                                (outline-entry (pdf-heading-level h) (pdf-heading-title h) n)))
             #:scope here)
  (register! 'outline-place 'pdf
             (lambda (record scroll)
               (match scroll
                 [(list 'place (list page down _)) (heading-at (or (hash-ref (document-record-derived record) 'pdf-headings #f) '()) page down)]
                 [_ #f]))
             #:scope here)
  (register! 'searched-places 'pdf
             (lambda (record look!)
               (define s (hash-ref (document-record-derived record) 'pdf #f))
               (and (shown-pdf? s)
                    (for ([i (in-range (shown-pdf-count s))]) (look! (list 'page i) (string-append "Page " (shown-pdf-page-name s i)) (shown-pdf-text s i)))
                    #t))
             #:scope here #:doc "The words of the pages.")
  (register! 'menu 'pdf-review (menu-title "&Review" 29) #:scope here)
  (add-change! 'pdf-highlight "&Highlight" "Marks the selected words in yellow." highlight! (offers? 'highlight) 10 10 #:key "Mod+Shift+H" #:context 10)
  (add-change! 'pdf-add-note "Add &Note\u2026" "Marks the selected words and puts a note there. Without a selection the note goes where you clicked last." add-note!
               (lambda (ctx) (and ((offers? 'highlight) ctx) ((offers? 'note) ctx))) 10 20 #:key "Mod+Alt+M" #:context 20
               #:arguments (list (make-argument 'words string-type #:prompt "Note")))
  (define at-mark (make-argument 'mark value-type #:from-subject? #t))
  (add-change! 'pdf-change-note "&Change Note\u2026" "Puts other words in the chosen note, or a note at the chosen highlight." change-note! on-mark? 20 10 #:context 30
               #:arguments (list at-mark (make-argument 'words string-type #:prompt "Note" #:default (lambda (ctx) (fourth (mark-in ctx))))))
  (add-change! 'pdf-remove-mark "&Remove Note or Highlight" "Takes the chosen note or highlight off the page, with the replies to it." remove-mark! on-mark? 20 20 #:context 40 #:arguments (list at-mark))
  (add-change! 'pdf-remove-restriction "Remove Restri&ction\u2026" "Opens a copy that can be copied from, printed and changed freely. The document itself stays as it is, and the signatures in the copy no longer hold." remove-restriction! unrestrict? 40 10)
  (add-change! 'pdf-next-mark "Ne&xt Note or Highlight" "Goes to the next note or highlight in the file." (to-mark #f) read-here? 30 10)
  (add-change! 'pdf-previous-mark "&Previous Note or Highlight" "Goes to the note or highlight before." (to-mark #t) read-here? 30 20)
  (add-command! 'pdf-zoom-in "Zoom &In" "Shows the pages larger." (lambda (v) (pdf-view-zoom! v 'in)) 6 10 "Mod+=" "Mod+Plus")
  (add-command! 'pdf-zoom-out "Zoom &Out" "Shows the pages smaller." (lambda (v) (pdf-view-zoom! v 'out)) 6 20 "Mod+-")
  (add-command! 'pdf-actual-size "&Actual Size" "Shows the pages about as large as on paper." (lambda (v) (pdf-view-zoom! v 1)) 6 30 "Mod+0")
  (add-command! 'pdf-fit-width "Fit &Width" "Makes the pages as wide as the window." (lambda (v) (pdf-view-zoom! v 'width)) 6 40)
  (add-command! 'pdf-fit-page "Fit &Page" "Shows a whole page." (lambda (v) (pdf-view-zoom! v 'page)) 6 50)
  (register! 'command 'pdf-go-to-page
             (make-command 'pdf-go-to-page (lambda (ctx page) (with-shown ctx (lambda (v s)
                                                                                (define i (shown-pdf-page-named s page))
                                                                                (if i (pdf-view-go! v i) (tell-person! (format "This file has no page \u201C~a\u201D." page))))))
                           #:title "&Go to Page\u2026" #:help "Shows a page, by the number that the file gives it, such as iv, or counted from the first."
                           #:arguments (list (make-argument 'page string-type #:prompt "Number of the page")))
             #:scope here)
  (register! 'menu-item 'pdf-go-to-page (menu-item 'pdf-go-to-page 'view 7 10) #:scope here)
  (register! 'command 'pdf-read-as-text
             (make-command 'pdf-read-as-text read-as-text! #:applies read-here?
                           #:title "Read as &Text" #:help "Opens the words of all pages in a tab of their own, where the keyboard and a screen reader go through them by letters and lines.")
             #:scope here)
  (register! 'menu-item 'pdf-read-as-text (menu-item 'pdf-read-as-text 'view 9 10) #:scope here)
  (add-command! 'pdf-turn-right "Turn Page &Right" "Turns the page that shows a quarter to the right, to read it. The file does not change." (turn 90) 8 10)
  (add-command! 'pdf-turn-left "Turn Page &Left" "Turns the page that shows a quarter to the left, to read it. The file does not change." (turn -90) 8 20))
(define ((turn by) v) (unless (pdf-view-turn! v by) (tell-person! "The program that reads PDF files here cannot turn pages.")))

;; ---- reading ----------------------------------------------------------------------------------------

;; The headings are asked of what was read of the same bytes: #f until then, and once that is there, or the password was given, they are asked for again.
(define (read! value)
  (define s (read-shown-pdf (first (kind-value-data value))))
  (derive-again! 'pdf-headings)
  (derive-again! 'pdf-state)
  s)
(define (headings value)
  (define s (read-already value))
  (and s (not (shown-pdf-locked? s)) (shown-pdf-outline s)))
(define (state-now value)
  (define s (read-already value))
  (and s (shown-pdf-with s (second (kind-value-data value)))))
(define (read-already value) (shown-pdf-read (first (kind-value-data value))))
;; What can be done to the file: nothing until it is read.
(define (offered value) (let ([s (and (kind-value? value) (read-already value))]) (if s (shown-pdf-changes s) '())))

;; The number of the last heading at or above this place. A point more, since a view scrolls by whole units.
(define (heading-at hs page down)
  (for/fold ([found #f] [its -1] [top 0] #:result found) ([h (in-list hs)] [n (in-naturals 1)])
    (define-values (p t) (values (pdf-heading-page h) (or (pdf-heading-top h) 0)))
    (if (and (or (< p page) (and (= p page) (<= t (add1 down)))) (or (> p its) (and (= p its) (>= t top)))) (values n p t) (values found its top))))

;; ---- commands ---------------------------------------------------------------------------------------

(define views (hash))             ; the view's name -> its element and what it shows; only the window's thread changes it
(define (with-shown ctx do)
  (define view (context-view ctx))
  (call-soon (lambda () (let ([its (hash-ref views view #f)]) (when its (do (car its) (cdr its)))))))
(define (with-view ctx do) (with-shown ctx (lambda (v _s) (do v))))
(define (add-command! name title help do group order . chords)
  (register! 'command name (make-command name (lambda (ctx) (with-view ctx do)) #:title title #:help help) #:scope here)
  (register! 'menu-item name (menu-item name 'view group order) #:scope here)
  (for ([chord (in-list chords)]) (register! 'key-binding (key-chord chord) (invocation-template name '()) #:scope here)))

;; ---- highlights and notes ---------------------------------------------------------------------------

;; The mark that is chosen is known by its data: (list 'pdf-mark page name words).
(define (mark-data? v) (match v [(list 'pdf-mark _ _ _) #t] [_ #f]))
(define (mark-in ctx) (chosen-value-in ctx mark-data?))
(define ((offers? what) ctx) (and (memq what (offered (context-value ctx))) #t))
(define (on-mark? ctx) (and (pair? (offered (context-value ctx))) (mark-in ctx) #t))
(define (unrestrict? ctx) (let ([s (and (read-here? ctx) (read-already (context-value ctx)))]) (and s (shown-pdf-unrestrict? s))))
;; A copy without what its author restricted, in a tab of its own. The document itself keeps it.
(define (remove-restriction! ctx)
  (define made (apply unrestricted-pdf (kind-value-data (context-value ctx))))
  (when (string? made) (error made))
  (define words (string-append "This copy is without the restrictions." (if (second made) " The signatures in it no longer hold. Those in the file itself still do." "")))
  (void (run-named-command 'open-copy ctx (copy-name ctx " without restriction.pdf") (first made) #f (string->immutable-string words))))
;; The words of the pages as a text, since the pages themselves have no place where the keyboard is.
(define (read-as-text! ctx)
  (define s (read-already (context-value ctx)))
  (when (shown-pdf-refuses? s 'copy) (error (refused-words 'copy)))
  (define pages (for/list ([i (in-range (shown-pdf-count s))]) (string-trim (shown-pdf-text s i))))
  (when (andmap (lambda (words) (string=? words "")) pages) (error "This file has no words that can be read. Its pages may be pictures, as those of a scan are."))
  (define all (string-join (for/list ([words (in-list pages)] [i (in-naturals)])
                             (string-append (shown-pdf-page-words s i) "\n\n" (if (string=? words "") "This page has no words that can be read." words) "\n"))
                           "\n"))
  (void (run-named-command 'open-copy ctx (copy-name ctx " as text.txt") (string->bytes/utf-8 all) #t)))
(define (read-here? ctx) (and (kind-value? (context-value ctx)) (read-already (context-value ctx)) #t))
(define (add-change! name title help run applies group order #:arguments [arguments '()] #:key [key #f] #:context [in-context #f])
  (define (run-unless-refused ctx . given)
    (define s (read-already (context-value ctx)))
    (when (and (not (memq name '(pdf-next-mark pdf-previous-mark pdf-remove-restriction))) s (shown-pdf-refuses? s 'annotate)) (error (refused-words 'annotate)))
    (apply run ctx given))
  (register! 'command name (make-command name run-unless-refused #:title title #:help help #:applies applies #:arguments arguments) #:scope here)
  (register! 'menu-item name (menu-item name 'pdf-review group order) #:scope here)
  (when in-context (register! 'menu-item (string->symbol (format "~a-here" name)) (menu-item name 'context 6 in-context) #:scope here))
  (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here)))

;; next: from the changes there are to those there will be.
(define (change! number label next)
  (define now (call-service 'documents 'read number))
  (void (call-service 'documents 'commit-one number (snapshot-version now) (kind-change 'pdf (next (second (kind-value-data (snapshot-value now))))) (hasheq 'label label))))

(define yellow "#ffd54a")
;; One on each page that the selection is on, all with the same words. what: the pages and lines, as the view gives them.
(define (mark-lines! number label what words author)
  (define at (time-now))
  (change! number label
           (lambda (changes)
             (for/fold ([changes changes]) ([its (in-list what)])
               (append changes (list (list 'highlight (new-name changes) (car its) (cdr its) yellow words at author)))))))
(define (highlight! ctx)
  (define-values (number author) (values (context-document ctx) (said-author ctx)))
  (with-view ctx
    (lambda (v)
      (pdf-view-chosen-lines v (lambda (what)
                                 (if (null? what)
                                     (tell-person! "Select the words to highlight first.")
                                     (mark-lines! number "Highlight" what "" author)))))))
(define (add-note! ctx typed)
  (define words (said-in-a-note typed))
  (define-values (number author) (values (context-document ctx) (said-author ctx)))
  (with-view ctx
    (lambda (v)
      (pdf-view-chosen-lines v (lambda (what)
                                 (cond
                                   [(null? what)
                                    (match-define (list page x y) (pdf-view-note-place v))
                                    (change! number "Add Note" (lambda (changes) (append changes (list (list 'note (new-name changes) page x y words (time-now) author)))))]
                                   [else (mark-lines! number "Add Note" what words author)]))))))
(define (said-in-a-note typed)
  (define words (string-trim typed))
  (when (string=? words "") (error "A note needs some words."))
  (string->immutable-string words))
(define (mark-of v) (or (chosen-value-data v mark-data?) (error "Choose a note or a highlight first.")))
(define (change-note! ctx mark typed)
  (define name (third (mark-of mark)))
  (change! (context-document ctx) "Change Note" (lambda (changes) (with-words changes name (string->immutable-string (string-trim typed)) (time-now)))))
(define (remove-mark! ctx mark)
  (define name (third (mark-of mark)))
  (change! (context-document ctx) "Remove" (lambda (changes) (without-mark changes name))))
(define ((to-mark back?) ctx)
  (define changes (second (kind-value-data (context-value ctx))))
  (with-view ctx (lambda (v) (pdf-view-next-mark! v back? changes (lambda (any?)
                                                               (derive-again! 'pdf-state)      ; the document may have changed again meanwhile
                                                               (unless any? (tell-person! "There are no notes or highlights in this file.")))))))

;; What is told of the changes: before they are saved, what that will do.
(define (state-words state)
  (cond
    [(not state) #f]
    [(pdf-state-trouble state)]
    [(eq? (pdf-state-signatures state) 'broken) "This file is signed. When it is saved with your changes, its signature no longer holds."]
    [(pdf-state-old-content? state) "What you removed or replaced can still be read in the saved file with other programs."]
    [else #f]))

;; ---- the pane ---------------------------------------------------------------------------------------

(define (pdf-pane p)
  ;; While the file is asked for again after a change, the pages stay.
  (define last-read #f)
  (define shown (signal-map (lambda (all) (let ([now (and all (hash-ref all 'pdf #f))]) (when now (set! last-read now)) last-read)) (document-pane-derived p)))
  (define state (signal (state-of (signal-peek shown))))
  (define pane
    (signal-view #:grow 1 state
                 (lambda (now)
                   (cond [(not now) (said-instead "Reading the file\u2026")]
                         [(string? now) (said-instead now)]
                         [(eq? (car now) 'locked) (password-pane p (cdr now) (lambda (why) (signal-set! state (or why (state-of (cdr now))))))]
                         [else (pages-pane p (cdr now))]))))
  (while-attached! pane (lambda () (signal-observe! shown (lambda (now) (signal-set! state (state-of now))))))
  pane)
(define (state-of s) (if (shown-pdf? s) (cons (if (shown-pdf-locked? s) 'locked 'open) s) s))
(define (said-instead words) (column #:grow 1 #:padding 24 (text words #:wrap? #t #:live 'polite)))

;; What is typed is kept nowhere but in the program that reads the file. then: given #f once the file is open, or why it cannot be shown.
(define (password-pane p s then)
  (define words (signal ""))
  (define said (signal ""))
  (define busy? (signal #f))
  (define (try! . _)
    (unless (or (signal-peek busy?) (string=? (signal-peek words) ""))
      (signal-set! busy? #t)
      (signal-set! said "")
      (pdf-unlock! s (signal-peek words)
                   (lambda (answer)
                     (signal-set! busy? #f)
                     (case answer
                       [(#f) (signal-set! said "That is not the password. Try again.") (text-field-select-all! field)]
                       [(#t) (signal-set! words "") (derive-again! 'pdf-headings) (derive-again! 'pdf-state) (then #f)]
                       [else (then answer)])))))
  (define field (text-field words #:name "Password" #:obscured? #t #:width 260 #:on-edit (lambda (w) (signal-set! words w)) #:on-enter try!))
  ((document-pane-attach! p) field)
  (column #:grow 1 #:padding 24 #:gap 12
          (text "This file is protected with a password." #:wrap? #t)
          (wrap-row #:gap 6 field (button "Open" #:enabled? (computed (lambda () (not (or (signal-ref busy?) (string=? (signal-ref words) ""))))) #:action try!))
          (text said #:wrap? #t #:live 'polite)))

;; Only an address of the web or of mail: a file from somebody else says nothing of the person's own files.
;; Many files leave out the https:// before www, and other readers follow such a link.
(define (follow-link! p words said)
  (define address (if (and said (regexp-match? #rx"^(?i:www[.])" said)) (string-append "https://" said) said))
  (if (and address (regexp-match? #px"^(?i:https?://|mailto:)" address))
      ((document-pane-follow-link! p) address words)
      (tell-person! "This link asks for something that Rackmac does not do for a PDF file.")))

;; The person is told, and nothing is refused (docs/PDF.md, section 3).
(define (asked-words asks-not follows?)
  (define what (map act-words asks-not))
  (and (pair? what)
       (format "The author of this file asks readers not to ~a. ~a"
               (if (null? (cdr what)) (car what) (string-append (string-join (reverse (cdr (reverse what))) ", ") " or " (last what)))
               (if follows? "Rackmac follows that, as you chose in Settings." "Rackmac leaves that to you."))))
(define (act-words a) (case a [(copy) "copy from it"] [(print) "print it"] [(annotate) "put notes on it"] [(fill) "fill it in"] [(arrange) "rearrange its pages"]))
(define (refused-words what) (format "The author of this file asks readers not to ~a, and Rackmac follows that, as you chose in Settings." (act-words what)))
;; Of a protected file that cannot be changed, so that nobody takes the gray commands for the author's wish.
(define fixed-words "Rackmac cannot change this protected file yet.")

(define (pages-pane p s)
  (define at (signal 0))
  (define zoom (signal 1))
  (define hover (signal #f))
  (define mark (signal #f))          ; the one that is chosen: (list page pdf-mark the-one-it-answers-or-#f how-many-replies), or #f
  (define changes? (pair? (shown-pdf-changes s)))
  (define count (shown-pdf-count s))
  (define name (document-pane-view p))
  (define view (pdf-view s #:left ((document-pane-place-left p)) #:keep! (document-pane-keep-place! p) #:leaving! (document-pane-leaving! p)
                         #:follow-link! (lambda (words address) (follow-link! p words address))
                         #:on-page (lambda (i) (signal-set! at i)) #:on-zoom (lambda (z) (signal-set! zoom z)) #:on-hover (lambda (a) (signal-set! hover a))
                         #:on-refused (lambda (what) (tell-person! (refused-words what)))
                         #:on-mark (lambda (its) (signal-set! mark (and its (list (car its) (cdr its) (pdf-view-answered view (car its) (cdr its)) (pdf-view-replies view (car its) (cdr its))))) ((document-pane-chosen! p) (chosen-of (signal-peek mark))))
                         #:on-mark-key (lambda (what) (when changes? ((document-pane-run! p) (if (eq? what 'remove) 'pdf-remove-mark 'pdf-change-note))))))
  (define news (signal-map (lambda (all) (and all (hash-ref all 'pdf-state #f))) (document-pane-derived p)))
  (define told (signal-map (lambda (now) (or (state-words now) "")) news))
  ((document-pane-attach! p) view)
  (define (by n) (lambda () (pdf-view-go! view (+ (signal-peek at) n))))
  (define find (make-finder view))
  (define (asked-now follows?)
    (let ([its (asked-words (shown-pdf-asks-not s) follows?)] [fixed (and (not changes?) (or (shown-pdf-password? s) (pair? (shown-pdf-asks-not s))) fixed-words)])
      (if (and its fixed) (string-append its " " fixed) (or its fixed))))
  (define asked (signal-map (lambda (follows?) (or (asked-now follows?) "")) follows-authors))
  (define asked? (signal (and (asked-now #f) #t)))
  (define pane
    (column #:grow 1 #:align 'stretch
            (finder-bar find)
            (row #:visible? asked? #:padding 6 #:gap 6
                 (text asked #:wrap? #t #:grow 1 #:live 'polite)
                 (icon-button 'dismiss #:name "Close Note" #:action (lambda () (signal-set! asked? #f) (focus! view))))
            (row #:visible? (signal-map (lambda (w) (not (string=? w ""))) told) #:padding 6
                 (text told #:wrap? #t #:grow 1 #:live 'polite))
            (row #:visible? (signal-map pair? mark) #:padding 6 #:gap 6
                 (text (signal-map mark-words mark) #:wrap? #t #:grow 1 #:live 'polite)
                 (text (signal-map (lambda (its) (if (and its changes?) (replies-words (fourth its)) "")) mark) #:foreground 'text-2 #:live 'polite)
                 (button "Change Note\u2026" #:visible? changes? #:action (lambda () ((document-pane-run! p) 'pdf-change-note)))
                 (button "Remove" #:visible? changes? #:action (lambda () ((document-pane-run! p) 'pdf-remove-mark) (focus! view))))
            (wrap-row #:padding 6 #:gap 6
                      (button "Previous Page" #:enabled? (signal-map positive? at) #:action (by -1))
                      (button "Next Page" #:enabled? (signal-map (lambda (i) (< (add1 i) count)) at) #:action (by 1))
                      (text (signal-map (lambda (i) (shown-pdf-page-words s i)) at) #:live 'polite)
                      (icon-button 'zoom-out #:name "Zoom Out" #:action (lambda () (pdf-view-zoom! view 'out)))
                      (text (signal-map (lambda (z) (format "~a%" (inexact->exact (round (* 100 z))))) zoom) #:width 48 #:align 'center)
                      (icon-button 'zoom-in #:name "Zoom In" #:action (lambda () (pdf-view-zoom! view 'in)))
                      (button "Fit Width" #:action (lambda () (pdf-view-zoom! view 'width)))
                      (button "Fit Page" #:action (lambda () (pdf-view-zoom! view 'page)))
                      ;; where the link goes that is under the pointer, or that Tab went to
                      (text (signal-map (lambda (a) (or a "")) hover) #:foreground 'text-2 #:live 'polite))
            view))
  (while-attached! pane (lambda ()
                          (pdf-view-changed! view)
                          (signal-observe! news (lambda (_) (pdf-view-changed! view)))))
  (while-attached! pane
    (lambda ()
      (set! views (hash-set views name (cons view s)))
      ((document-pane-commands! p)
       (hasheq 'find-in-text (finder-show! find) 'find-next (finder-next! find) 'find-previous (finder-previous! find)))
      ;; a page of the search in the open tabs, a place that was kept, or the number of a heading
      ((document-pane-goes! p)
       (lambda (place)
         (match place
           [(list 'page i) (pdf-view-go! view i)]
           [(list page down _) (pdf-view-go! view page down)]
           [_
            (define all (or (hash-ref (signal-peek (document-pane-derived p)) 'pdf-headings #f) '()))
            (when (<= 1 place (length all))
              (define h (list-ref all (sub1 place)))
              (pdf-view-go! view (pdf-heading-page h) (shown-pdf-down s (pdf-heading-page h) (pdf-heading-top h))))])
         (focus! view)))
      (lambda () (when (eq? (car (hash-ref views name '(#f))) view) (set! views (hash-remove views name))))))
  pane)

;; A mark in words, for the line above the pages; and as what is chosen in the document.
(define (mark-words its)
  (cond
    [(not its) ""]
    [else
     (match-define (list _ m to _) its)
     (define-values (author words) (values (pdf-mark-author m) (pdf-mark-text m)))
     (string-append (if to "Reply" (case (pdf-mark-kind m) [(highlight) "Highlight"] [(note) "Note"] [(underline) "Underlined"] [(strike) "Struck through"] [else "Mark"]))
                    (if (string=? author "") "" (string-append " by " author))
                    (if (and to (not (string=? (pdf-mark-text to) ""))) (format " to \u201C~a\u201D" (shortened (pdf-mark-text to))) "")
                    (if (string=? words "") "" (string-append ": " words)))]))
(define (replies-words n) (case n [(0) ""] [(1) "Remove takes its reply too."] [else (format "Remove takes its ~a replies too." n)]))
(define (shortened words) (if (> (string-length words) 60) (string-append (substring words 0 60) "\u2026") words))
(define (chosen-of its) (and its (let ([m (second its)]) (chosen-value (mark-words its) (pdf-mark-text m) (list 'pdf-mark (car its) (pdf-mark-name m) (pdf-mark-text m))))))

;; ---- Find -------------------------------------------------------------------------------------------

(struct finder (bar show! next! previous!))
(define (make-finder view)
  (define open? (signal #f))
  (define words (signal ""))
  (define case? (signal #f))
  (define said (signal ""))
  (define any? (signal-map (lambda (w) (not (string=? w ""))) words))
  (define (look!)
    (pdf-view-find! view (if (signal-peek open?) (signal-peek words) "") (signal-peek case?)
                    (lambda (which n done?)
                      (signal-set! said (cond [(not (signal-peek any?)) ""]
                                              [which (format (if done? "~a of ~a" "~a of ~a so far") which n)]
                                              [done? "No match"]
                                              [else "Searching\u2026"])))))
  (define ((go! back?)) (if (and (signal-peek open?) (signal-peek any?)) (pdf-view-find-next! view back?) (show!)))
  (define field (text-field words #:name "Find" #:placeholder "Find" #:width 200 #:on-edit (lambda (w) (signal-set! words w) (look!)) #:on-enter (lambda (_) ((go! #f)))))
  (define (show!)
    (unless (signal-peek open?) (signal-set! open? #t) (look!))
    (focus! field)
    (text-field-select-all! field))
  (define (hide!)
    (signal-set! open? #f)
    (look!)
    (focus! view))
  (finder (column #:visible? open? #:padding 6 #:align 'stretch #:keys (hash 'escape hide!)
                  (wrap-row #:gap 6
                            field
                            (button "Previous" #:enabled? any? #:action (go! #t))
                            (button "Next" #:enabled? any? #:action (go! #f))
                            (checkbox "Match case" #:checked? case? #:on-change (lambda (on?) (signal-set! case? on?) (look!)))
                            (text said #:live 'polite)
                            (icon-button 'dismiss #:name "Close Find" #:action hide!)))
          show! (go! #f) (go! #t)))
