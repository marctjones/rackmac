#lang rackmac/part
;; PDF files, to read (docs/PDF.md). A document's data is the file's bytes. What reads them is the library rackmac/pdf. This part draws the pages (view.rkt).
(require racket/match racket/string rackmac/documents rackmac/elements rackmac/pdf rackmac/shell "view.rkt")
(provide start)

(define here (in-kind 'pdf))
(define (start _grants)
  (register! 'kind-words 'pdf (kind-words "PDF" #f #f 0))
  (register! 'document-kind 'pdf
             (make-document-kind 'pdf #:files '("*.pdf") #:doc "A PDF file, to read." #:read-only? #t #:keeps-file? #t
                                 #:empty #"%PDF-1.7\n"
                                 #:present (lambda (_bytes) "A PDF file, to read.")
                                 #:apply (lambda (after before) (values after before))
                                 #:decode (lambda (bytes)
                                            (if (regexp-match? #rx#"%PDF-" bytes 0 (min 1024 (bytes-length bytes)))      ; other programs look as far for it
                                                (bytes->immutable-bytes bytes)
                                                "This is not a PDF file, whatever its name says."))
                                 #:encode (lambda (bytes _file) bytes)))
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
  (add-command! 'pdf-turn-right "Turn Page &Right" "Turns the page that shows a quarter to the right, to read it. The file does not change." (turn 90) 8 10)
  (add-command! 'pdf-turn-left "Turn Page &Left" "Turns the page that shows a quarter to the left, to read it. The file does not change." (turn -90) 8 20))
(define ((turn by) v) (unless (pdf-view-turn! v by) (tell-person! "The program that reads PDF files here cannot turn pages.")))

;; ---- reading ----------------------------------------------------------------------------------------

;; The headings are asked of what was read of the same bytes: #f until then, and once that is there, or the password was given, they are asked for again.
(define (read! value)
  (define s (read-shown-pdf (kind-value-data value)))
  (derive-again! 'pdf-headings)
  s)
(define (headings value)
  (define s (shown-pdf-read (kind-value-data value)))
  (and s (not (shown-pdf-locked? s)) (shown-pdf-outline s)))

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

;; ---- the pane ---------------------------------------------------------------------------------------

(define (pdf-pane p)
  (define shown (signal-map (lambda (all) (and all (hash-ref all 'pdf #f))) (document-pane-derived p)))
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
                       [(#t) (signal-set! words "") (derive-again! 'pdf-headings) (then #f)]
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
(define (asked-words asks-not)
  (define what (string-join (for/list ([a (in-list asks-not)]) (case a [(copy) "copy from it"] [(print) "print it"])) " or "))
  (and (pair? asks-not) (format "The author of this file asks readers not to ~a. Rackmac leaves that to you." what)))

(define (pages-pane p s)
  (define at (signal 0))
  (define zoom (signal 1))
  (define hover (signal #f))
  (define count (shown-pdf-count s))
  (define name (document-pane-view p))
  (define view (pdf-view s #:left ((document-pane-place-left p)) #:keep! (document-pane-keep-place! p) #:leaving! (document-pane-leaving! p)
                         #:follow-link! (lambda (words address) (follow-link! p words address))
                         #:on-page (lambda (i) (signal-set! at i)) #:on-zoom (lambda (z) (signal-set! zoom z)) #:on-hover (lambda (a) (signal-set! hover a))))
  ((document-pane-attach! p) view)
  (define (by n) (lambda () (pdf-view-go! view (+ (signal-peek at) n))))
  (define find (make-finder view))
  (define asked (asked-words (shown-pdf-asks-not s)))
  (define asked? (signal (and asked #t)))
  (define pane
    (column #:grow 1 #:align 'stretch
            (finder-bar find)
            (row #:visible? asked? #:padding 6 #:gap 6
                 (text (or asked "") #:wrap? #t #:grow 1 #:live 'polite)
                 (icon-button 'dismiss #:name "Close Note" #:action (lambda () (signal-set! asked? #f) (focus! view))))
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
