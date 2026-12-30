#lang racket/base
;; A document in a pane. A part may show the documents of its kind in a way of its own, such as a table:
;;
;;   (register! 'document-view 'csv (lambda (p) (element-view "Table" (lambda () ...))) #:scope (in-kind 'csv))
;;
;; p is a document-pane (entries.rkt). Every other document that is a text goes to the text editor (text-pane.rkt). One that is a text and has
;; such a view too can be shown either way: the command show-as-text turns the mode of that name on in a view, and show-as-table off. A web page
;; is a text already, and not the one in its file: for such a kind (text-source in files.rkt) the file is read again, as what is written in it.
(require racket/contract/base (only-in racket/list first second) racket/match (only-in racket/string string-join) racket/treelist
         (only-in "../rally/rally/main.rkt" call-after call-soon column computed element? focus! set-property! signal-map signal-peek signal-ref signal-set! signal-view signal-view-child split-pane text)
         (only-in "../rally/rally/draw.rkt" rect-w) (only-in "../rally/rally/editor.rkt" sel-range-head selection-main selection-single) (only-in "../rally/rally/element.rkt" define-element element-bounds element-children element-root-of intrinsic-size layout-child! place-child! properties property
                  root-focused)
         "../rackmac-elements/main.rkt" (only-in "../rackmac-elements/handed.rkt" handed)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" call-view permit-part!)
         (only-in "../rackmac-kernel/part/text.rkt" [document? text?])
         "entries.rkt" "files.rkt" "jumps.rkt" (only-in "links.rkt" follow-target!) "menus.rkt" (only-in "outline.rkt" go-to-headings-with!) "registry-changes.rkt" "text-pane.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" element-after-layout! while-attached!))
(provide
 (contract-out
  ;; attach: is given the element that has the keyboard, whenever the view has one. make-text: gives the pane of the text editor.
  [document-view-pane (-> view-id? #:attach (-> element? any) #:text (-> element?) element?)]
  ;; Whether the view shows its document in a way of a part's.
  [shows-own-view? (-> workspace? view-id? boolean?)]
  ;; What finds the words of what a view shows in a way of its own, for a search: an entry of searched-places. #f for a view without one.
  [searched-in (-> workspace? view-id? (or/c #f procedure?))]
  ;; All that the document says, for one who reads it as text, such as the assistant. #f while its file is still being read, or when its kind says nothing.
  [words-of-view (-> workspace? view-id? (or/c #f string?))]
  ;; Goes to a place that the entry named, now or once the view has read its file. The view is the one in front.
  [show-place! (-> view-id? any/c void?)]
  ;; The focus went to this view, or with #f to something that is no document. What the view chose and does itself then holds for the menus.
  [document-focused! (-> (or/c #f view-id?) void?)]))

(define-registry-kind document-view
  #:key symbol? #:value (-> document-pane? element-view?) #:access '(documents read)
  #:doc "Shows the documents of a kind in a way of its own, in place of the text editor.")

;; Beside a text, such as the slides that a note makes (rackmac-parts/slides). The text stays as it is, with its keys and its commands.
(define-registry-kind text-beside
  #:key symbol? #:value beside-view? #:access '(documents read)
  #:doc "Shows something beside the text of a document, such as the slides it makes.")

;; Its procedure is given a document's record and look!, and calls (look! place name text) for each thing with words, such as a cell. place: what the view of that
;; kind takes to go there (document-pane-goes!). name: where it is, for the person. It gives #f when the file has not been read yet. It runs away from the window's thread.
(define-registry-kind searched-places
  #:key symbol? #:value (-> document-record? procedure? any/c) #:access '(documents read)
  #:doc "Gives the words of the documents of a kind that has a view of its own, for Search Open Tabs.")

(define-registry-kind words-to-read
  #:key symbol? #:value (-> document-record? (or/c #f string?)) #:access '(documents read)
  #:doc "Gives all that a document of a kind with a view of its own says, for the assistant. Without one it reads what searched-places gives.")

;; ---- which way --------------------------------------------------------------------------------------

(define (offered-view chain) (let ([all (resolve-every 'document-view chain)]) (and (pair? all) (car all))))
(define (as-text? w view)
  (define v (view-of w view))
  (and v (memq 'as-text (view-state-modes v)) (text? (document-record-value (view-record w view)))))
(define (own-view w view) (and (view-of w view) (not (as-text? w view)) (offered-view (chain-at w view))))
(define (shows-own-view? w view) (and (own-view w view) #t))
(define (searched-in w view)
  (define all (if (shows-own-view? w view) (resolve-every 'searched-places (chain-at w view)) '()))
  (and (pair? all) (entry-value (car all))))

(define (words-of-view w view)
  (define record (view-record w view))
  (define all (resolve-every 'words-to-read (chain-at w view)))
  (cond
    [(pair? all) ((entry-value (car all)) record)]
    [(searched-in w view)
     => (lambda (look-through)
          (define lines '())
          (and (look-through record (lambda (_place name text) (set! lines (cons (string-append name ": " text) lines)))) (string-join (reverse lines) "\n")))]
    [else #f]))

(void (register! 'mode 'as-text (mode-spec 'as-text "As Text" "Shows the text of a file that is shown as a table or a page otherwise." '())))
(define ((applies-when own?) ctx)
  (define view (context-view ctx))
  (define w (context-workspace ctx))
  (and view (context-record ctx) (text? (context-value ctx)) (offered-view (chain-at w view)) (eq? own? (shows-own-view? w view))))
(define-command (show-as-text)
  #:title "Show as &Text" #:help "Shows the text of the file, which can be edited."
  #:applies (lambda (ctx) (or ((applies-when #t) ctx) (shows? ctx 'page)))
  (if (shows? ctx 'page) (show-other! (context-view ctx) #t) (arrange! (mode-change (context-view ctx) 'as-text #t))))
(define-command (show-as-table)
  #:title "Show as Ta&ble" #:help "Shows the file as a table again."
  #:applies (applies-when #f)
  (arrange! (mode-change (context-view ctx) 'as-text #f)))
(define (shows? ctx what) (and (context-view ctx) (eq? what (source-or-page (context-workspace ctx) (context-view ctx)))))
(define-command (show-as-page)
  #:title "Show as Pa&ge" #:help "Shows the file as a page again, as it was saved."
  #:applies (lambda (ctx) (shows? ctx 'source))
  (when (document-modified? (context-record ctx)) (raise-user-error "Save your changes first. The page shows what is in the file."))
  (show-other! (context-view ctx) #f))
;; On the window's thread, for the file is read there.
(define (show-other! view source?)
  (call-soon (lambda ()
               (change-workspace! (mode-change view 'as-text source?))
               (unless (read-again! view) (change-workspace! (mode-change view 'as-text (not source?)))))))
(void (register! 'menu-item 'show-as-page (menu-item 'show-as-page 'view 10 31)))
(void (register! 'menu-item 'show-as-text (menu-item 'show-as-text 'view 10 20))
      (register! 'menu-item 'show-as-table (menu-item 'show-as-table 'view 10 30)))

;; ---- beside a text ----------------------------------------------------------------------------------

;; The nearest entry that has something to show. The text's pane is made anew when that begins or ends, which loses nothing (text-pane.rkt).
(define (text-with-beside view attach make-text)
  (define offered
    (following (lambda (chain) (let ([all (resolve-every 'text-beside chain)]) (and (pair? all) (car all)))) (lambda (w) (and (view-of w view) view))))
  (define shows
    (computed (lambda ()
                (define e (signal-ref offered))
                (define w (signal-ref workspace-signal))
                (define-values (v record) (values (view-of w view) (view-record w view)))
                (and e v record (text? (document-record-value record))
                     (not (memq (beside-view-off (entry-value e)) (view-state-modes v)))
                     (hash-ref (document-record-derived record) (beside-view-when (entry-value e)) #f)
                     (list e (and (memq (beside-view-alone (entry-value e)) (view-state-modes v)) #t))))
              #:equal? (lambda (a b) (or (eq? a b) (and (pair? a) (pair? b) (eq? (first a) (first b)) (eq? (second a) (second b)))))))
  (define here
    (signal-view #:grow 1 shows
                 (lambda (now)
                   (keep-focus! here)
                   (forget! view)
                   (define its (and now (made-beside (first now) (second now) view attach)))
                   (cond [(not its) (make-text)] [(second now) its] [else (half-each (make-text) its)]))))
  (signal-view-child here)
  here)
(define (made-beside e alone? view attach)
  (with-handlers ([exn:fail? (lambda (x) (log-warning "rackmac: ~a: ~a" (entry-key e) (exn-message x)) #f)])
    ;; what is chosen stays the text's
    (define p (struct-copy document-pane (pane-of view attach (entry-owner e)) [chosen! void] [goes! void] [keep-place! void]))
    (define caret
      (signal-map (lambda (w) (let ([v (view-of w view)]) (if (and v (view-state-selection v)) (sel-range-head (selection-main (view-state-selection v))) 0))) workspace-signal))
    (define (go! position [to position]) (when (view-of (signal-peek workspace-signal) view) (update-view! view #:selection (selection-single position to))))
    (define made (call-view (element-view-build ((beside-view-make (entry-value e)) p caret (handed go!) alone?))))
    (and (element? made) made)))
;; What part of the width the text has; the person's, for the next one too.
(define text-part 1/2)
(define (half-each text its)
  (define both
    (split-pane #:grow 1 #:min 200 #:position 480
                #:on-change (lambda (at) (define w (rect-w (element-bounds both))) (when (positive? w) (set! text-part (/ at w))))
                text (column #:grow 1 #:align 'stretch its)))
  (while-attached! both
    (lambda ()
      (element-after-layout! both (lambda () (define w (rect-w (element-bounds both))) (when (positive? w) (set-property! both 'position (max 200 (* text-part w))))))
      void))
  both)

;; ---- the pane ---------------------------------------------------------------------------------------

(define (document-view-pane view #:attach attach #:text make-text)
  ;; A view that has closed is out of the workspace before its element is out of the window: nothing is made anew for it.
  (define last-shown #f)
  (define shows
    (following (lambda (chain)
                 (define w (signal-peek workspace-signal))
                 (when (view-of w view) (set! last-shown (own-view w view)))
                 last-shown)
               (lambda (w) (and (view-of w view) view))))
  (define here
    (signal-view #:grow 1 shows
                 (lambda (e)
                   (keep-focus! here)
                   (forget! view)
                   (if e (made-by e view attach) (text-with-beside view attach make-text)))))
  (signal-view-child here)   ; made now, so that the focus can go there before the first layout
  here)

;; What a part's view is in. It has the keyboard while nothing in the view can take it, as when a file is still being read: the dock would give it to
;; the tab instead, and what comes later could not know that it was meant for the document.
(define-element document-ground
  #:properties (properties [waits? void #:contract procedure?])
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define inside (car (element-children el)))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             its)
  ;; It keeps the keyboard until keep-keyboard! hands it on: let go earlier, it went to the first button of the view.
  #:focusable? (lambda (el) (and (or ((property el 'waits?)) (let ([root (element-root-of el)]) (and root (eq? (root-focused root) el)))) #t))
  #:role 'group)

(define (made-by e view attach)
  (define ground #f)
  (define takers (make-weak-hasheq))      ; the elements that take the keyboard; one is in the window only while it shows
  (define (attach! element)
    (hash-set! takers element #t)
    (attach element)
    (keep-keyboard! view element (lambda () ground)))
  (define made
    (with-handlers ([exn:fail? (lambda (x) (log-warning "rackmac: ~a: ~a" (entry-key e) (exn-message x)) #f)])
      (call-view (element-view-build ((entry-value e) (pane-of view attach! (entry-owner e)))))))
  (cond [(element? made)
         (while-attached! made (lambda () (lambda () (forget! view))))
         (set! ground (document-ground #:grow 1 #:name (file-name view) #:waits? (lambda () (not (for/or ([e (in-hash-keys takers)]) (element-root-of e)))) made))
         ground]
        [else (text "The document could not be shown. It is still open, and its file is as it was." #:wrap? #t)]))

(define (pane-of view attach! owner)
  (define record (signal-map (lambda (w) (view-record w view)) workspace-signal #:equal? eq?))
  ;; what it was at last, once it is closed
  (define ((last-of get) r) (when r (set! kept (hash-set kept get (get r)))) (hash-ref kept get #f))
  (define kept (hasheq))
  (document-pane view
                 (signal-map (last-of document-record-value) record #:equal? eq?)
                 (signal-map (last-of document-record-derived) record #:equal? eq?)
                 (handed (lambda (value) (own-change! view (lambda (o) (struct-copy own o [chosen value])))))
                 (handed (lambda (commands) (own-change! view (lambda (o) (struct-copy own o [commands commands])))))
                 (handed attach!)
                 (handed (lambda (name . arguments)
                           (define command (registry-lookup 'command name))
                           (unless (and command (eq? (entry-owner command) owner)) (raise-arguments-error 'document-pane "the part has no command of that name" "name" name))
                           (cond
                             ;; a timer of the part's can come after the tab was closed
                             [(not (view-of (signal-peek workspace-signal) view)) "The document is closed."]
                             [else
                              (define outcome (apply run-from-window! view name #:source 'key #:subject (signal-peek subject-signal) arguments))
                              (if (eq? outcome 'failed) (message-text (treelist-last (workspace-messages (signal-peek workspace-signal)))) outcome)])))
                 (handed (lambda (go)
                           (own-change! view (lambda (o) (struct-copy own o [go go])))
                           (when (and to-show (equal? (car to-show) view)) (show-place! view (cdr to-show)))))
                 (handed (lambda () (place-left view)))
                 (handed (keeper-of view))
                 (handed leaving!)
                 (handed (lambda (target words)
                           (define (go!) (follow-target! view (document-link 0 0 target words)))
                           ;; whether the person pressed it only the part knows, so one that is not Rackmac's own asks as if it opened it itself
                           (when (regexp-match? #px"^(?i:[a-z][a-z0-9+.-]*:)" target) (permit-part! owner '(open-with-system) (lambda () (call-soon go!))))
                           (go!)))))

;; Where the person is in a view of a part's own is kept as the view's scroll, and so with the session and for a tab that is opened again. A text that has
;; such a view has the scroll of its text there when it is shown as one, which is a number.
(define (place-left view)
  (define v (view-of (signal-peek workspace-signal) view))
  (match (and v (view-state-scroll v))
    [(list 'place its) its]
    [_ #f]))
(define place-pause 300)     ; ms: once in this time, and not with each cell that a key goes through
(define (keeper-of view)
  (define latest #f)         ; what is still to be kept
  (lambda (its)
    (unless latest
      (void (call-after place-pause (lambda ()
                                      (define now latest)
                                      (set! latest #f)
                                      (place-waits! view #f)
                                      (when (shows-own-view? (signal-peek workspace-signal) view) (update-view! view #:scroll (list 'place now)))))))
    (set! latest its)
    (place-waits! view (list 'place its))))

(define to-show #f)          ; the view and the place that are still to be gone to
(define (show-place! view place)
  (define go (own-go (hash-ref owns view nothing)))
  (set! to-show (and (not go) (cons view place)))
  ;; after the view is in the window
  (when go (call-soon (lambda () (go place)))))

;; From the kernel's loop, as show-place! is not.
(go-to-headings-with! (lambda (view position) (call-soon (lambda () (when (shows-own-view? (signal-peek workspace-signal) view) (show-place! view position))))))

;; An element that takes the place of another in the pane with the keyboard, such as a table once it is read, gets it.
(define (keep-keyboard! view element ground)
  (while-attached! element
    (lambda ()
      (call-soon (lambda ()
                   (define root (element-root-of element))
                   (when (and root (equal? view front) (memq (root-focused root) (list #f (ground)))) (focus! element))))
      void)))

;; ---- what holds while it has the focus --------------------------------------------------------------

;; chosen: a value whose text Copy takes, or #f. commands: name -> what the view does itself for that command. go: what goes to a place, or #f.
(struct own (chosen commands go))
(define nothing (own #f (hasheq) #f))
(define owns (hash))         ; view -> own; only the window's thread uses these
(define front #f)
(define (own-change! view change)
  (set! owns (hash-set owns view (change (hash-ref owns view nothing))))
  (when (equal? view front) (tell! view)))
(define (forget! view)
  (set! owns (hash-remove owns view))
  (when (equal? view front) (tell! view)))
(define (tell! view)
  (define o (hash-ref owns view nothing))
  (define value (own-chosen o))
  (focus-commands (own-commands o))
  (void (signal-set! subject-signal
                     (if value
                         (subject #f (list (presented value (address 'workspace (list 'chosen view)) (workspace-version (signal-peek workspace-signal)) #f)) #f)
                         no-subject))))
;; Among the commands of a view can be one that is none, 'finish-typing (entries.rkt).
(finish-typing-with! (lambda (view)
                       (define finish (hash-ref (own-commands (hash-ref owns view nothing)) 'finish-typing #f))
                       (or (not finish)
                           (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: what was typed: ~a" (exn-message e)) #f)]) (finish)))))
(define (document-focused! view)
  (set! front view)
  (when (and view (hash-has-key? owns view)) (tell! view)))
