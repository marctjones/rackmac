#lang racket/base
;; What somebody does with Rackmac in a real window, and what must then be so (rackmac #970, #971, #972). A scene runs in a thread of its own beside
;; Rackmac's, asks the interface thread for what it looks at, and raises when something is not as it should be.
(require "only-on-github.rkt" "person.rkt" racket/contract/base racket/file racket/list racket/path racket/runtime-path (only-in compiler/find-exe find-exe)
         (only-in "../../../rally/rally/main.rkt" call-now quit-application! setting signal signal-peek signal-post! signal-set! window-active? window-content window-root)
         (only-in "../../../rally/rally/documents.rkt" document-kept document-path document-set-close! document-set-ids document-set-ref document-unsaved)
         (only-in "../../../rally/rally/private/tree/signal.rkt" signals-posted-evt)
         (only-in "../../../rally/rally/editor.rkt" decoration-set->list decoration-set? selection-cursor state-rich-text text-table-at text-table-cell-from text-table-cell-ref text-table-cell-to
                  text-view-completions text-view-document text-view-range-rects text-view?)
         (only-in "../../../rally/rally/element.rkt" element-absolute-bounds element-children element-descendants element-type element-type-name) (only-in "../../../rally/rally/draw.rkt" fill-rect! rect-h rect-w rect-x rect-y render-picture write-picture)
         (only-in "../../../rally/rally/test.rkt" accessibility-node-bounds accessibility-node-children accessibility-node-name accessibility-node-role accessibility-nodes
                  root-caret-rect root-element root-focused root-height root-overlays root-width)
         (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-data)
         "../../../rackmac-kernel/main.rkt" "../../../rackmac-llm/main.rkt" "../../assistant.rkt" "../../files.rkt" (only-in "../../full-screen.rkt" full-screen-windows full-screens) "../../parts.rkt" "../../settings.rkt" "../../window.rkt" "../../spelling.rkt" "../../workspace.rkt"
         (only-in "../../../rackmac-kernel/part/text.rkt" document-properties document-text property-set->list rope->string) (only-in "../../../rackmac-kernel/private/part-kind.rkt" kind-value-data)
         (only-in "../../../rackmac-docx/main.rkt" docx->text open-docx word-text-string) (only-in "../../../rackmac-sheets/main.rkt" cell-text open-workbook read-sheets) "documents.rkt" "hands.rkt" "screen.rkt")
(provide (contract-out [play! (-> symbol? void?)]))   ; ends the process: with 0, or with 1 and a picture of what was not as it should be

(define pictures (string->path (or (getenv "RACKMAC_TEST_PICTURES") (error "RACKMAC_TEST_PICTURES names no folder"))))
(define (look! name) (picture! (build-path pictures (string-append name ".png"))))

;; Asks until ok? gives something, which it returns. The minute is for a machine that hangs, not a limit on speed.
(define (until what ok?)
  (define end (+ (current-inexact-monotonic-milliseconds) 60000))
  (let loop ()
    (cond [(call-now ok?)]
          [(> (current-inexact-monotonic-milliseconds) end) (error 'until "waited in vain for ~a" what)]
          [else (sleep 0.05) (loop)])))
(define (check what ok) (unless ok (error 'scene "it is not so that ~a" what)))

;; Rackmac says itself when a start is over: its mark goes two seconds after the window opened (launch.rkt). The first start of a person compiles the
;; parts. The interface thread is not asked before, because the first who does starts it, and that is to be Rackmac.
(define (started!)
  (define mark (build-path (app-dirs-data (folders)) "starting"))
  (define end (+ (current-inexact-monotonic-milliseconds) (* 5 60000)))
  (define (wait what ok?)
    (unless (ok?)
      (when (> (current-inexact-monotonic-milliseconds) end) (error 'started! "waited in vain for ~a" what))
      (sleep 0.05)
      (wait what ok?)))
  (wait "the start to begin" (lambda () (file-exists? mark)))
  (wait "the start to be over" (lambda () (not (file-exists? mark)))))
;; What went wrong. That something took a while says only how busy the machine was.
(define (failures) (for/list ([r (in-list (recent-reports 200))] #:when (memq (report-level r) '(error load-failed))
                               #:unless (regexp-match? #px" failed at [^:]+: it was late$" (report-message r))) (report-message r)))

(define scenes (make-hasheq))
(define-syntax-rule (scene name body ...) (hash-set! scenes 'name (lambda () body ...)))

(define (play! name)
  (define status
    (with-handlers ([void (lambda (e)
                            (eprintf "~a: ~a\n" name (if (exn? e) (exn-message e) e))
                            (with-handlers ([void (lambda (e) (eprintf "no picture: ~a\n" e))]) (look! (format "failed-~a" name)))
                            1)])
      (define its (hash-ref scenes name))
      (started!)
      (its)
      (check "nothing was reported as failed" (or (null? (failures)) (error 'reports "~s" (failures))))
      0))
  (exit status))

;; ---- what is in the window --------------------------------------------------------------------------

(define mac? (eq? (system-type 'os) 'macosx))
(define shell #f)                              ; the window, once a scene asks for it
(define (the-shell!)
  (unless shell
    (set! shell (call-now open-shell!))
    (front! shell)))

;; The first thing in the window, or in a menu over it, of this role whose name fits; #f for none. The topmost comes first.
(define (shown role name #:in [w shell])
  (define root (window-root w))
  (define (fits? n) (and (eq? (accessibility-node-role n) role) (let ([its (accessibility-node-name n)]) (and its (regexp-match? name its)))))
  (define (look nodes) (for/or ([n (in-list nodes)]) (if (fits? n) n (look (accessibility-node-children n)))))
  (for/or ([top (in-list (append (reverse (root-overlays root)) (list (root-element root))))]) (look (accessibility-nodes top))))
;; Clicks in the middle of it, once it is there.
(define (click-on! role name #:clicks [clicks 1])
  (define at (until (format "~a ~a" role name) (lambda () (let ([n (shown role name)]) (and n (accessibility-node-bounds n))))))
  (click! shell (+ (rect-x at) (/ (rect-w at) 2)) (+ (rect-y at) (/ (rect-h at) 2)) #:clicks clicks))

(define (file-of view) (document-set-ref files view))
(define (text-in view) (rope->string (document-text (document-record-value (view-record (current-workspace) view)))))
(define (unsaved? view) (signal-peek (document-unsaved (file-of view))))
(define (text-is! view expected)
  (with-handlers ([exn:fail? (lambda (_) (error 'scene "the text is not ~s but ~s" expected (call-now (lambda () (text-in view)))))])
    (until "the text" (lambda () (equal? (text-in view) expected)))))

;; A file of the person's with this text, open and with the keyboard in it.
(define (open-text! name text)
  (define path (build-path person "documents" name))
  (make-parent-directory* path)
  (display-to-file text path #:exists 'truncate)
  (the-shell!)
  (define view (call-now (lambda () (open-file! path))))
  (until "the text to have the keyboard" (lambda () (text-view? (root-focused (window-root shell)))))
  (values path view))

;; ---- what it looks like -----------------------------------------------------------------------------

(define (formatted? w view) (and (hash-ref (document-record-derived (view-record w view)) 'markdown-look #f) #t))
(scene show
  (the-shell!)
  (look! "start")
  (for ([path (in-list (write-documents! (build-path person "documents")))])
    (define name (path->string (file-name-from-path path)))
    (printf "~a\n" name)
    (define view (call-now (lambda () (open-file! path))))
    (check (format "~a opened" name) view)
    (define opened (current-inexact-monotonic-milliseconds))
    (when (regexp-match? #rx"[.]md$" name)
      (until "the note to be formatted" (lambda () (formatted? (current-workspace) view)))
      (printf "formatted after ~a ms\n" (round (- (current-inexact-monotonic-milliseconds) opened))))
    (sleep 3)                                  ; for a person's eyes: what is computed in the background is drawn
    (look! (regexp-replace* #rx"[. ]" name "-"))
    (check (format "~a is as it was" name) (not (call-now (lambda () (signal-peek (document-unsaved (document-set-ref files view)))))))
    (call-now (lambda () (document-set-close! files view)))))

;; What another thread finished reaches the window, also after a pause, which is when a computation in the background is done
;; (marctjones/rally#511). The workspace has it before the window hears of it, and the window shows only what it heard. Said beside it: how often a
;; box-cas! fails here with nobody else at the box.
(scene news
  (define-values (_path view) (open-text! "News.md" "# A heading\n\nand **bold** words\n"))
  (until "the note to be formatted" (lambda () (formatted? (current-workspace) view)))
  (sleep 2)
  (define told? (call-now (lambda () (formatted? (signal-peek workspace-signal) view))))
  (look! "news")
  (define times 60)
  (define pause 0.4)
  (define (lost-of start)
    (for/sum ([i (in-range times)])
      (define s (signal #f))
      (sleep pause)
      (start (lambda () (signal-post! s #t)))
      (sleep 0.1)
      (define waits? (and (sync/timeout 0 signals-posted-evt) #t))
      (cond [(call-now (lambda () (signal-peek s))) 0]
            [else (printf "post ~a was lost; it still waits to be looked at: ~a\n" i waits?) 1])))
  (define plain (lost-of thread))
  (define parallel (lost-of (lambda (thunk) (thread #:pool 'own thunk))))
  (define b (box #f))
  (define failed (for/sum ([_ (in-range times)]) (sleep pause) (begin0 (if (box-cas! b #f #t) 0 1) (set-box! b #f))))
  (printf "the note's look was told: ~a; of ~a posts after a pause ~a of a plain thread and ~a of a parallel one were lost; of as many box-cas! ~a failed\n"
          told? times plain parallel failed)
  (check "the window was told how the note looks" told?)
  (check "every post arrived" (zero? (+ plain parallel))))

;; ---- the keyboard and the mouse ---------------------------------------------------------------------

(define sentence "The garden opens at nine, and tea is served until four.")

(scene edit
  (define-values (path view) (open-text! "Typing.md" ""))
  (type! sentence)
  (text-is! view sentence)
  (check "typed text is not saved yet" (call-now (lambda () (unsaved? view))))
  (key! 'enter)
  (type! "Caf\u00E9, na\u00EFve, \u20AC5")
  (define both (string-append sentence "\nCaf\u00E9, na\u00EFve, \u20AC5"))
  (text-is! view both)
  (look! "typed")

  (key! "s" #:mods '(command))
  (until "the save" (lambda () (not (unsaved? view))))
  (check "the file has the text" (equal? (file->string path) both))

  ;; how much one Undo takes back is the history's affair; in the end nothing is left, and Redo brings it all
  (let loop ([n 0])
    (unless (equal? "" (call-now (lambda () (text-in view))))
      (check "Undo takes back what was typed" (< n 100))
      (key! "z" #:mods '(command))
      (loop (add1 n))))
  (let loop ([n 0])
    (unless (equal? both (call-now (lambda () (text-in view))))
      (check "Redo brings back what was typed" (< n 100))
      (key! "z" #:mods '(command shift))
      (loop (add1 n))))

  (key! "a" #:mods '(command))
  (key! "c" #:mods '(command))
  (key! 'right)
  (key! "v" #:mods '(command))
  (text-is! view (string-append both both))
  (key! "a" #:mods '(command))
  (key! "x" #:mods '(command))
  (text-is! view "")
  (key! "v" #:mods '(command))
  (text-is! view (string-append both both)))

;; The menu bar is the system's on macOS, where nothing of it is in the window.
(scene menus
  (define-values (path view) (open-text! "Menus.md" "One"))
  (key! 'end)
  (type! " two")
  (text-is! view "One two")
  (unless mac?
    (click-on! 'menu-item #rx"^Edit$")
    (until "the menu" (lambda () (shown 'menu-item #rx"^Undo")))
    (sleep 0.5)
    (look! "menu")
    (click-on! 'menu-item #rx"^Undo")
    (until "Undo by the menu" (lambda () (not (equal? (text-in view) "One two")))))
  (click-on! 'button #rx"^Save")
  (until "Save by the toolbar" (lambda () (not (unsaved? view)))))

;; The middle of the caret, in the window.
(define (caret-at)
  (define r (until "the caret" (lambda () (root-caret-rect (window-root shell)))))
  (values (+ (rect-x r) (/ (rect-w r) 2)) (+ (rect-y r) (/ (rect-h r) 2))))
;; What is typed goes where the click was, so the text shows what the click did.
(scene mouse
  (define-values (path view) (open-text! "Mouse.md" "red green blue"))
  (key! 'home)
  (for ([_ (in-range 6)]) (key! 'right))
  (sleep 0.3)
  (define-values (x y) (caret-at))
  (key! 'end)
  (click! shell x y)
  (type! "-")
  (text-is! view "red gr-een blue")
  (key! "z" #:mods '(command))
  (text-is! view "red green blue")
  (sleep 1)                                    ; so that these are no third click
  (click! shell x y #:clicks 2)
  (type! "white")
  (text-is! view "red white blue")
  (key! 'home)
  (sleep 0.3)
  (define-values (from _y) (caret-at))
  (for ([_ (in-range 4)]) (key! 'right))
  (sleep 0.3)
  (define-values (to _y2) (caret-at))
  (drag! shell from y to y)
  (type! "pink-")
  (text-is! view "pink-white blue")

  (define-values (_path other) (open-text! "Other.md" "Another"))
  (define (in-front? v) (lambda () (eqv? v (active-view (current-workspace)))))
  (click-on! 'tab #rx"^Mouse")
  (until "the first tab to be in front" (in-front? view))
  (click-on! 'tab #rx"^Other")
  (until "the second tab to be in front" (in-front? other))

  (define-values (_long long) (open-text! "Long.md" (apply string-append (for/list ([i (in-range 200)]) (format "Line ~a\n\n" i)))))
  (define (top) (call-now (lambda () (let ([r (root-caret-rect (window-root shell))]) (and r (rect-y r))))))
  (define before (top))
  (wheel! shell x (+ y 100) 5)
  (until "the wheel to scroll the text" (lambda () (let ([now (top)]) (or (not now) (< now before)))))
  (look! "scrolled"))

;; The table is the Markdown part's own element, and what is typed in it goes to the note by the part (rackmac #1036).
(scene table
  (define-values (path view) (open-text! "Prices.md" "| Item | Price |\n|------|------:|\n| Tea | 3 |\n\nAfter.\n"))
  (define (cells)
    (define its (findf (lambda (el) (eq? (element-type-name (element-type el)) 'table-in-text)) (element-descendants (window-content shell))))
    (and its (pair? (element-children its)) (first (element-children its))))
  (define (words-of row column)
    (define document (text-view-document (cells)))
    (define cell (text-table-cell-ref (text-table-at (state-rich-text document) 0) row column))
    (values (text-table-cell-from cell) (text-table-cell-to cell)))
  (define (click-cell! row column)
    (define-values (x y)
      (call-now (lambda ()
                  (define-values (from to) (words-of row column))
                  (define-values (b r) (values (element-absolute-bounds (cells)) (first (text-view-range-rects (cells) from to))))
                  (values (+ (rect-x b) (rect-x r) (/ (rect-w r) 2)) (+ (rect-y b) (rect-y r) (/ (rect-h r) 2))))))
    (click! shell x y)
    (until "the keyboard to be in the table" (lambda () (eq? (root-focused (window-root shell)) (cells))))
    (line-end!))
  (define (line-end!) (if mac? (key! 'right #:mods '(command)) (key! 'end)))       ; End is the end of the text there
  (until "the table" cells)
  (sleep 1)
  (click-cell! 1 0)
  (type! " and milk")
  (key! 'tab)
  (line-end!)
  (type! ".50")
  (look! "table")
  (until "the cells in the note" (lambda () (regexp-match? #px"\\| Tea and milk *\\| *3[.]50 *\\|\n\nAfter[.]\n$" (text-in view))))
  (key! 'tab)                                  ; past the last cell, which makes a row
  (type! "Coffee")
  (until "the new row in the note" (lambda () (regexp-match? #px"\\| Coffee *\\| *\\|\n\nAfter" (text-in view))))
  (key! "s" #:mods '(command))
  (until "the save" (lambda () (not (unsaved? view))))
  (check "the file has the table" (regexp-match? #px"Tea and milk.*3[.]50.*Coffee" (file->string path))))

;; The show is on a window of its own, over the whole display, with the slides part's own elements in it.
(scene slides
  (define path (findf (lambda (p) (regexp-match? #rx"[.]pptx$" (path->string p))) (write-documents! (build-path person "documents"))))
  (the-shell!)
  (call-now (lambda () (open-file! path)))
  (define (slide n) (regexp (format "^Slide ~a of 3" n)))
  (define (on-slides? w) (let ([el (root-focused (window-root w))]) (and el (eq? (element-type-name (element-type el)) 'slide-canvas))))
  (until "the slides to have the keyboard" (lambda () (on-slides? shell)))
  (sleep 1)
  (key! 'enter #:mods '(command shift))
  (define show (until "the slide show" (lambda () (let ([all (full-screens)]) (and (pair? all) (first (full-screen-windows (first all))))))))
  (until "it to have the keyboard" (lambda () (and (window-active? show) (on-slides? show))))
  (sleep 2)                                    ; for the system to have made it as large as the display
  (front! show)
  (define (at! n) (until (format "slide ~a in the show" n) (lambda () (shown 'image (slide n) #:in show))))
  (at! 1)
  (look! "show-1")
  (key! 'right)
  (at! 2)
  (sleep 0.5)
  (look! "show-2")
  (define-values (w h) (call-now (lambda () (values (root-width (window-root show)) (root-height (window-root show))))))
  (click! show (/ w 2) (/ h 2))
  (at! 3)
  (key! 'left)
  (at! 2)
  (key! 'escape)
  (until "the show to be over" (lambda () (null? (full-screens))))
  (until "Rackmac to be at the slide that the show came to" (lambda () (and (window-active? shell) (shown 'image (slide 2)))))
  (sleep 1)
  (look! "after-the-show"))

;; The slides of a note are changed where they show, and each change is in the note's text (docs/SLIDES.md, "Changing a slide").
(scene note-slides
  (define head "---\nslides: true\n---\n\n")
  (define plan "## Plan\n\n- Beds\n- Tools\n")
  (define where "\n## Where\n\n![Map](map.png)\n")
  (make-directory* (build-path person "documents"))
  (call-with-output-file (build-path person "documents" "map.png") #:exists 'truncate
    (lambda (out) (write-bytes (write-picture (render-picture 400 200 (lambda (g) (fill-rect! g "#5a8a5a" 0 0 400 200)))) out)))
  (define-values (path view) (open-text! "Talk.md" (string-append head plan where)))
  (define its-text (call-now (lambda () (root-focused (window-root shell)))))
  (define (slide) (findf (lambda (el) (eq? (element-type-name (element-type el)) 'slide-canvas)) (element-descendants (window-content shell))))
  ;; the slide that shows has been made of the text as it is
  (define (shows! words) (until (format "a slide with ~a" words) (lambda () (and (slide) (shown 'image words)))) (sleep 0.5))
  (define (on-slide?) (let ([el (root-focused (window-root shell))]) (and (text-view? el) (not (eq? el its-text)))))
  ;; a place on the slide, each way from 0 to 1; it is as large as fits in the middle of its element
  (define (place x y)
    (define b (call-now (lambda () (element-absolute-bounds (slide)))))
    (define wide (min (rect-w b) (* 16/9 (rect-h b))))
    (define high (* 9/16 wide))
    (values (+ (rect-x b) (/ (- (rect-w b) wide) 2) (* x wide)) (+ (rect-y b) (/ (- (rect-h b) high) 2) (* y high))))
  (define (type-at! x y)
    (define-values (px py) (place x y))
    (click! shell px py)
    (until "the words of the slide to have the keyboard" on-slide?)
    (if mac? (key! 'down #:mods '(command)) (key! 'end #:mods '(command))))

  (shows! #rx"^Slide 1 of 2.*Plan")
  (look! "note-slides")
  (type-at! 0.2 0.12)
  (type! " for spring")
  (text-is! view (string-append head "## Plan for spring\n\n- Beds\n- Tools\n" where))
  (shows! #rx"^Slide 1 of 2.*Plan for spring")
  (check "the keyboard is still on the slide" (call-now on-slide?))
  (look! "note-slides-typed")
  (let loop ([n 0])
    (unless (equal? (string-append head plan where) (call-now (lambda () (text-in view))))
      (check "Undo takes back what was typed on the slide" (< n 100))
      (key! "z" #:mods '(command))
      (loop (add1 n))))
  (until "the slide to be as it was" (lambda () (not (shown 'image #rx"for spring"))))
  (sleep 0.5)

  (type-at! 0.5 0.6)
  (key! 'enter)
  (type! "Seeds")
  (define seeds "## Plan\n\n- Beds\n- Tools\n- Seeds\n")
  (text-is! view (string-append head seeds where))
  (shows! #rx"^Slide 1 of 2.*Seeds")

  (click-on! 'button #rx"^New Slide$")
  (shows! #rx"^Slide 2 of 3")
  (until "the new slide's title to have the keyboard" on-slide?)
  (type! "Who helps")
  (key! 'enter)
  (sleep 0.5)
  (type! "Neighbours")
  (key! 'enter)
  (type! "The school")
  (define helps "\n## Who helps\n\n- Neighbours\n- The school\n")
  (text-is! view (string-append head seeds helps where))
  (shows! #rx"^Slide 2 of 3.*The school")
  (look! "note-slides-new")

  ;; a picture that is dragged to the right edge gets that half, here where the slides are alone
  (click-on! 'button #rx"^Hide Text$")
  (until "the slides alone" (lambda () (shown 'button #rx"^Show Text$")))
  (click-on! 'button #rx"^Next Slide$")
  (shows! #rx"^Slide 3 of 3.*Where")
  (define-values (x y) (place 0.5 0.6))
  (click! shell x y)
  (sleep 0.5)
  (look! "note-slides-alone")
  (define-values (to-x to-y) (place 0.95 0.6))
  (drag! shell x y to-x to-y)
  (until "the picture to have the right half" (lambda () (regexp-match? #rx"!\\[[^]]*bg right[^]]*\\]\\(map[.]png\\)" (text-in view))))
  (sleep 1)
  (look! "note-slides-picture")

  (key! "s" #:mods '(command))
  (until "the save" (lambda () (not (unsaved? view))))
  (check "the file has the text" (equal? (file->string path) (call-now (lambda () (text-in view)))))
  (check "what was not changed is as it was" (regexp-match? (regexp-quote (string-append head seeds helps "\n## Where\n\n")) (file->string path))))

;; Waits for the system's window with a question, which has the keyboard then. What is pressed sooner goes to the document.
(define (question!)
  (until "a question" (lambda () (not (window-active? shell))))
  (sleep 0.5))

;; Find a Command by the keyboard, and then the question about unsaved text, whose first answer is Save.
(scene finding
  (define-values (path view) (open-text! "Finding.md" "Word"))
  (key! "a" #:mods '(command))
  (key! "p" #:mods '(command shift))
  (sleep 0.5)
  (type! "bold")
  (sleep 0.5)
  (look! "find-a-command")
  (key! 'enter)
  (text-is! view "**Word**")
  (key! "w" #:mods '(command))
  (question!)
  (look! "closing")
  (key! 'enter)
  (until "it to be closed" (lambda () (null? (signal-peek (document-set-ids files)))))
  (check "the file has the text" (equal? (file->string path) "**Word**")))

;; The system's own checker marks a word that it does not know, and has another for it. Not "teh", which macOS lets pass (rally #528).
;; The names of the program are offered while it is typed, and Return takes the choice (rackmac #681).
(scene names
  (define before "#lang racket/base\n(define greeting-words 1)\n(")
  (define-values (_path view) (open-text! "Names.rkt" (string-append before ")\n")))
  (call-now (lambda () (update-view! view #:selection (selection-cursor (string-length before)))))
  (type! "greet")
  (until "the list of names" (lambda () (text-view-completions (root-focused (window-root shell)))))
  (look! "names")
  (key! 'enter)
  (text-is! view (string-append before "greeting-words)\n")))

(scene spelling
  (define-values (_path view) (open-text! "Spelling.md" "The gardn opens at nine, and the wrng gate is shut."))
  (define (words) (map misspelled-word (misspellings-of (view-record (current-workspace) view))))
  (until "the misspelled words" (lambda () (equal? '("gardn" "wrng") (words))))
  (until "the window to know of them" (lambda () (let ([marks (hash-ref (document-record-derived (view-record (signal-peek workspace-signal) view)) 'spelling #f)]) (and marks #t))))
  (sleep 1)
  (look! "spelling")
  (key! 'home)
  (for ([_ (in-range 6)]) (key! 'right))
  (sleep 0.3)
  (define-values (x y) (caret-at))
  (click! shell x y #:button 'right)
  (sleep 1)
  (look! "spelling-menu")
  (unless mac?                                 ; its menu is the system's
    (click-on! 'menu-item #rx"^garden$")
    (text-is! view "The garden opens at nine, and the wrng gate is shut.")))

;; A folder of notes is chosen in the system's dialog, so this sets what the dialog would.
(scene today
  (define notes (build-path person "documents" "Notes"))
  (make-directory* notes)
  (define note (build-path notes "Lease.md"))
  (display-to-file "- [ ] Call Bob\n- [ ] Sign the lease\n" note)
  (the-shell!)
  (call-now (lambda ()
              (signal-set! (setting 'notes-folders '()) (list (path->string (simplify-path notes))))
              (run! #f 'refresh-notes)
              (run! #f 'show-panel 'today)))
  (until "the tasks" (lambda () (shown 'tree-item #rx"^Sign the lease")))
  (sleep 1)
  (look! "today")
  (click-on! 'checkbox #rx"Call Bob")
  (until "the task to be done in its note" (lambda () (regexp-match? #rx"- \\[x\\] Call Bob done [-0-9]+\n- \\[ \\] Sign" (file->string note))))
  (until "it to leave the panel" (lambda () (not (shown 'tree-item #rx"^Call Bob"))))
  (click-on! 'tree-item #rx"^Sign the lease")
  (until "its note to be open" (lambda () (let ([v (active-view (current-workspace))]) (and v (regexp-match? #rx"Sign the lease" (text-in v)))))))

;; The assistant beside a note (rackmac #969), with a stand-in for the model: it makes its second change only when it is let, so what the window shows
;; after the first is there while the answer is still being written.
(scene assistant
  (define-values (_path view) (open-text! "Terms.md" "Pay within thirty days.\n\nEither side may end this.\n"))
  (define before (call-now (lambda () (text-in view))))
  (define half "Pay within 45 days.\n\nEither side may end this.\n")
  (define whole "Pay within 45 days.\n\nThe customer may end this.\n")
  (define number (call-now (lambda () (document-record-ref (view-record (current-workspace) view)))))
  (define asked #f)
  (define (change id from to) (tool-call id "change_document" (hasheq 'document number 'changes (list (hasheq 'old_text from 'new_text to)))))
  (define go-on (make-semaphore))
  (define answers (list (reply "" (list (change "1" "thirty" "45") (change "2" "Either side" "The customer")) 'tools (hasheq))
                        (reply "Both are changed." '() 'end (hasheq))))
  (ask-with! (lambda (_model turns #:system _system #:tools _tools #:on-text on-text #:on-call on-call)
               (unless asked (set! asked (said-text (last turns))))
               (define r (first answers))
               (set! answers (rest answers))
               (on-text (reply-text r))
               (for ([c (in-list (reply-calls r))] [n (in-naturals)])
                 (unless (zero? n) (semaphore-wait go-on))
                 (on-call c))
               r))
  (call-now (lambda ()
              (set-setting! 'assistant.service 'openai)
              (set-setting! 'assistant.model "a-stand-in")))
  (if mac?                                     ; its menu is the system's
      (call-now (lambda () (void (run-from-window! view 'show-assistant))))
      (begin (click-on! 'menu-item #rx"^Assistant$") (click-on! 'menu-item #rx"^Show the Assistant")))
  (until "the panel" (lambda () (shown 'button #rx"^Send$")))
  (sleep 1)
  (check "the note is still beside it" (call-now (lambda () (shown 'tab #rx"^Terms"))))
  (type! "Make this better for the customer")
  (sleep 0.5)
  (key! 'enter)
  (text-is! view half)
  (check "the answer is still being written" (call-now (lambda () (hash-ref (assistant-now) 'busy?))))
  (define (marked) (hash-ref (document-record-derived (view-record (signal-peek workspace-signal) view)) 'assistant-changes #f))
  (until "the window to have the marks" (lambda () (let ([its (marked)]) (and (decoration-set? its) (pair? (decoration-set->list its))))))
  (check "the question went to the model" (regexp-match? #rx"Make this better for the customer" asked))
  (sleep 0.5)
  (look! "assistant-while-writing")
  (semaphore-post go-on)
  (text-is! view whole)
  (until "the answer to be over" (lambda () (not (hash-ref (assistant-now) 'busy?))))
  (sleep 0.5)
  (look! "assistant-done")
  (click-on! 'button #rx"^Undo Changes$")
  (text-is! view before)
  (until "the marks to be gone" (lambda () (not (shown 'button #rx"^Keep$"))))
  (sleep 0.5)
  (look! "assistant-taken-back")
  (click-on! 'button #rx"^Redo Changes$")
  (text-is! view whole)
  (sleep 0.5)
  (look! "assistant-done-again")
  ;; a second request, and back to before the first by the list
  (set! answers (list (reply "" (list (change "3" "45 days" "45 days of the invoice")) 'tools (hasheq)) (reply "It says from when." '() 'end (hasheq))))
  (click-on! 'text-input #rx"^Ask the Assistant$")
  (type! "Say from when")
  (sleep 0.5)
  (click-on! 'button #rx"^Send$")
  (text-is! view "Pay within 45 days of the invoice.\n\nThe customer may end this.\n")
  (until "the list's button" (lambda () (shown 'button #rx"^Requests$")))
  (sleep 0.5)
  (look! "assistant-two-requests-said")
  (click-on! 'button #rx"^Requests$")
  (until "the list of requests" (lambda () (shown 'button #rx"^Undo Back to Here$")))
  (sleep 0.5)
  (look! "assistant-two-requests")
  (click-on! 'button #rx"^Undo Back to Here$")
  (text-is! view before)
  (until "the way forward" (lambda () (shown 'button #rx"^Redo to Here$")))
  (sleep 0.5)
  (look! "assistant-back-to-the-first"))

;; The assistant in a Word document and in a sheet: the change is in the open document with its marks, Undo Changes takes it back with its formatting, and
;; Redo Changes and Save put it into the file. name: of one of documents.rkt. call: given the document's number, what the model asks for. now: gives what the document
;; says, for before and after. marked?: tells whether the marks that were computed are there. Gives the file's path.
(define (ask-and-take-back! name words call now marked? picture)
  (define path (findf (lambda (p) (equal? (path->string (file-name-from-path p)) name)) (write-documents! (build-path person "documents"))))
  (the-shell!)
  (define view (call-now (lambda () (open-file! path))))
  (sleep 2)
  (define (its) (now (document-record-value (view-record (current-workspace) view))))
  (define before (call-now its))
  (define answers (list (reply "" (list (call (call-now (lambda () (document-record-ref (view-record (current-workspace) view)))))) 'tools (hasheq))
                        (reply "It is changed." '() 'end (hasheq))))
  (ask-with! (lambda (_model _turns #:system _system #:tools _tools #:on-text on-text #:on-call on-call)
               (define r (first answers))
               (set! answers (rest answers))
               (on-text (reply-text r))
               (for ([c (in-list (reply-calls r))]) (on-call c))
               r))
  (call-now (lambda ()
              (set-setting! 'assistant.service 'openai)
              (set-setting! 'assistant.model "a-stand-in")
              (void (run-from-window! view 'show-assistant))))
  (until "the panel" (lambda () (shown 'button #rx"^Send$")))
  (sleep 1)
  (type! words)
  (sleep 0.5)
  (click-on! 'button #rx"^Send$")
  (until "the change" (lambda () (not (equal? (its) before))))
  (until "the answer to be over" (lambda () (not (hash-ref (assistant-now) 'busy?))))
  (define after (call-now its))
  (until "the window to have the marks" (lambda () (marked? (hash-ref (document-record-derived (view-record (signal-peek workspace-signal) view)) 'assistant-changes #f))))
  (sleep 1)
  (look! (string-append picture "-changed"))
  (click-on! 'button #rx"^Undo Changes$")
  (until "what was there before, with its formatting" (lambda () (equal? (its) before)))
  (until "the marks to be gone" (lambda () (not (shown 'button #rx"^Keep$"))))
  (sleep 1)
  (look! (string-append picture "-taken-back"))
  (click-on! 'button #rx"^Redo Changes$")
  (until "the change again" (lambda () (equal? (its) after)))
  (click-on! 'button #rx"^Save")
  (until "the save" (lambda () (not (unsaved? view))))
  path)

(define (text-and-look value)
  (list (rope->string (document-text value)) (for/hash ([p (in-list (property-set->list (document-properties value)))]) (values p #t))))
(scene assistant-word
  (define path
    (ask-and-take-back! "Agreement.docx" "The rent goes up to 50, and make the notice six weeks"
                        (lambda (number)
                          (tool-call "1" "change_document"
                                     (hasheq 'document number 'changes (list (hasheq 'old_text "45.00 an evening" 'new_text "50.00 an evening") (hasheq 'old_text "four weeks" 'new_text "six weeks")))))
                        text-and-look (lambda (marks) (and (decoration-set? marks) (pair? (decoration-set->list marks)))) "assistant-word"))
  (define saved (word-text-string (docx->text (open-docx (file->bytes path)))))
  (check "the file has the change" (and (regexp-match? #rx"The rent is 50[.]00 an evening, paid" saved) (regexp-match? #rx"with six weeks of notice" saved))))

(scene assistant-sheet
  (define (cells sheets) (for/list ([row '(5 6)]) (for/list ([column '(0 1 2)]) (cell-text (first sheets) row column))))
  (define path
    (ask-and-take-back! "Budget.xlsx" "May cost 1200, and add June as the average"
                        (lambda (number)
                          (tool-call "1" "change_cells"
                                     (hasheq 'document number 'sheet "Budget"
                                             'cells (list (hasheq 'cell "C6" 'content "1200") (hasheq 'cell "A7" 'content "June") (hasheq 'cell "B7" 'content "=AVERAGE(B2:B6)")))))
                        (lambda (value) (cells (read-sheets (kind-value-data value))))
                        (lambda (marks) (and (list? marks) (= (length marks) 3))) "assistant-sheet"))
  (check "the file has the change" (equal? (cells (read-sheets (open-workbook (file->bytes path)))) '(("May" "1620" "1200") ("June" "1388" "")))))

;; The Window menu has the open documents, and Control with Tab goes round them.
(scene tabs
  (define-values (_a one) (open-text! "One.md" "One"))
  (define-values (_b two) (open-text! "Two.md" "Two"))
  (define (in-front! v what) (until what (lambda () (eqv? v (active-view (current-workspace))))) (sleep 0.3))
  (key! 'tab #:mods '(control))
  (in-front! one "the next tab")
  (key! 'tab #:mods '(control shift))
  (in-front! two "the tab before")
  (unless mac?
    (click-on! 'menu-item #rx"^Window$")
    (until "the menu" (lambda () (shown 'menu-item-checkbox #rx"^One")))
    (sleep 0.5)
    (look! "window-menu")
    (click-on! 'menu-item-checkbox #rx"^One")
    (in-front! one "the document that the menu names")))

;; With Control held, or Command, a click on a link opens what it leads to.
(scene link
  (make-directory* (build-path person "documents"))
  (display-to-file "The plan" (build-path person "documents" "Plan.md") #:exists 'truncate)
  (define-values (_path _view) (open-text! "Linked.md" "[the plan](Plan.md) comes first"))
  (key! 'home)
  (for ([_ (in-range 3)]) (key! 'right))
  (sleep 0.3)
  (define-values (x y) (caret-at))
  (click! shell x y #:mods '(command))
  (until "the note that the link names" (lambda () (let ([v (active-view (current-workspace))]) (and v (equal? (text-in v) "The plan"))))))

;; From another program (peer.rkt), at the right of the window and half way down, where neither the other's window nor a taskbar is.
(define-runtime-path peer.rkt "peer.rkt")
(scene dropped
  (define path (build-path person "documents" "Dropped.md"))
  (make-parent-directory* path)
  (display-to-file "It was dropped" path #:exists 'truncate)
  (the-shell!)
  (define-values (peer _out in _errors) (subprocess (current-output-port) #f (current-error-port) (find-exe) peer.rkt (path->string path)))
  (sleep 5)                                    ; the other program says nothing when its window shows
  (look! "drag")
  (define-values (w h) (call-now (lambda () (values (root-width (window-root shell)) (root-height (window-root shell))))))
  (carry! "Files to drag" shell (- w 80) (/ h 2))
  (until "the file to be open" (lambda () (let ([v (active-view (current-workspace))]) (and v (equal? (text-in v) "It was dropped")))))
  (close-output-port in)
  (sync/timeout 10 peer)
  (look! "dropped"))

;; The next start has the tabs of the last, with the same one in front.
(scene leave
  (open-text! "First.md" "One")
  (open-text! "Second.md" "Two")
  (click-on! 'tab #rx"^First")
  (sleep 1)
  (call-now (lambda () (quit-application!)))
  (sleep 60)
  (error 'scene "it did not end"))
(scene return
  (the-shell!)
  (check "both notes are open" (equal? '("One" "Two") (sort (call-now (lambda () (map text-in (signal-peek (document-set-ids files))))) string<?)))
  (check "the same one is in front" (equal? "One" (call-now (lambda () (text-in (active-view (current-workspace))))))))

;; ---- when it ends otherwise -------------------------------------------------------------------------

(define worked-on "Plans for spring. Roses by the gate.")
;; Leaves unsaved work with a copy of it, says so, and waits to be killed by the driver.
(scene killed
  (define-values (path view) (open-text! "Plans.md" "Plans for spring."))
  (key! 'end)
  (type! " Roses by the gate.")
  (text-is! view worked-on)
  (until "a copy of the unsaved work" (lambda () (signal-peek (document-kept (file-of view)))))
  (display-to-file "" (build-path person "kill-me"))
  (sleep 300)
  (error 'scene "nobody killed it"))
;; The next start, which asks about that work. Return is the answer Recover.
(scene recovered
  (the-shell!)
  (question!)
  (look! "recover")
  (key! 'enter)
  (define view (until "the work to be back" (lambda () (for/or ([v (in-list (signal-peek (document-set-ids files)))]) (and (equal? (text-in v) worked-on) v)))))
  (check "it is unsaved" (call-now (lambda () (unsaved? view))))
  (check "the file is as it was" (equal? (file->string (call-now (lambda () (signal-peek (document-path (file-of view)))))) "Plans for spring."))
  (look! "recovered"))

;; Ends this run in favour of one in safe mode, which the driver looks at from outside: it is Rackmac as people start it.
(scene restart
  (the-shell!)
  (cond [mac? (call-now (lambda () (run! #f 'restart-in-safe-mode)))]
        [else (click-on! 'menu-item #rx"^Help$") (click-on! 'menu-item #rx"^Restart in Safe Mode")])
  (sleep 60)
  (error 'scene "it did not end"))
