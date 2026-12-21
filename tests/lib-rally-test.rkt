#lang racket/base
;; The Library on Rally (#782), through the app's own path (open-rally-app) on Rally's headless host:
;; the sidebar is the window's first pane, Folders and Recent list the Library and a click opens a note
;; in the document area, the Outline follows the open note and moves its caret, Show Library hides and
;; shows the pane, the right-click actions run (New Folder and Rename ask through the palette), Copy
;; Path reaches the clipboard, Search Library finds a note in the picker's window, Open Recent asks in
;; the palette, and with no file named the start screen shows. No racket/gui is loaded.
(require "headless-host.rkt")   ; first: the host is chosen when rally/host/window.rkt is instantiated
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path)

;; By dynamic-require, as tests/rally-app-test.rkt does: the app loads the built-ins through the loader,
;; and the host must be headless before Rally's window module loads.
(define-runtime-path rackmac-dir "../rackmac")
(define-runtime-path rally-dir "../rally")
(define ((in dir) mod) (lambda (name) (dynamic-require (build-path dir mod) name)))
(define rm (in rackmac-dir))
(define ra (in rally-dir))
(define (app n) ((rm "rally-app.rkt") n))
(define (host n) ((ra "host/window.rkt") n))
(define (ed n) ((rm "editor.rkt") n))
(define (cmd n) ((rm "command.rkt") n))
(define (sig n) ((ra "signal.rkt") n))
(define (lv n) ((ra "elements/list-view.rkt") n))
(define (src n) ((ra "item-source.rkt") n))
(define (el n) ((ra "element.rkt") n))
(define (slot n) ((rm "sidebar-slot.rkt") n))
(define (geom n) ((ra "geom.rkt") n))

;; A Library folder: two notes and a subfolder with a third
(define lib (make-temporary-file "rally-lib~a" 'directory))
(define alpha (build-path lib "Alpha.md"))
(define beta (build-path lib "Beta.md"))
(make-directory (build-path lib "Projects"))
(define gamma (build-path lib "Projects" "Gamma.md"))
(display-to-file "# Alpha\n\nThe first note.\n\n## Details\n\nMore about alpha.\n" alpha)
(display-to-file "# Beta\n\nSee [[Alpha]] for the plan.\n" beta)
(display-to-file "# Gamma\n\nA project note mentioning zebra.\n" gamma)
(define dump-file (build-path lib "dump.bin"))
(void (putenv "RACKMAC_CHECK_DUMP" (path->string dump-file)))

(define win ((app 'open-rally-app) alpha #:launch-points? #t))   ; the index, watching and Recent start, as at launch
(((rm "settings.rkt") 'setting-set!) 'library-folders (list (path->string lib)))
(define (step!) (for ([_ (in-range 3)]) ((host 'run-host-step!) #:timeout 0)) ((host 'window-run-frame!) win))
(define (root) ((host 'window-root) win))
;; The Library is an extension, loaded by the app's loader into its own instance: the test reaches its
;; sidebar as the window does, through the side-panel slot, and finds its lists by their names.
(define (sidebar) ((slot 'sidebar-pane)))
(define (find-named e name)
  (if (equal? ((el 'property) e 'name) name)
      e
      (for/or ([c (in-list ((el 'element-children) e))]) (find-named c name))))
(define (lst name)
  (or (find-named (sidebar) (case name [(folders) "Folders"] [(recent) "Recent"] [(outline) "Outline"]
                              [(linked-from) "Linked From"] [else name]))
      (error 'lst "no list ~a" name)))
(define (current-path) (let ([b ((ed 'current-buffer))]) (and b (send b get-path) (path->string (send b get-path)))))
(define (text-shown) (let ([d (file->string dump-file)]) (cadr (regexp-match #rx"text:\n(.*)$" d))))

;; The rows a list shows now: (list label item depth)
(define (rows-of l)
  (define rs ((lv 'list-view-rows) l))
  (define source ((el 'property) l 'source))
  (for/list ([i (in-range ((src 'rows-count) rs))])
    (define r ((src 'rows-ref) rs i))
    (list ((src 'source-label) source ((src 'source-row-item) r)) ((src 'source-row-item) r) ((src 'source-row-depth) r))))
(define (labels l) (map car (rows-of l)))
(define (item-labelled l label) (cadr (or (assoc label (rows-of l)) (error 'item-labelled "no row ~s in ~s" label (labels l)))))
(define (prop l name) ((el 'property) l name))
(define (activate! l label) ((prop l 'on-activate) (item-labelled l label)) (step!))
(define (select! l label) ((prop l 'on-select) (item-labelled l label)))

;; A real click on a row, through the window's root
(define (click-row! l label)
  (define rs ((lv 'list-view-rows) l))
  (define i (for/first ([r (in-list (rows-of l))] [i (in-naturals)] #:when (equal? (car r) label)) i))
  (define b ((el 'element-absolute-bounds) l))
  (define rr ((lv 'list-view-row-rect) l i))
  (define x (+ ((geom 'rect-x) b) 60))
  (define y (+ ((geom 'rect-y) b) ((geom 'rect-y) rr) (quotient ((geom 'rect-h) rr) 2)))
  (define root-pointer! ((ra "root.rkt") 'root-pointer!))
  (root-pointer! (root) 'pointer-down x y)
  (root-pointer! (root) 'pointer-up x y)
  (step!))

(test-case "the sidebar is the window's first pane, shown"
  (step!)
  (check-not-false (sidebar))
  (check-true ((slot 'sidebar-shown?)))
  (check-true ((el 'element-visible?) ((slot 'sidebar-pane)))))

(test-case "Folders lists the Library folder open, its subfolder and notes"
  (define f (lst 'folders))
  (define ls (labels f))
  (check-equal? (car ls) (let-values ([(b n d?) (split-path lib)]) (path->string n)))
  (check-not-false (member "Projects" ls))
  (check-not-false (member "Alpha.md" ls))
  (check-not-false (member "Beta.md" ls))
  (check-false (member "Gamma.md" ls) "Projects starts closed")
  (check-false (member "dump.bin" ls) "only notes, text and code"))

(test-case "a click on a note in Folders opens it in the document area"
  (click-row! (lst 'folders) "Beta.md")
  (check-equal? (current-path) (path->string beta))
  (check-true (string-contains? (text-shown) "See [[Alpha]]")))

(test-case "a click on a folder opens it; its notes appear"
  (activate! (lst 'folders) "Projects")
  (check-not-false (member "Gamma.md" (labels (lst 'folders))))
  (activate! (lst 'folders) "Gamma.md")
  (check-equal? (current-path) (path->string gamma)))

(test-case "the Outline shows the open note's headings, nested, and a click moves the caret"
  (activate! (lst 'folders) "Alpha.md")
  (check-equal? (labels (lst 'outline)) '("Alpha" "Details"))
  (check-equal? (map caddr (rows-of (lst 'outline))) '(0 1) "Details is under Alpha")
  (activate! (lst 'outline) "Details")
  (define b ((ed 'current-buffer)))
  (define pos (car (((rm "buffer-caret.rkt") 'buffer-selection-or-false) b)))
  ;; on the heading's line (the Markdown view may keep the caret past the hidden "## ")
  (define before (substring (file->string alpha) 0 pos))
  (define line-start (let ([m (regexp-match-positions* #rx"\n" before)]) (if (null? m) 0 (cdr (last m)))))
  (check-true (string-prefix? (substring (file->string alpha) line-start) "## Details")))

(test-case "Recent lists the notes opened, the latest opened first; a click opens one"
  ;; Alpha was opened at launch; switching back to it later is not a new open
  (check-equal? (labels (lst 'recent)) '("Gamma.md" "Beta.md" "Alpha.md"))
  (click-row! (lst 'recent) "Gamma.md")
  (check-equal? (current-path) (path->string gamma)))

(test-case "Show Library hides the pane and gives the documents the room; again shows it"
  ((cmd 'run-command) 'toggle-library)
  (step!)
  (check-false ((slot 'sidebar-shown?)))
  (check-false ((el 'element-visible?) ((slot 'sidebar-pane))))
  ((cmd 'run-command) 'toggle-library)
  (step!)
  (check-true ((slot 'sidebar-shown?))))

(test-case "Copy Path puts the selected row's path on the clipboard"
  (select! (lst 'folders) "Beta.md")
  ((cmd 'run-command) 'copy-library-path)
  (check-equal? ((host 'clipboard-text)) (path->string beta)))

(test-case "New Folder and Rename take their names as arguments"
  (select! (lst 'folders) "Projects")
  ;; a refresh while the name is asked (the window coming back to the front) keeps the target
  (((rm "hook.rkt") 'run-hook) 'library-changed)
  ((cmd 'run-command) 'new-library-folder "Archive")
  (step!)
  (check-true (directory-exists? (build-path lib "Projects" "Archive")))
  (select! (lst 'folders) "Beta.md")
  ((cmd 'run-command) 'rename-library-item "Bravo.md")
  (step!)
  (check-true (file-exists? (build-path lib "Bravo.md")))
  (check-not-false (member "Bravo.md" (labels (lst 'folders))) "the tree follows the rename"))

(test-case "the right-click menu offers the Library's actions for the row"
  (select! (lst 'folders) "Alpha.md")
  (define m ((prop (lst 'folders) 'context-menu)))
  (define entries (((ra "controls/menu.rkt") 'menu-entries) m))
  (define names (for/list ([e (in-list entries)] #:unless (eq? e 'separator)) (((ra "controls/menu.rkt") 'menu-item-label) e)))
  (check-not-false (member "Rename…" names))
  (check-not-false (member "Copy Path" names)))

(test-case "Search Library finds a note by a word in it, and opens it at the match"
  ;; the index's worker reads the Library in the background
  (sleep 1)
  (step!)
  ;; the window: the picker, typed into, through the picker driver (a watchdog closes a stuck picker)
  (define picked 'none)
  (define run-picker ((in (build-path rackmac-dir 'up "tests")) "picker-driver.rkt"))
  ((run-picker 'run-picker)
   (lambda () ((cmd 'run-command) 'library-search) (step!))
   (lambda (p)
     (send p type! "zebra")
     (set! picked (send p get-row-count))
     (send p key! 'enter)))
  (check-true (and (number? picked) (>= picked 1)) "the rows came from the query")
  (check-equal? (current-path) (path->string gamma)))

(test-case "Open Recent asks for the file in the palette"
  ((cmd 'run-command) 'open-recent (path->string alpha))
  (step!)
  (check-equal? (current-path) (path->string alpha)))

(test-case "Show Start Screen covers the documents; opening a note hides it"
  (define (start n) ((rm "start-slot.rkt") n))
  ((cmd 'run-command) 'show-start-screen)
  (step!)
  (check-true ((start 'start-screen-shown?)))
  (activate! (lst 'folders) "Gamma.md")
  (check-false ((start 'start-screen-shown?)))
  (check-equal? (current-path) (path->string gamma)))

(test-case "a note reloaded from its file shows the file's text, and typing goes into it"
  (activate! (lst 'folders) "Gamma.md")
  (display-to-file "# Gamma\n\nChanged outside.\n" gamma #:exists 'truncate)
  (check-true (((rm "editor.rkt") 'reload-buffer!) ((ed 'current-buffer))))
  (step!)
  (check-true (string-contains? (text-shown) "Changed outside."))
  (((ra "root.rkt") 'root-key!) (root) 'key-down #\Q)
  (step!)
  (check-true (string-contains? (text-shown) "Q") "the key reached the reloaded document"))

(test-case "no racket/gui was loaded"
  (check-false (module-declared? 'racket/gui/base #f)))
