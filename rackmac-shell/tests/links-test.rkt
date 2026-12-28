#lang racket/base
;; Links in a note (rackmac #977, #862): each opens what a person means by it, from the command and from a click with Mod, and none starts a
;; program, asks the network, or goes somewhere else than it says without being asked about first.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path racket/string
         (only-in "../../rally/rally/editor.rkt" selection-cursor selection-main sel-range-from text-view-range-rects text-view?)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-descendants shortcut-mod)
         (only-in "../../rally/rally/draw.rkt" rect-h rect-w rect-x rect-y)
         (only-in "../../rally/rally/main.rkt" window-content window-root)
         (only-in "../../rally/rally/test.rkt" root-pointer! window-run-frame!)
         (only-in "../../rally/rally/platform/files.rkt" test-files-calls)
         "../../rackmac-kernel/main.rkt" "../date-words.rkt" "../files.rkt" "../links.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)

;; What the system was told to do while body ran, without the watching.
(define-syntax-rule (told body ...)
  (let ([before (length (test-files-calls system))])
    body ...
    (turns)
    (filter (lambda (c) (memq (car c) '(open-url open-file reveal!))) (drop (test-files-calls system) before))))
(define (real path) (simple-form-path path))

(define note (put! "links.md" ""))
(define view #f)
;; The note has this text, with the caret at the first link's words.
(define (write-note! text)
  (close-all!)
  (put! "links.md" text)
  (set! view (open-file! note))
  (update-view! view #:selection (selection-cursor (add1 (caar (regexp-match-positions #rx"\\[|http" text))))))
(define (open-first!) (run! view 'open-link))
(define (opened-by text) (write-note! text) (told (open-first!)))
(define (warned? rx) (and (ormap (lambda (m) (regexp-match? rx m)) (messages)) #t))

;; ---- where a target leads ---------------------------------------------------------------------------------

(define unix-note (string->path "/Users/jo/Notes/a.md"))
(define (kind target [document unix-note]) (first (link-place target document 'macosx)))
(unless (eq? (system-type) 'windows)
  (test-case "a target is an address, a heading, a path beside the document, or refused"
    (check-equal? (link-place "https://example.com/a" unix-note) '(web "https://example.com/a"))
    (check-equal? (link-place "MAILTO:jo@example.com" unix-note) '(web "MAILTO:jo@example.com"))
    (check-equal? (link-place "#what-is-left" unix-note) '(heading "what-is-left"))
    (check-equal? (link-place "Old/b%20c.md#Part%201" unix-note) (list 'path (string->path "/Users/jo/Notes/Old/b c.md") "Part 1"))
    (check-equal? (link-place "../x.pdf" unix-note) (list 'path (string->path "/Users/jo/x.pdf") #f))
    (check-equal? (link-place "file:///Users/jo/x.pdf" unix-note) (list 'path (string->path "/Users/jo/x.pdf") #f)))
  (test-case "~ is the person's own folder, wherever the document is"
    (define home (find-system-path 'home-dir))
    (for ([document (list unix-note (string->path "/Volumes/Stick/a.md") #f)])
      (check-equal? (link-place "~/Papers/x%20y.pdf#Part" document) (list 'path (simplify-path (build-path home "Papers" "x y.pdf") #f) "Part")))
    (check-equal? (link-place "~//server/x.pdf" unix-note) (list 'path (simplify-path (build-path home "server" "x.pdf") #f) #f))
    (check-equal? (link-place "./~/x.pdf" unix-note) (list 'path (string->path "/Users/jo/Notes/~/x.pdf") #f) "a folder that is named ~")
    (check-equal? (link-place "~old.md" unix-note) (list 'path (string->path "/Users/jo/Notes/~old.md") #f))
    (define up (string-append* (for/list ([_ (in-list (explode-path home))]) "../")))
    (check-equal? (kind (string-append "~/" up "Volumes/Stick/x.pdf")) 'refused))
  (test-case "the network, another disk and other kinds of address are refused by their name alone"
    (for ([target '("//server/share/x.pdf" "\\\\server\\share\\x.pdf" "%5C%5Cserver%5Cshare%5Cx.pdf" "file://server/share/x.pdf" "/Volumes/Stick/x.pdf"
                    "/net/server/x.pdf" "../../../Volumes/Stick/x.pdf" "/run/media/jo/stick/x.pdf" "javascript:alert(1)" "ssh://example.com" "vscode://file/x"
                    "https://a b" "" "a%00b")])
      (check-equal? (kind target) 'refused target))
    (check-equal? (kind "x.pdf" #f) 'refused "a document without a file has no folder"))
  (test-case "a document on another disk has links on that disk"
    (define there (string->path "/Volumes/Stick/a.md"))
    (check-equal? (kind "b.pdf" there) 'path)
    (check-equal? (kind "/Volumes/Other/b.pdf" there) 'refused)
    (check-equal? (kind "/Users/jo/b.pdf" there) 'refused)))

(test-case "words that are another address than the link's"
  (for ([pair '(("https://bank.com" "https://thief.com") ("bank.com" "https://thief.com") ("www.bank.com/login" "https://bank.com.thief.com/login")
                ("jo@example.com" "mailto:al@example.com") ("https://bank.com" "invoice.pdf") ("http://bank.com" "https://bank.com@thief.com"))])
    (check-true (says-another-address? (first pair) (second pair)) (first pair)))
  (for ([pair '(("our bank" "https://bank.com") ("bank.com" "https://www.bank.com/") ("https://bank.com/" "https://bank.com") ("jo@example.com" "mailto:jo@example.com")
                ("other.md" "other.md") ("other.md" "Old/other.md"))])
    (check-false (says-another-address? (first pair) (second pair)) (first pair))))

;; ---- opening ------------------------------------------------------------------------------------------------

(test-case "a web address goes to the browser, and one that says it is another is asked about first"
  (check-equal? (opened-by "See [the page](https://example.com/a).") '((open-url "https://example.com/a")))
  (check-equal? (opened-by "See https://example.com/b now.") '((open-url "https://example.com/b")))
  (check-equal? (answering "Cancel" (opened-by "[https://bank.com](https://thief.com)")) '())
  (check-regexp-match #rx"bank.com" (first asked))
  (check-equal? (answering "Open" (opened-by "[https://bank.com](https://thief.com)")) '((open-url "https://thief.com"))))

(test-case "a link to a note opens it here, at the heading that it names"
  (put! "other.md" "# One\n\ntext\n\n## What is left?\n\nmore\n")
  (for ([link '("[there](other.md#what-is-left)" "[[other#What is left?]]")])
    (check-equal? (opened-by link) '() link)
    (define there (view-of-file (real (file "other.md"))))
    (check-true (and there #t) link)
    (until "the caret to be at the heading"
           (lambda () (= (sel-range-from (selection-main (view-state-selection (view-of (current-workspace) there)))) 13)))))

(test-case "a heading of the same note, and one that is not there"
  (write-note! "[down](#the-end)\n\n# Start\n\n# The End\n")
  (open-first!)
  (until "the caret to be at the heading"
         (lambda () (= (sel-range-from (selection-main (view-state-selection (view-of (current-workspace) view)))) 27)))
  (write-note! "[down](#nowhere)\n\n# Start\n")
  (open-first!)
  (until "what is wrong to be said" (lambda () (warned? #rx"no heading \u201Cnowhere"))))

(test-case "a note that is not there is made when the person says so"
  (define new (file "new note.md"))
  (answering "Cancel" (opened-by "[[new note]]"))
  (check-false (file-exists? new))
  (answering "Make Note" (opened-by "[[new note]]"))
  (check-true (file-exists? new))
  (check-true (and (view-of-file (real new)) #t)))

(test-case "a document opens with the system"
  (define pdf (put! "report.pdf" "%PDF-1.7"))
  (check-equal? (opened-by "[report](report.pdf)") (list (list 'open-file (real pdf)))))

(test-case "a program, a script, and whatever is not known to be a document are shown in their folder and not opened"
  (for ([name '("setup.exe" "tidy.command" "do.sh" "run.bat" "open.lnk" "page.html" "macro.docm" "old.doc" "tool" "x.scpt" "a.workflow" "x.pdf.exe")])
    (define at (put! name "#!/bin/sh\necho no\n"))
    (check-equal? (opened-by (format "[look](~a)" name)) (list (list 'reveal! (real at))) name)))
(unless (eq? (system-type) 'windows)
  (test-case "a script that is named as a document is not opened either"
    (define at (put! "letter.pdf" "#!/bin/sh\necho no\n"))
    (file-or-directory-permissions at #o755)
    (check-equal? (opened-by "[letter](letter.pdf)") (list (list 'reveal! (real at)))))
  (test-case "nor is a document's name that stands for another file"
    (define at (file "stands-for.pdf"))
    (make-file-or-directory-link (put! "real-page.html" "<p>") at)
    (check-equal? (map car (opened-by "[look](stands-for.pdf)")) '(reveal!))))

(test-case "a place on the network is not even looked at"
  (for ([target '("\\\\\\\\server\\\\share\\\\x.pdf" "//server/share/x.pdf" "file://server/share/x.pdf")])
    (check-equal? (opened-by (format "[x](~a)" target)) '() target))
  (check-true (warned? #rx"another computer")))

;; ---- the click ------------------------------------------------------------------------------------------------

(define shell (open-shell!))
;; The text on the screen, once the note's look is worked out: until then its marks show, and all is somewhere else.
(define (text-shown)
  (until "the note's look" (lambda () (hash-ref (document-record-derived (view-record (current-workspace) view)) 'markdown-look #f)))
  (turns)
  (window-run-frame! shell)
  (findf text-view? (element-descendants (window-content shell))))
;; Presses the pointer so far to the right of the middle of what shows for [from, to).
(define (click-on! text from to #:mods [mods '()] #:clicks [clicks 1] #:right [right 0])
  (define words (first (text-view-range-rects text from to)))
  (define its (element-absolute-bounds text))
  (for* ([click (in-range 1 (add1 clicks))] [type (in-list '(pointer-move pointer-down pointer-up))])
    (root-pointer! (window-root shell) type (+ (rect-x its) (rect-x words) (/ (rect-w words) 2) right) (+ (rect-y its) (rect-y words) (/ (rect-h words) 2))
                   #:mods mods #:clicks click))
  (turns))

(test-case "a click opens a link only with Mod, and only on its words"
  (write-note! "[the page](https://example.com/a) and more")
  (define text (text-shown))
  (define mod (list (shortcut-mod)))
  (check-equal? (told (click-on! text 0 33)) '())
  (check-equal? (told (click-on! text 0 33 #:mods mod)) '((open-url "https://example.com/a")))
  (check-equal? (told (click-on! text 0 33 #:mods mod #:right 300)) '())
  (close-all!))

(test-case "a click on the box of a task ticks it, and one beside it does not"
  (write-note! "- [ ] milk\n- [x] tea\n")
  (define text (text-shown))
  (define (caret) (sel-range-from (selection-main (view-state-selection (view-of (current-workspace) view)))))
  (click-on! text 0 5)
  (check-equal? (text-in view) (format "- [x] milk done ~a\n- [x] tea\n" (today)))
  (check-equal? (caret) 5)
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "- [ ] milk\n- [x] tea\n")
  (click-on! text 11 16)
  (check-equal? (text-in view) "- [ ] milk\n- [ ] tea\n")
  (click-on! text 6 10)
  (check-equal? (text-in view) "- [ ] milk\n- [ ] tea\n" "its words only take the caret")
  (click-on! text 11 16 #:clicks 2)
  (check-equal? (text-in view) "- [ ] milk\n- [ ] tea\n" "twice is there and back")
  (check-equal? (caret) 16)
  (update-view! view #:selection (selection-cursor 0))
  (check-equal? (run! view 'open-link) 'not-applicable "a box is no link")
  (close-all!))

(test-case "in the source a click among the characters of a box puts the caret there"
  (write-note! "- [ ] milk\n")
  (run! view 'show-markdown-source)
  (define text (text-shown))
  (click-on! text 2 5)
  (check-equal? (text-in view) "- [ ] milk\n")
  (close-all!))
