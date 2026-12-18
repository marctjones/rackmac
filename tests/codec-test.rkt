#lang racket/base
;; Shared foundations, Track 0 (DESIGN.md §1, items 2 to 4 and 7): a Language may supply a codec
;; that loads a document from the file's bytes and saves it back as bytes; Languages are
;; recognized by `#:sniff` on the file's first bytes before anything decodes them; backups go
;; through the codec; a tab is a `document<%>` with an edit version that anchors check; a
;; document can be read-only with a reason; one `author-name` setting. Files without a codec open,
;; save and recover exactly as before (the rest of the suite holds that).
;;
;; NOTE: the stand-in codecs below fill the tab with `engine-load!` (lang-plain-text.rkt, internal) and read
;; it with `buffer-text`. That is not the codec contract an extension writes against (`codec` in
;; rackmac/api: load and save take the tab as `doc`, and the old way to fill it is `send doc erase` and
;; `send doc insert`, text% methods), so these cases do not cover that contract: see the gap case
;; "an extension's codec fills the tab through the contract" below.
;;
;; A stand-in Language keeps its file as "UPPER:" and the text upper-cased; another claims a
;; "ZIPX" file full of null bytes, as the .docx Language will claim a zip.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/string racket/list racket/gui/base
         "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/editor.rkt" "../rackmac/recovery.rkt"
         "../rackmac/document.rkt" "../rackmac/settings.rkt" "../rackmac/strike.rkt"
         "../rackmac/lang-scribble.rkt"
         "engine-test-language.rkt"
         (only-in "../rackmac/lang-plain-text.rkt" engine-load!)
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? replace-range! register-decoration-set! set-buffer-decorations!)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text) (only-in "../rackmac/document-view.rkt" buffer-document detach-document!)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/view.rkt" text-view%)
         (only-in "../rackmac/lang-engines.rkt") (only-in "../rackmac/ui/tokens.rkt" token))

(define dir (make-temporary-file "rackmac-codec~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define loads 0)
(define-mode upper-test-mode
  #:label "Upper (test)"
  #:sniff #px#"^UPPER:"
  #:codec (codec (lambda (doc bs)
                   (set! loads (add1 loads))
                   (engine-load! doc (string->bytes/utf-8 (string-downcase (bytes->string/utf-8 (subbytes bs 6))))))
                 (lambda (doc)
                   (bytes-append #"UPPER:" (string->bytes/utf-8 (string-upcase (buffer-text doc)))))))

(define-mode zip-test-mode
  #:label "Zip (test)"
  #:sniff (lambda (head) (and (>= (bytes-length head) 4) (equal? (subbytes head 0 4) #"ZIPX")))
  #:codec (codec (lambda (doc bs) (engine-load! doc (string->bytes/utf-8 (format "~a bytes" (bytes-length bs)))))
                 (lambda (doc) #"ZIPX\0\0")))

;; A codec whose load half takes the tab's document off, as the table and .docx codecs do, then fails.
(define-mode broken-test-mode
  #:label "Broken (test)"
  #:sniff #px#"^BROKEN:"
  #:codec (codec (lambda (doc bs) (detach-document! doc) (error 'broken-test-mode "the load half failed"))
                 (lambda (doc) #"BROKEN:")))

;; Claims files by name only, the way the .docx Language claims *.docx.
(define-mode named-codec-test-mode
  #:label "Named (test)"
  #:files '("*.upr")
  #:codec (codec (lambda (doc bs) (engine-load! doc #"through the codec"))
                 (lambda (doc) #"")))

(define (write-file name bs)
  (define p (build-path dir name))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes bs o)))
  p)

;; ---- item 2: the codec and sniffing ---------------------------------------------------------

(test-case "a Language is recognized by its file's first bytes, after #lang lines, before names"
  (check-eq? (mode-for-path (build-path dir "x.txt") #f #"UPPER:ABC") 'upper-test-mode)
  (check-eq? (mode-for-path (build-path dir "x.md") #f #"UPPER:ABC") 'upper-test-mode "bytes outrank the name")
  (check-eq? (mode-for-path (build-path dir "x.md") #f #"plain") 'markdown-mode)
  (check-eq? (mode-for-path (build-path dir "x.md")) 'markdown-mode "callers without the file still work")
  (check-eq? (mode-for-path (build-path dir "x.txt") "#lang scribble/manual" #"UPPER:") 'scribble-mode
             "a #lang first line still comes first"))

(test-case "opening hands the codec the file's bytes; the editor never holds them raw"
  (define before loads)
  (define b (new-buffer! "opened"))
  (send b load-path! (write-file "opened.txt" #"UPPER:SOME WORDS"))
  (check-eq? (send b get-mode) 'upper-test-mode)
  (check-equal? (buffer-text b) "some words")
  (check-equal? loads (add1 before) "loaded once")
  (check-false (send b is-modified?)))

(test-case "Save and Save As write the codec's bytes, not the editor's text"
  (define b (new-buffer! "u"))
  (send b load-path! (write-file "u0.txt" #"UPPER:"))
  (check-eq? (send b get-mode) 'upper-test-mode)
  (replace-range! 0 0 "hello" b)
  (check-equal? (send b file-bytes) #"UPPER:HELLO")
  (define p (build-path dir "u.txt"))
  (send b save-to! p)
  (check-equal? (file->bytes p) #"UPPER:HELLO")
  (check-false (send b is-modified?)))

(test-case "opening: a #lang first line still beats a codec Language that claims the name"
  (define b (new-buffer! "named"))
  (send b load-path! (write-file "manual.upr" #"#lang scribble/manual\n@title{Hi}\n"))
  (check-eq? (send b get-mode) 'scribble-engine-mode)
  (check-equal? (buffer-text b) "#lang scribble/manual\n@title{Hi}\n" "decoded and inserted, not loaded by the codec")
  (define c (new-buffer! "named2"))
  (send c load-path! (write-file "other.upr" #"anything"))
  (check-eq? (send c get-mode) 'named-codec-test-mode "without a #lang line the name decides")
  (check-equal? (buffer-text c) "through the codec"))

(test-case "a file full of null bytes that a Language claims is not locked as binary"
  (define b (new-buffer! "z"))
  (send b load-path! (write-file "archive.bin" (bytes-append #"ZIPX" (make-bytes 100 0))))
  (check-eq? (send b get-mode) 'zip-test-mode)
  (check-equal? (buffer-text b) "104 bytes")
  (check-false (send b read-only-reason))
  (check-true (replace-range! 0 0 "edited " b) "the text takes an edit")
  (check-equal? (buffer-text b) "edited 104 bytes"))

(test-case "without a codec the file is the encoded text, as before"
  (define b (new-buffer! "plain"))
  (send b load-path! (write-file "plain.txt" #"caf\351 au lait\r\n"))   ; Latin-1, CRLF
  (check-eq? (send b get-mode) 'plain-text-engine-mode)
  (check-equal? (buffer-text b) "café au lait\n")
  (check-equal? (send b file-bytes) #"caf\351 au lait\r\n" "the file's own encoding and line endings"))

;; ---- item 2: recovery through the codec -----------------------------------------------------

;; Docling's own backup (the save half's bytes, restored through the load half) is docling-view-test's
;; "a backup of a Docling document holds its JSON"; the stand-in Language here is the gap below.
(gap-test-case "a backup of a codec document holds the save half's bytes and comes back through the load half"
  "recovery.rkt's engine-capture snapshots the engine state's text (backup-source), not the codec's bytes, and restore-snapshot! raises \"no way to restore a backup into a ~a tab\" for an engine Language with no registered restorer: a codec Language in the engine has no backup of its bytes"
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
  (define b (new-buffer! "backup"))
  (send b load-path! (write-file "backup.txt" #"UPPER:"))
  (replace-range! 0 0 "unsaved words" b)
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (check-equal? (snapshot-text (findf (lambda (s) (equal? (snapshot-id s) id)) (list-snapshots)))
                #"UPPER:UNSAVED WORDS")
  (kill-buffer! b)                           ; as after a crash
  (define before loads)
  (parameterize ([recovery-decide! (lambda (snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
    (recover-on-launch!))
  (define r (findf (lambda (x) (and (eq? (send x get-mode) 'upper-test-mode) (send x is-modified?))) (all-buffers)))
  (check-not-false r)
  (check-equal? (buffer-text r) "unsaved words")
  (check-equal? loads (add1 before) "restored through the codec's load half"))

(gap-test-case "an extension's codec fills the tab through the contract"
  "a codec's load half is handed the tab and fills it with text% methods (send doc erase, send doc insert); the engine has no equivalent in the contract (rackmac/api codec): the extension API needs an engine form, then these stand-ins should use it and not engine-load!"
  (define-mode contract-test-mode
    #:label "Contract (test)" #:sniff #px#"^CONTRACT:"
    #:codec (codec (lambda (doc bs) (send doc erase) (send doc insert (bytes->string/utf-8 (subbytes bs 9))))
                   (lambda (doc) (bytes-append #"CONTRACT:" (string->bytes/utf-8 (buffer-text doc))))))
  (engine-test-language! 'contract-test-mode)
  (define b (new-engine-buffer! "contract" #:mode 'contract-test-mode))   ; an engine tab: the text% would work
  (send b load-path! (write-file "contract.txt" #"CONTRACT:words"))
  (check-true (text-engine-buffer? b))
  (check-equal? (buffer-text b) "words"))

(test-case "a backup of a text document still holds its text"
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
  (define b (new-buffer! "notes.md" #:mode 'markdown-mode #:text "plain words"))
  (snapshot-buffer! b)
  (check-equal? (snapshot-text (car (list-snapshots))) "plain words")
  (delete-snapshot! (buffer-recovery-id b)))

;; ---- items 3 and 4: document<%>, the edit version, anchors ----------------------------------

(test-case "a tab's document is a document<%> (the tab itself is not one)"
  (define b (new-buffer! "d"))
  (check-true (is-a? (buffer-document b) document<%>))
  (check-false (is-a? b document<%>))
  (check-not-exn (lambda () (send (buffer-document b) take-focus!)) "no canvas: nothing to focus, no error"))

(test-case "every edit bumps the version; an edit since an anchor was made makes it stale"
  (define b (new-buffer! "v"))
  (define d (engine-document-of b))               ; the document owns the version, not the tab
  (define v0 (send d edit-version))
  (replace-range! 0 0 "abc" b)
  (check-true (> (send d edit-version) v0))
  (define a (make-anchor d '(0 . 3)))
  (check-false (anchor-stale? a))
  (define v1 (send d edit-version))
  (register-decoration-set! 'codec-test-wash)
  (set-buffer-decorations! 'codec-test-wash '((0 . 2)) b)
  (check-equal? (send d edit-version) v1 "a decoration is not an edit")
  (check-false (anchor-stale? a) "so the anchor holds")
  (replace-range! 0 1 "" b)
  (check-true (anchor-stale? a) "an edit since the anchor was made"))

;; ---- item 7: read-only with a reason, sub/superscript, author-name -----------

;; K2 review, finding 4: load-path! took the old document off before the codec ran, so a codec (or
;; a Language's #:on-enable) that raised left the tab with no document at all.
(test-case "a codec that fails leaves the tab its old document and Language, on a reload and a restore"
  (define p (write-file "kept.txt" #"kept words"))
  (define b (open-file! p))
  (define mode (send b get-mode))
  (write-file "kept.txt" #"BROKEN:new")
  (check-exn #rx"the load half failed" (lambda () (send b load-path! p)))
  (check-not-false (buffer-document b) "the tab still has a document")
  (check-equal? (buffer-text b) "kept words")
  (check-eq? (send b get-mode) mode "and its Language")
  (check-false (send b loading-file?))
  (kill-buffer! b)
  (define b2 (new-buffer! "restore" #:text "before the restore"))
  (send b2 set-mode! 'broken-test-mode)
  (check-exn #rx"the load half failed" (lambda () (send b2 restore-backup! #"BROKEN:x")))
  (check-not-false (buffer-document b2))
  (check-equal? (buffer-text b2) "before the restore")
  (kill-buffer! b2))

(test-case "a binary file is not loaded: the tab says Rackmac can't open it (the owner's answer, wave 3)"
  (define b (new-buffer! "bin"))
  (check-exn #rx"can't open" (lambda () (send b load-path! (write-file "blob.dat" (bytes 1 2 0 3 4)))))
  (check-false (send b get-path) "the tab does not take the file"))

(test-case "read-only with a reason refuses edits; clearing it lets them through"
  (define b (new-buffer! "ro" #:text "fixed"))
  (send b set-read-only! "Shown for review only.")
  (check-equal? (send b read-only-reason) "Shown for review only.")
  (check-false (replace-range! 0 0 "typed " b) "refused")
  (check-equal? (buffer-text b) "fixed" "locked")
  (send b set-read-only! #f)
  (check-true (replace-range! 0 0 "typed " b))
  (check-equal? (buffer-text b) "typed fixed"))
;; (A Language re-rendering a read-only document sets its text with set-buffer-text!, which makes a
;; read-only page; the seam's engine test holds that.)

;; Markdown's ~~strike~~ reaching the painter, in the formatted view and drawn one segment per line
;; when it wraps, is the engine's: text-engine-f1-styles-test ("~~ strikes its text in the text's
;; ink, not its tildes") holds the marks, md-engine-commands-test the toggling.

(test-case "sub- and superscript: smaller, against the bottom or top of the line"
  (define sup (script-delta 'super))
  (define sub (script-delta 'sub))
  (check-equal? (send sup get-size-mult) 0.75)
  (check-equal? (send sup get-alignment-on) 'top)
  (check-equal? (send sub get-alignment-on) 'bottom))

(test-case "one author-name setting, empty until the person fills it in"
  (check-equal? (setting-ref 'author-name) "")
  (setting-set! 'author-name "J. Roe")
  (check-equal? (setting-ref 'author-name) "J. Roe")
  (setting-set! 'author-name ""))

;; Markdown's ~~strike~~ is drawn by the engine view as a mark per row (view.rkt's paint-underlines!), so
;; a struck range that wraps is struck on each of its rows: the pixels, read back from the frame. (The
;; words-not-tildes half is text-engine-f1-styles-test "~~ strikes its text...".)
(define (struck-rows-of text)
  (define p (make-temporary-file "strike-~a.md"))
  (display-to-file text p #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (define fr (new frame% [label "strike"]))
  (define v (new text-view% [parent fr] [doc (send (engine-document-of b) get-shared-doc)] [prose? #t]
                 [decorated? #t] [fixed-size (cons 320 400)]))
  (send v set-caret! (string-length (buffer-text b)))      ; the caret away from the first row, so the range is not revealed
  (define img (send v render-frame 320 400 1.0))
  (define w 320) (define h 400)
  (define px (make-bytes (* 4 w h))) (send img get-argb-pixels 0 0 w h px)
  (define ink (token 'text))
  (define (ink? x y)
    (define i (* 4 (+ x (* y w))))
    (and (= (bytes-ref px (+ i 1)) (send ink red)) (= (bytes-ref px (+ i 2)) (send ink green))
         (= (bytes-ref px (+ i 3)) (send ink blue))))
  ;; a row y holds a strike line when 30 ink pixels run side by side there: letters never do
  (define (long-run? y)
    (let loop ([x 0] [run 0])
      (cond [(>= run 30) #t] [(>= x w) #f]
            [(ink? x y) (loop (add1 x) (add1 run))]
            [else (loop (add1 x) 0)])))
  (for/list ([y h] #:when (long-run? y)) y))

(define words (string-join (for/list ([i 60]) "word") " "))
(test-case "a struck range that wraps is struck on every line it covers"
  (define rows (struck-rows-of (string-append "~~" words "~~\n")))
  (check-true (>= (length rows) 2) (format "a line through each of the wrapped rows: ~a" rows))
  (check-equal? (struck-rows-of (string-append words "\n")) '() "the same words unstruck have no such line"))
