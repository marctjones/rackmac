#lang racket/base
;; Shared foundations, Track 0 (DESIGN.md §1, items 2 to 4 and 7): a Language may supply a codec
;; that loads a document from the file's bytes and saves it back as bytes; Languages are
;; recognized by `#:sniff` on the file's first bytes before anything decodes them; backups go
;; through the codec; buffer% is a `document<%>` with an edit version that anchors check; a
;; document can be read-only with a reason; one strikethrough painter serves every document, and
;; Markdown's ~~strike~~ now reaches it; one `author-name` setting. Files without a codec open,
;; save and recover exactly as before (the rest of the suite holds that).
;;
;; A stand-in Language keeps its file as "UPPER:" and the text upper-cased; another claims a
;; "ZIPX" file full of null bytes, as the .docx Language will claim a zip.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/string racket/list racket/gui/base
         "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/editor.rkt" "../rackmac/recovery.rkt"
         "../rackmac/document.rkt" "../rackmac/settings.rkt" "../rackmac/strike.rkt"
         "../rackmac/md-view.rkt" "../rackmac/md-strike.rkt" "../rackmac/lang-scribble.rkt")

(define dir (make-temporary-file "rackmac-codec~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define loads 0)
(define-mode upper-test-mode
  #:label "Upper (test)"
  #:sniff #px#"^UPPER:"
  #:codec (codec (lambda (doc bs)
                   (set! loads (add1 loads))
                   (send doc erase)
                   (send doc insert (string-downcase (bytes->string/utf-8 (subbytes bs 6)))))
                 (lambda (doc)
                   (bytes-append #"UPPER:" (string->bytes/utf-8 (string-upcase (send doc document-text)))))))

(define-mode zip-test-mode
  #:label "Zip (test)"
  #:sniff (lambda (head) (and (>= (bytes-length head) 4) (equal? (subbytes head 0 4) #"ZIPX")))
  #:codec (codec (lambda (doc bs) (send doc erase) (send doc insert (format "~a bytes" (bytes-length bs))))
                 (lambda (doc) #"ZIPX\0\0")))

;; Claims files by name only, the way the .docx Language claims *.docx.
(define-mode named-codec-test-mode
  #:label "Named (test)"
  #:files '("*.upr")
  #:codec (codec (lambda (doc bs) (send doc erase) (send doc insert "through the codec"))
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
  (define b (new-text%-tab! "opened"))
  (send b load-path! (write-file "opened.txt" #"UPPER:SOME WORDS"))
  (check-eq? (send b get-mode) 'upper-test-mode)
  (check-equal? (send b document-text) "some words")
  (check-equal? loads (add1 before) "loaded once")
  (check-false (send b is-modified?)))

(test-case "Save and Save As write the codec's bytes, not the editor's text"
  (define b (new-text%-tab! "u" #:mode 'upper-test-mode))
  (send b insert "hello")
  (check-equal? (send b file-bytes) #"UPPER:HELLO")
  (define p (build-path dir "u.txt"))
  (send b save-to! p)
  (check-equal? (file->bytes p) #"UPPER:HELLO")
  (check-false (send b is-modified?)))

(test-case "opening: a #lang first line still beats a codec Language that claims the name"
  (define b (new-text%-tab! "named"))
  (send b load-path! (write-file "manual.upr" #"#lang scribble/manual\n@title{Hi}\n"))
  (check-eq? (send b get-mode) 'scribble-mode)
  (check-equal? (send b document-text) "#lang scribble/manual\n@title{Hi}\n" "decoded and inserted, not loaded by the codec")
  (define c (new-text%-tab! "named2"))
  (send c load-path! (write-file "other.upr" #"anything"))
  (check-eq? (send c get-mode) 'named-codec-test-mode "without a #lang line the name decides")
  (check-equal? (send c document-text) "through the codec"))

(test-case "a file full of null bytes that a Language claims is not locked as binary"
  (define b (new-text%-tab! "z"))
  (send b load-path! (write-file "archive.bin" (bytes-append #"ZIPX" (make-bytes 100 0))))
  (check-eq? (send b get-mode) 'zip-test-mode)
  (check-equal? (send b document-text) "104 bytes")
  (check-false (send b read-only-reason))
  (check-false (send b is-locked?)))

(test-case "without a codec the file is the encoded text, as before"
  (define b (new-text%-tab! "plain"))
  (send b load-path! (write-file "plain.txt" #"caf\351 au lait\r\n"))   ; Latin-1, CRLF
  (check-eq? (send b get-mode) 'text-mode)
  (check-equal? (send b document-text) "café au lait\n")
  (check-equal? (send b file-bytes) #"caf\351 au lait\r\n" "the file's own encoding and line endings"))

;; ---- item 2: recovery through the codec -----------------------------------------------------

(define (restore-all!)
  (parameterize ([recovery-decide! (lambda (snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
    (recover-on-launch!)))

(test-case "a backup of a codec document holds the save half's bytes and comes back through the load half"
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
  (define b (new-text%-tab! "backup" #:mode 'upper-test-mode))
  (send b insert "unsaved words")
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (check-equal? (snapshot-text (findf (lambda (s) (equal? (snapshot-id s) id)) (list-snapshots)))
                #"UPPER:UNSAVED WORDS")
  (kill-buffer! b)                           ; as after a crash
  (define before loads)
  (restore-all!)
  (define r (findf (lambda (x) (and (eq? (send x get-mode) 'upper-test-mode) (send x is-modified?))) (all-buffers)))
  (check-not-false r)
  (check-equal? (send r document-text) "unsaved words")
  (check-equal? loads (add1 before) "restored through the codec's load half"))

(test-case "a backup of a text document still holds its text"
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
  (define b (new-text%-tab! "notes.md" #:mode 'markdown-mode))
  (send b insert "plain words")
  (snapshot-buffer! b)
  (check-equal? (snapshot-text (car (list-snapshots))) "plain words")
  (delete-snapshot! (buffer-recovery-id b)))

;; ---- items 3 and 4: document<%>, the edit version, anchors ----------------------------------

(test-case "buffer% is a document<%>"
  (define b (new-text%-tab! "d"))
  (check-true (is-a? b document<%>))
  (check-not-exn (lambda () (send b take-focus!)) "no canvas: nothing to focus, no error"))

(test-case "every edit bumps the version; styling and decoration swaps do not; anchors go stale"
  (define b (new-text%-tab! "v"))
  (define v0 (send b edit-version))
  (send b insert "abc")
  (check-true (> (send b edit-version) v0))
  (define a (make-anchor b '(0 . 3)))
  (check-false (anchor-stale? a))
  (define v1 (send b edit-version))
  (send b change-style (make-object style-delta% 'change-bold) 0 3)
  (check-equal? (send b edit-version) v1 "styling is not an edit")
  (send b call-as-decoration (lambda () (send b insert "x" 3) (send b delete 3 4)))
  (check-equal? (send b edit-version) v1 "a decoration swap is not an edit")
  (send b delete 0 1)
  (check-true (anchor-stale? a) "an edit since the anchor was made"))

;; ---- item 7: read-only with a reason, strikethrough, sub/superscript, author-name -----------

(test-case "a binary file opens read-only, and says why"
  (define b (new-text%-tab! "bin"))
  (send b load-path! (write-file "blob.dat" (bytes 1 2 0 3 4)))
  (check-true (string? (send b read-only-reason)))
  (check-true (send b is-locked?)))

(test-case "read-only with a reason locks; write access for a Language restores the lock"
  (define b (new-text%-tab! "ro"))
  (send b insert "fixed")
  (send b set-read-only! "Shown for review only.")
  (check-equal? (send b read-only-reason) "Shown for review only.")
  (send b insert "typed " 0)
  (check-equal? (send b document-text) "fixed" "locked")
  (send b call-with-write-access (lambda () (send b insert "re-rendered " 0)))
  (check-equal? (send b document-text) "re-rendered fixed")
  (check-true (send b is-locked?) "locked again")
  (send b set-read-only! #f)
  (check-false (send b is-locked?)))

(define (laid-out-note text)
  (define b (new-text%-tab! "strike.md" #:mode 'markdown-mode))
  (send b insert text)
  (set-markdown-view! b 'formatted)
  (define fr (new frame% [label "strike"] [width 600] [height 400]))   ; never shown
  (new editor-canvas% [parent fr] [editor b])
  (send fr reflow-container)
  b)

(test-case "Markdown's ~~strike~~ reaches the shared painter: the words, not the tildes"
  (define b (laid-out-note "keep ~~gone words~~ keep\n"))
  (define ranges (markdown-strike-ranges b 0 (send b last-position)))
  (check-equal? (for/list ([r ranges]) (send b get-text (car r) (cdr r))) '("gone words"))
  (set-markdown-view! b 'source)
  (check-equal? (markdown-strike-ranges b 0 (send b last-position)) '() "the Source view shows only the tildes"))

(test-case "a struck range that wraps is drawn as one segment per line"
  (define b (laid-out-note (string-append "~~" (string-join (for/list ([i 60]) "word") " ") "~~\n")))
  (define r (car (markdown-strike-ranges b 0 (send b last-position))))
  (define segs (strike-segments b (car r) (cdr r)))
  (check-true (> (length segs) 1) "the range wraps onto more than one line")
  (check-true (for/and ([s segs]) (< (car s) (cadr s))) "each segment runs left to right")
  (check-equal? (length (remove-duplicates (map caddr segs))) (length segs) "each on its own line"))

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
