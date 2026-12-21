#lang racket/base
;; Wiki links (#304 wiki-links): which notes a [[Title]] names (title, file name, any case; two
;; notes asks), what `[[` offers, how a link reads after export, and the typing and ⌘-click paths
;; through a note, with the questions answered by parameters.
(require "headless-host.rkt")  ; first: the Library posts to Rally's host (call-soon), headless here
(require "no-front.rkt")       ; GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string
         "../rackmac/ext/library/index.rkt" "../rackmac/ext/library/wiki.rkt" "../rackmac/ext/library/wiki-ui.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/frame.rkt" "../rackmac/editor.rkt"
         "../rackmac/settings.rkt" "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-links-open.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text replace-range! set-buffer-selection! buffer-selection-start buffer-length)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/ext/markdown/md-engine-inline.rkt" engine-follow-link!)
         (only-in "../rally/host/window.rkt" run-host-step!))

;; Run both event loops for about `ms`: the frame's (racket/gui, until #795 ports this test to Rally's
;; host) and Rally's, where the Library's call-soon runs.
(define (pump! [ms 20])
  (define until (+ (current-inexact-milliseconds) ms))
  (let loop ()
    (yield (alarm-evt (+ (current-inexact-milliseconds) 2)))
    (run-host-step! #:timeout 0)
    (when (< (current-inexact-milliseconds) until) (loop))))

(define f (make-main-frame))
(send f reflow-container)

(define dir (make-temporary-file "rackmac-wiki~a" 'directory))
(define (write! rel s)
  (define p (build-path dir rel))
  (make-directory* (let-values ([(b n d) (split-path p)]) b))
  (display-to-file s p #:exists 'truncate))
(write! "Smith Matter.md" "# Smith matter\n\nSee [[Engagement Letter]].\n")
(write! "Engagement Letter.md" "---\ntitle: Engagement letter\n---\ntext\n")
(write! "Memo.md" "# Budget\n")
(write! "Other/Memo.md" "# Budget\n")
(write! "Plain.txt" "plain\n")

(void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-home~a" 'directory))))
(setting-set! 'library-folders (list (path->string dir)))
(enable-library-index! #:file 'memory)         ; the app's index, which the picker and ⌘-click ask
(check-true (library-index-wait!))
(define idx (current-library-index))
(define (names ns) (sort (map (lambda (n) (path->string (let-values ([(b nm d) (split-path (index-note-path n))]) nm))) ns) string<?))

(test-case "a target names the note by title, file name or stem, in any case"
  (check-equal? (names (wiki-matches "[[engagement LETTER]]" #:index idx)) '("Engagement Letter.md") "title")
  (check-equal? (names (wiki-matches "[[Smith Matter]]" #:index idx)) '("Smith Matter.md") "stem, title differs")
  (check-equal? (names (wiki-matches "[[Smith Matter.md]]" #:index idx)) '("Smith Matter.md") "file name")
  (check-equal? (names (wiki-matches "[[Engagement Letter#Terms|the letter]]" #:index idx)) '("Engagement Letter.md")
                "heading and alias are not part of the name")
  (check-equal? (names (wiki-matches "[[Budget]]" #:index idx)) '("Memo.md" "Memo.md") "two notes: ambiguous")
  (check-equal? (wiki-matches "[[Nobody]]" #:index idx) '()))

(test-case "[[ offers Markdown notes, those starting with what was typed first"
  (check-equal? (names (wiki-completions "" #:index idx)) '("Engagement Letter.md" "Memo.md" "Memo.md" "Smith Matter.md"))
  (check-equal? (names (wiki-completions "mat" #:index idx)) '("Smith Matter.md") "inside the title")
  (check-equal? (names (wiki-completions "eng" #:index idx)) '("Engagement Letter.md"))
  (check-equal? (map index-note-title (wiki-completions "m" #:index idx)) '("Budget" "Budget" "Engagement letter" "Smith matter") "file-name prefix first, then the rest"))

(test-case "what goes between the brackets resolves to the note: the title, else the file name"
  (define smith (car (wiki-completions "smith" #:index idx)))
  (check-equal? (wiki-insert-text smith #:index idx) "Smith matter")
  (check-equal? (names (wiki-matches (wiki-insert-text smith #:index idx) #:index idx)) '("Smith Matter.md"))
  (define memo (car (wiki-completions "memo" #:index idx)))
  (check-equal? (wiki-insert-text memo #:index idx) "Memo" "the title is shared, so the file name"))

(test-case "export: a link reads as its words; code is left alone"
  (check-equal? (rewrite-wiki-links "See [[Engagement Letter]] and [[Memo|the memo]] and [[Memo#Terms]].\n")
                "See Engagement Letter and the memo and Memo.\n")
  (check-equal? (rewrite-wiki-links "Code `[[x]]` and\n```\n[[y]]\n```\nthen [[z]]\n")
                "Code `[[x]]` and\n```\n[[y]]\n```\nthen z\n")
  (check-equal? (rewrite-wiki-links "no links, [one](two) [[ ]]\n") "no links, [one](two) [[ ]]\n"))

;; ---- through a note --------------------------------------------------------------------------

(define (open-at-path p) (let ([b (open-file! p)]) (set-current-buffer! b) b))
;; A Command-click at pos, as the engine's view takes it (md-engine-inline.rkt's engine-follow-link!:
;; the link there runs 'follow-link with the tab). buffer%'s text% link-click-at! went with K.
(define (link-click-at! b pos)
  (set-current-buffer! b)                     ; the frame makes the tab's view
  (engine-follow-link! (send (engine-document-of b) current-view) pos))

(define (note-with text)
  (define b (new-buffer! "t.md" #:mode 'markdown-mode))
  (insert-text text b)
  (send b set-path! (build-path dir "t.md"))
  (set-current-buffer! b)
  b)
(define (here) (path->string (send (current-buffer) get-path)))

(test-case "typing [[ offers the notes; the choice goes between the brackets and closes them"
  (define b (note-with "See [["))
  (set-buffer-selection! (buffer-length b) (buffer-length b) b)
  (define offered #f)
  (parameterize ([choose-wiki-completion (lambda (ns) (set! offered (names ns)) (findf (lambda (n) (equal? (index-note-title n) "Engagement letter")) ns))])
    (offer-wiki-completions! b (buffer-length b)))
  (check-equal? (length offered) 4)
  (check-equal? (buffer-text b) "See [[Engagement letter]]")
  (check-equal? (buffer-selection-start b) (buffer-length b) "the caret is after the link"))

(test-case "a choice before existing ]] does not close them twice; cancelling changes nothing"
  (define b (note-with "See [[]] now"))
  (set-buffer-selection! 6 6 b)
  (parameterize ([choose-wiki-completion (lambda (ns) (findf (lambda (n) (equal? (index-note-name n) "Memo.md")) ns))])
    (offer-wiki-completions! b 6))
  (check-equal? (buffer-text b) "See [[Memo]] now")
  (define c (note-with "x [["))
  (set-buffer-selection! 4 4 c)
  (parameterize ([choose-wiki-completion (lambda (ns) #f)])
    (offer-wiki-completions! c 4))
  (check-equal? (buffer-text c) "x [["))

(test-case "the picker opens only when [ is typed after [; a paste or a moved caret opens nothing"
  (define b (note-with "a"))
  (define asked 0)
  (parameterize ([choose-wiki-completion (lambda (ns) (set! asked (add1 asked)) #f)])
    (replace-range! 1 1 "[[" b)                  ; pasted: two characters at once
    (insert-text "x" b)
    (pump! 50)
    (check-equal? asked 0)
    (define c (note-with "a["))
    (replace-range! 2 2 "[" c)                   ; typed
    (set-buffer-selection! 3 3 c)
    (let loop ([n 0]) (when (and (zero? asked) (< n 50)) (pump! 20) (loop (add1 n))))
    (check-equal? asked 1)
    (check-equal? (buffer-text c) "a[[" "no choice: the cancel left it")))

(test-case "⌘-click on [[Title]] opens the one note; two notes ask; none offers to create"
  (define b (note-with "[[Engagement letter]] [[Budget]] [[Brand New]] [[Plain]]"))
  (check-true (link-click-at! b 3))
  (check-true (regexp-match? #rx"Engagement Letter[.]md$" (here)))
  (define asked #f)
  (define chosen (path->string (build-path dir "Other" "Memo.md")))
  (define b2 (note-with "[[Budget]]"))
  (parameterize ([choose-wiki-note (lambda (name ns) (set! asked (names ns)) chosen)])
    (link-click-at! b2 3))
  (check-equal? asked '("Memo.md" "Memo.md"))
  (check-equal? (here) (path->string (simplify-path (build-path dir "Other" "Memo.md"))))
  (define b3 (note-with "[[Brand New]]"))
  (parameterize ([confirm-create-wiki-note (lambda (name folder) #f)])
    (link-click-at! b3 3))
  (check-false (file-exists? (build-path dir "Brand New.md")) "declined: nothing made")
  (parameterize ([confirm-create-wiki-note (lambda (name folder) (equal? name "Brand New"))])
    (link-click-at! b3 3))
  (check-equal? (file->string (build-path dir "Brand New.md")) "# Brand New\n")
  (check-true (regexp-match? #rx"Brand New[.]md$" (here))))

(test-case "typing [[ inside a code span or a fenced block does not open the picker"
  (define asked 0)
  (parameterize ([choose-wiki-completion (lambda (ns) (set! asked (add1 asked)) #f)])
    (define b (note-with "use `a["))
    (insert-text "[" b)
    (define c (note-with "```\nx["))
    (insert-text "[" c)
    (pump! 100)
    (check-equal? asked 0)))

(test-case "export can write a link to the note's file instead of plain words (the setting)"
  (define note-path (build-path dir "t.md"))
  (check-equal? (wiki-export-text "See [[Engagement letter]] and [[Memo|the memo]] and [[Nobody]].\n" note-path)
                "See Engagement letter and the memo and Nobody.\n" "plain words by default")
  (setting-set! 'wiki-link-export 'links)
  (check-equal? (wiki-export-text "See [[Engagement letter]] and [[Memo|the memo]] and [[Nobody]] and [[Smith Matter|S]].\n" note-path)
                "See [Engagement letter](Engagement%20Letter.md) and the memo and Nobody and [S](Smith%20Matter.md).\n"
                "one note: a relative link; two notes, or none: words")
  (check-equal? (wiki-export-text "[[Engagement letter]]" #f) "Engagement letter" "an unsaved note has no folder to be relative to")
  (setting-set! 'wiki-link-export 'text))

(test-case "[[ offers every note, however many: the late ones too"
  (for ([i (in-range 250)])
    (write! (format "Many/Zulu ~a.md" (+ 100 i)) (format "# Zulu ~a\n" (+ 100 i)))
    (library-index-update-file! idx (path->string (simplify-path (build-path dir (format "Many/Zulu ~a.md" (+ 100 i)))))))
  (check-true (> (length (wiki-completions "" #:index idx)) 250))
  (define b (note-with "x [["))
  (set-buffer-selection! (buffer-length b) (buffer-length b) b)
  (define total 0)
  (parameterize ([choose-wiki-completion
                  (lambda (ns) (set! total (length ns)) (findf (lambda (n) (equal? (index-note-title n) "Zulu 349")) ns))])
    (offer-wiki-completions! b (buffer-length b)))
  (check-true (> total 250))
  (check-equal? (buffer-text b) "x [[Zulu 349]]"))

(disable-library-index!)
