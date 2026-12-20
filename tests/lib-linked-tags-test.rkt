#lang racket/base
;; Linked From (#305 backlinks-panel) and Tags (#296 tags): the rows over a small Library, that
;; they follow a save (live after save), what choosing a row does, and the sidebar showing them.
;; Tags is a built-in extension (rackmac/ext/tags.rkt) since G3. Library is one too since its move, and this file
;; requires Library's modules, so every built-in is a plain module here (tests/builtins.rkt; rule 6) and Tags' names
;; are read from that instance (tests/tags-ext-loader-test.rkt unloads and reloads Tags through the loader).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string racket/path racket/runtime-path
         "../rackmac/ext/library/index.rkt" "../rackmac/ext/library/linked-from.rkt" "../rackmac/eval.rkt" "../rackmac/panel.rkt"
         "../rackmac/ext/library/sidebar.rkt" "../rackmac/ext/library/folders.rkt"
         "../rackmac/ext/library/ui/outline.rkt" "../rackmac/settings.rkt" "../rackmac/frame.rkt" "../rackmac/editor.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text))

(define home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define dir (make-temporary-file "rackmac-linked~a" 'directory))
(define (path-of rel) (path->string (simplify-path (build-path dir rel))))
(define (write! rel s)
  (define p (build-path dir rel))
  (make-directory* (let-values ([(b n d) (split-path p)]) b))
  (display-to-file s p #:exists 'truncate))
(write! "Smith Matter.md" "---\ntags: [Client]\n---\n# Smith matter\n\nTagged #Billing and `#nottag`.\n")
(write! "Letter.md" "# Letter\n\nWe act in the [[Smith matter]] case.\nAlso [[smith matter#Facts|the facts]] and #billing.\n")
(write! "Notes.md" "# Notes\n\nSee [the file](Smith%20Matter.md) here.\n")
(write! "Diary.md" "# Diary\n\nToday I read about the Smith matter again, with no link.\n")
(write! "Short.md" "# A\n\nnothing\n")

(setting-set! 'library-folders (list (path->string dir)))
(setting-set! 'library-collapsed-sections '())
(enable-library-index! #:file 'memory)
(check-true (library-index-wait!))
(define idx (current-library-index))
;; Every built-in as a plain module, here, after the window (rule 6: Library's modules are required above, so the
;; built-ins are too, never through the loader, which would make a second Library).
(define-runtime-path builtins "builtins.rkt")
(dynamic-require builtins #f)
(define-runtime-path tags-file "../rackmac/ext/tags.rkt")
(define (ext-ref name) (dynamic-require tags-file name))   ; the instance builtins.rkt made
(define (tag-rows) ((ext-ref 'tag-rows)))
(define (open-tag! t) ((ext-ref 'open-tag!) t))
(define choose-tagged-note (ext-ref 'choose-tagged-note))
(define (tag-labels-ci rows) (map (lambda (r) (string-foldcase (car (row-cells r)))) rows))

(define (labels rows) (map outline-row-label rows))
(define (labels-ci rows) (map string-foldcase (labels rows)))   ; a tag shows in the case it was first indexed

(test-case "Linked From: a row per linking line (wiki links of any case, Markdown links), then unlinked mentions"
  (define rows (linked-from-rows (path-of "Smith Matter.md") #:index idx))
  (check-equal? (labels rows)
                '("Letter: We act in the [[Smith matter]] case."
                  "Letter: Also [[smith matter#Facts|the facts]] and #billing."
                  "Notes: See [the file](Smith%20Matter.md) here."
                  "Unlinked mentions"
                  "Diary"))
  (check-equal? (map outline-row-selectable? rows) '(#t #t #t #f #t))
  (check-equal? (link-ref-path (outline-row-data (first rows))) (path-of "Letter.md"))
  (check-true (mention-ref? (outline-row-data (last rows)))))

(test-case "Linked From: nothing links to a note, a short title is never a mention, an unindexed note has an empty state"
  (define rows (linked-from-rows (path-of "Letter.md") #:index idx))
  (check-equal? (labels rows) (list empty-linked-from-text))
  (check-false (outline-row-selectable? (car rows)) "an empty-state row cannot be chosen")
  (check-equal? (labels (linked-from-rows (path-of "Short.md") #:index idx)) (list empty-linked-from-text))
  (check-equal? (labels (linked-from-rows (path-of "Nowhere.md") #:index idx)) (list empty-linked-from-text)))

(test-case "choosing a link row opens the linking note at the link; a mention row at the words"
  (define letter (outline-row-data (first (linked-from-rows (path-of "Smith Matter.md") #:index idx))))
  (open-linked! letter)
  (check-equal? (path->string (send (current-buffer) get-path)) (path-of "Letter.md"))
  (check-equal? (send (current-document) get-start-position) (link-ref-pos letter))
  (check-equal? (send (current-document) document-text (link-ref-pos letter) (+ 2 (link-ref-pos letter))) "[[")
  (open-linked! (mention-ref (path-of "Diary.md") "Smith matter"))
  (check-equal? (send (current-document) get-start-position) (caar (regexp-match-positions #rx"Smith matter" (send (current-document) document-text)))))

(test-case "Tags: every tag once, without regard to case, with the notes that carry it; not from code"
  (check-equal? (tag-labels-ci (tag-rows)) '("#billing  2" "#client  1") "#Billing and #billing are one tag")
  (check-equal? (map index-note-title (library-index-notes-with-tag "BILLING" #:index idx)) '("Letter" "Smith matter"))
  (check-equal? (library-index-notes-with-tag "nottag" #:index idx) '() "a # inside a code span is not a tag"))

(test-case "choosing a tag opens its note, or asks among several"
  (open-tag! "Client")
  (check-equal? (path->string (send (current-buffer) get-path)) (path-of "Smith Matter.md"))
  (define asked #f)
  (parameterize ([choose-tagged-note (lambda (tag ns) (set! asked (map index-note-title ns)) (path-of "Letter.md"))])
    (open-tag! "billing"))
  (check-equal? asked '("Letter" "Smith matter"))
  (check-equal? (path->string (send (current-buffer) get-path)) (path-of "Letter.md")))

(test-case "live after save: a new link shows up once the index has the save"
  (write! "Later.md" "# Later\n\nBack to [[Smith Matter]].\n")
  (check-false (member "Later: Back to [[Smith Matter]]." (labels (linked-from-rows (path-of "Smith Matter.md") #:index idx))))
  (library-index-update-file! idx (path-of "Later.md"))
  (check-true (and (member "Later: Back to [[Smith Matter]]." (labels (linked-from-rows (path-of "Smith Matter.md") #:index idx))) #t))
  (delete-file (build-path dir "Later.md"))
  (library-index-remove-file! idx (path-of "Later.md"))
  (check-false (member "Later: Back to [[Smith Matter]]." (labels (linked-from-rows (path-of "Smith Matter.md") #:index idx)))))

(test-case "the sidebar shows both sections, filled from the index"
  (define f (make-main-frame))
  (define p (main-sidebar))
  (send p refresh-index-sections!)
  (check-equal? (labels-ci (send (send p get-tags-list) all-rows)) '("#billing  2" "#client  1"))
  (set-current-buffer! (open-file! (path-of "Smith Matter.md")))
  (send p refresh-index-sections!)
  (check-equal? (length (send (send p get-linked-list) all-rows)) 5))

(define (wait-until pred [secs 10])
  (define deadline (+ (current-inexact-milliseconds) (* 1000 secs)))
  (let loop ()
    (cond [(pred) #t]
          [(> (current-inexact-milliseconds) deadline) #f]
          [else (yield (alarm-evt (+ (current-inexact-milliseconds) 10))) (loop)])))

(test-case "live after save, through the app: saving a linking note updates the open note's Linked From"
  (define f2 (make-main-frame))
  (define p (main-sidebar))
  (set-current-buffer! (open-file! (path-of "Smith Matter.md")))
  (send p refresh-linked!)
  (define (rows) (map outline-row-label (send (send p get-linked-list) all-rows)))
  (check-false (member "Fresh: Linking to [[Smith matter]] now." (rows)))
  ;; a new note is written in a buffer and saved: the index's worker indexes it, announces it, and
  ;; the sidebar rebuilds on the announcement, with the Smith note still the open one
  (define fresh (new-buffer! "Fresh.md" #:mode 'markdown-mode))
  (insert-text "# Fresh\n\nLinking to [[Smith matter]] now.\n" fresh)
  (send fresh save-to! (build-path dir "Fresh.md"))
  (set-current-buffer! (open-file! (path-of "Smith Matter.md")))
  (check-true (wait-until (lambda () (member "Fresh: Linking to [[Smith matter]] now." (rows)))))
  (kill-buffer! fresh))

(disable-library-index!)
