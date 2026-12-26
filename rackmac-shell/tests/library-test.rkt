#lang racket/base
;; The Library sidebar (rackmac #898): Recent, Folders and Tags in the Notes panel, and Show Library.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path
         "../../rackmac-kernel/main.rkt" (except-in "../entries.rkt" panel) "../files.rkt" "../folders.rkt" "../note-tags.rkt" "../panel.rkt" "../workspace.rkt")

(test-case "a note's tags come from the text and from its front matter, and not from code"
  (check-equal? (tags-in "# Title #urgent\n\nSee `#no` and\n\n    #also-no\n") '("urgent"))
  (check-equal? (tags-in "---\ntags: client, draft\n---\n#work\n") '("work" "client" "draft"))
  (check-equal? (tags-in "---\ntags:\n- a\n- \"b c\"\n---\n#A\n") '("A" "b c")))

(start-shell!)
(define notes (build-path folder "Notes"))
(define (note . steps) (apply build-path notes steps))
(define (write! path words) (make-parent-directory* path) (call-with-output-file path #:exists 'truncate (lambda (out) (write-string words out))) path)
(void (write! (note "Plan.md") "---\ntags: work\n---\n# Plan #urgent\n")
      (write! (note "Jo.md") "Jo #work\n")
      (write! (note "Far.md") "Far\n"))

(define (rows) ((panel-content (panel-named 'folders)) (make-context (current-workspace) #:source 'menu)))
(define (section name) (for/first ([i (in-list (rows))] #:when (equal? (panel-item-cells i) (list name))) i))
(define (titles items) (map (lambda (i) (car (panel-item-cells i))) items))
(define (tag name) (for/first ([i (in-list (panel-item-children (or (section "Tags") (panel-item #f '() #f '() #f))))]
                               #:when (equal? (panel-item-cells i) (list name)))
                     i))

(void (choosing notes (run! #f 'add-notes-folder)))
(void (until "the folders" (lambda () (section "Folders"))))

(test-case "the sidebar shows Folders and Tags, and Recent once a note has been opened"
  (check-equal? (titles (panel-item-children (section "Folders"))) '("Notes"))
  (until "the tags" (lambda () (tag "#work")))
  (check-equal? (sort (titles (panel-item-children (section "Tags"))) string<?) '("#urgent" "#work"))
  (check-equal? (sort (titles (panel-item-children (tag "#work"))) string<?) '("Jo.md" "Plan.md"))
  (check-equal? (titles (panel-item-children (tag "#urgent"))) '("Plan.md"))
  (check-false (section "Recent"))
  (void (open-file! (note "Far.md")))
  (until "Recent" (lambda () (section "Recent")))
  (check-equal? (titles (panel-item-children (section "Recent"))) '("Far.md"))
  (void (open-file! (note "Plan.md")))
  (until "Plan first" (lambda () (equal? (titles (panel-item-children (section "Recent"))) '("Plan.md" "Far.md")))))

(test-case "Show Library shows the Notes panel, and hides it"
  (define (shown?) (panel-in-front? (shown-layout (current-workspace)) 'folders))
  (unless (shown?) (run! #f 'show-library) (turns))
  (check-true (shown?))
  (run! #f 'show-library)
  (turns)
  (check-false (shown?))
  (run! #f 'show-library)
  (turns)
  (check-true (shown?)))
