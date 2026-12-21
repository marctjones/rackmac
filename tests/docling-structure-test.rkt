#lang racket/base
;; Structural editing on a Docling page (rackmac/docling-view.rkt, docling/structure.rkt, lang-docling.rkt;
;; docs/DOCLING-MODE-DESIGN.md §3 rules 3, 4, 6): Enter and Backspace split and merge items, Paragraph
;; Type changes the label, Move Up and Down swap siblings with what is under them, Move to Furniture and
;; Body change the layer. Each is one undo step, the file written has a sound tree, and what is
;; saved reads back as the page that was edited.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string  racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/settings.rkt"
         "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/ext/docling/docling-view.rkt" "docling-page-util.rkt"
         "../rackmac/command.rkt" "../rackmac/annotations.rkt" "../rackmac/input.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt")

(define dir (make-temporary-file "rackmac-docling-structure~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define-runtime-path fixtures "data/docling")
(define (open name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
;; A small document with sections that nest their paragraphs, as the Word reader writes them:
;; A (section_header 1) with a, B with b1 and b2, then a paragraph c under the body.
(define (nested-json)
  (define (text n label parent text [extra ""])
    (format "{\"self_ref\": \"#/texts/~a\", \"parent\": {\"$ref\": \"~a\"}, \"children\": [~a], \"content_layer\": \"body\", \"label\": \"~a\", \"prov\": [], \"orig\": \"~a\", \"text\": \"~a\"~a}"
            n parent (if (hash-ref kids-of n #f) (string-join (for/list ([k (hash-ref kids-of n)]) (format "{\"$ref\": \"#/texts/~a\"}" k)) ", ") "")
            label text text extra))
  (define kids-of (hash 0 '(1) 2 '(3 4)))
  (string-append
   "{\"schema_name\": \"DoclingDocument\", \"version\": \"1.10.0\", \"name\": \"nested\", "
   "\"furniture\": {\"self_ref\": \"#/furniture\", \"children\": [], \"content_layer\": \"furniture\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
   "\"body\": {\"self_ref\": \"#/body\", \"children\": [{\"$ref\": \"#/texts/0\"}, {\"$ref\": \"#/texts/2\"}, {\"$ref\": \"#/texts/5\"}], \"content_layer\": \"body\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
   "\"groups\": [], \"texts\": ["
   (string-join (list (text 0 "section_header" "#/body" "A" ", \"level\": 1")
                      (text 1 "text" "#/texts/0" "a")
                      (text 2 "section_header" "#/body" "B" ", \"level\": 1")
                      (text 3 "text" "#/texts/2" "b1")
                      (text 4 "text" "#/texts/2" "b2")
                      (text 5 "text" "#/body" "c"))
                ", ")
   "], \"pictures\": [], \"tables\": [], \"key_value_items\": [], \"form_items\": [], \"pages\": {}}"))
(define (open-nested)
  (define p (make-temporary-file "nested~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string (nested-json) o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  b)

(define (original-bytes name) (file->bytes (build-path fixtures name)))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (blocks d) (docling-blocks d #:furniture? #t #:invisible? #t))
(define (texts b) (for/list ([x (blocks (saved b))]) (apply string-append (add-between (map run-text (block-runs x)) " "))))
(define (labels b) (map block-label (blocks (saved b))))
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (page-chars b)))
  (and m (caar m)))
(define (para-of b str) (position-paragraph b (pos-of b str)))
(define (sound? b) (null? (tree-problems (saved b))))
(define (page-lines b)
  (for/list ([p (in-range (last-paragraph b))])
    (page-string b (add1 (paragraph-start b p)) (paragraph-end b p))))
(define (undo! b) (send (pg b) undo))
(define (redo! b) (send (pg b) redo))
(define (children-of d ref) (map (lambda (c) (jref c "$ref")) (jref (docling-item d ref) "children")))

(define (annotation-provider-list* b) (document-annotations b))
(define (level-of it) (jnumber (jref it "level" #f)))

(define comments "docx_comments.docx.json")
(define odt "text_document_01.odt.json")
(define lists "docx_list_resumed_numbering.docx.json")
(define first-par "This is the first paragraph that has a comment attached to it.")

;; ---- Enter ------------------------------------------------------------------------------------

(test-case "Enter splits the paragraph in two items of the same label, the new one the next sibling"
  (define b (open comments))
  (define before (page-lines b))
  (send (pg b) set-position (+ (pos-of b first-par) 12))            ; after "This is the "
  (run-command 'docling-enter)
  (check-equal? (page-lines b)
                (append (take before 1) (list "This is the " "first paragraph that has a comment attached to it.") (drop before 2)))
  (check-equal? (page-caret b) (add1 (paragraph-start b (para-of b "first paragraph that has"))))
  (define d (saved b))
  (check-true (sound? b))
  (check-equal? (texts b) (list "Document with Comments" "This is the " "first paragraph that has a comment attached to it."
                                "This second paragraph also has a reviewer annotation." "This third paragraph has no comments attached to it."
                                "This paragraph has an anonymous comment."))
  (check-equal? (labels b) '("title" "text" "text" "text" "text" "text"))
  (define kids (children-of d "#/texts/0"))
  (check-equal? (length kids) 5 "the title's paragraphs, one more")
  (check-equal? (list (car kids) (caddr kids) (cadddr kids)) '("#/texts/1" "#/texts/2" "#/texts/3")
                "the new item is placed right after the item it was split from")
  (check-equal? (jref (jref (docling-item d (cadr kids)) "parent") "$ref") "#/texts/0" "the same parent")
  (check-equal? (jref (docling-item d (cadr kids)) "self_ref") (cadr kids))
  (check-true (send b is-modified?)))

(test-case "Enter is one undo step; redo does it again; undo restores the file byte for byte"
  (define b (open comments))
  (define page (page-lines b))
  (send (pg b) set-position (+ (pos-of b first-par) 12))
  (run-command 'docling-enter)
  (define split-bytes (send b file-bytes))
  (undo! b)
  (check-equal? (page-lines b) page)
  (check-equal? (send b file-bytes) (original-bytes comments))
  (redo! b)
  (check-equal? (send b file-bytes) split-bytes))

(test-case "Backspace at the start of the new paragraph joins it back: the file is the original"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 12))
  (run-command 'docling-enter)
  (check-true (command-enabled? (find-command 'docling-backspace)))
  (run-command 'docling-backspace)
  (check-equal? (send b file-bytes) (original-bytes comments))
  (check-equal? (page-caret b) (+ (pos-of b first-par) 12) "the caret is where the two met")
  (undo! b)
  (check-equal? (length (blocks (saved b))) 6 "undo splits it again"))

(test-case "typing, then Enter, then typing: each half keeps its own text"
  (define b (open comments))
  (send (pg b) insert "NEW " (+ (pos-of b first-par)))
  (send (pg b) set-position (+ (pos-of b "first paragraph that has") 5))
  (run-command 'docling-enter)
  (send (pg b) insert "X" (page-caret b))
  (check-equal? (take (drop (texts b) 1) 2) '("NEW This is the first" "X paragraph that has a comment attached to it.")))

(test-case "Enter at the end of a paragraph leaves the new one empty; at the start, the first one"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) (string-length first-par)))
  (run-command 'docling-enter)
  (check-equal? (take (drop (texts b) 1) 2) (list first-par ""))
  (check-true (sound? b))
  (define c (open comments))
  (send (pg c) set-position (pos-of c first-par))
  (run-command 'docling-enter)
  (check-equal? (take (drop (texts c) 1) 2) (list "" first-par)))

(test-case "Enter with a selection replaces it, in the same undo step"
  (define b (open comments))
  (define s (pos-of b "first paragraph"))
  (send (pg b) set-position s (+ s (string-length "first paragraph")))
  (run-command 'docling-enter)
  (check-equal? (take (drop (texts b) 1) 2) '("This is the " " that has a comment attached to it."))
  (undo! b)
  (check-equal? (send b file-bytes) (original-bytes comments)))

(test-case "Enter in a formatted paragraph splits its runs; the runs keep their looks"
  (define b (open "unit_test_formatting.docx.json"))
  (define at (+ (pos-of b "bold") 2))
  (send (pg b) set-position at)
  (run-command 'docling-enter)
  (check-true (sound? b))
  (define d (saved b))
  (define ts (blocks d))
  (define i (index-where ts (lambda (x) (and (pair? (block-runs x)) (regexp-match? #rx"^bo$" (run-text (last (block-runs x))))))))
  (check-not-false i "the first half ends with the start of the bold word")
  (check-true (run-bold (last (block-runs (list-ref ts i)))))
  (check-true (run-bold (car (block-runs (list-ref ts (add1 i))))) "the second half starts in the same look")
  (undo! b)
  (check-equal? (send b file-bytes) (original-bytes "unit_test_formatting.docx.json")))

(test-case "Enter in a heading with paragraphs under it: the second half takes them, so the page's order is the tree's"
  (define b (open-nested))
  (send (pg b) set-position (+ (pos-of b "B") 1))                   ; at the end of "B"
  (run-command 'docling-enter)
  (check-true (sound? b))
  (define d (saved b))
  (check-equal? (texts b) '("A" "a" "B" "" "b1" "b2" "c"))
  (check-equal? (labels b) '("section_header" "text" "section_header" "section_header" "text" "text" "text"))
  (define bs (blocks d))
  (check-equal? (level-of (docling-item d (block-ref (list-ref bs 3)))) 1)
  (check-equal? (children-of d (block-ref (list-ref bs 2))) '() "the first half has none left")
  (check-equal? (children-of d (block-ref (list-ref bs 3))) '("#/texts/3" "#/texts/4") "the second half has them")
  (check-equal? (children-of d "#/body") (list "#/texts/0" "#/texts/2" (block-ref (list-ref bs 3)) "#/texts/5"))
  (undo! b)
  (check-equal? (texts b) '("A" "a" "B" "b1" "b2" "c")))

(test-case "Enter in a list item makes a new item of the same list, after it and its sublist"
  (define b (open odt))
  (send (pg b) set-position (+ (pos-of b "numbered list 2") 3))
  (run-command 'docling-enter)
  (check-true (sound? b))
  (define ts (blocks (saved b)))
  (define i (index-where ts (lambda (x) (equal? (map run-text (block-runs x)) '("num")))))
  (check-equal? (block-label (list-ref ts (add1 i))) "list_item")
  (check-equal? (block-depth (list-ref ts (add1 i))) (block-depth (list-ref ts i)))
  (check-equal? (map run-text (block-runs (list-ref ts (add1 i)))) '("bered list 2"))
  (check-equal? (map (lambda (x) (map run-text (block-runs x))) (take (drop ts (+ i 2)) 2)) '(("bullet list 2.1") ("bullet list 2.2"))
                "the sublist follows the second half"))

;; ---- Backspace --------------------------------------------------------------------------------

(test-case "Backspace at the start of a paragraph joins it to the one before: one item, the text without a break"
  (define b (open comments))
  (send (pg b) set-position (pos-of b "This second paragraph"))
  (check-true (command-enabled? (find-command 'docling-backspace)))
  (run-command 'docling-backspace)
  (check-equal? (texts b) (list "Document with Comments" (string-append first-par "This second paragraph also has a reviewer annotation.")
                                "This third paragraph has no comments attached to it." "This paragraph has an anonymous comment."))
  (check-true (sound? b))
  (define d (saved b))
  (check-equal? (length (jref (jdoc-value d) "texts")) 7 "the item is gone and the later ones renumbered")
  (check-equal? (page-caret b) (+ (pos-of b first-par) (string-length first-par)))
  (undo! b)
  (check-equal? (send b file-bytes) (original-bytes comments)))

(test-case "Backspace moves the comments of the item that went to the one it joined"
  (define b (open comments))
  (define annotations-before (length (annotation-provider-list* b)))
  (send (pg b) set-position (pos-of b "This second paragraph"))
  (run-command 'docling-backspace)
  (check-equal? (length (annotation-provider-list* b)) annotations-before "no comment is lost")
  (check-true (sound? b)))

(test-case "Backspace between a heading and a paragraph only moves the caret"
  (define b (open comments))
  (send (pg b) set-position (pos-of b first-par))
  (run-command 'docling-backspace)
  (check-equal? (send b file-bytes) (original-bytes comments))
  (check-equal? (page-caret b) (+ 1 (paragraph-start b 0) (string-length "Document with Comments"))))

(test-case "Backspace elsewhere in a paragraph is the usual one"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 4))
  (check-false (command-enabled? (find-command 'docling-backspace))))

;; The key itself, through the dispatcher: mid-paragraph the event is not consumed, so the view deletes
;; the character as always; at a paragraph's start the command takes it.
(define (backspace) (new fake-key-event% [key-code #\backspace]))
(test-case "the Backspace key falls through in a paragraph and is the command at its start"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 4))
  (check-false (dispatch-key-event b (backspace)) "not consumed: the view handles it")
  (check-equal? (send b file-bytes) (original-bytes comments))
  (send (pg b) set-position (pos-of b "This second paragraph"))
  (check-true (dispatch-key-event b (backspace)) "consumed: the paragraphs are joined")
  (check-equal? (length (blocks (saved b))) 4))

(test-case "Backspace between two list items joins them; the sublist goes with the first"
  (define b (open odt))
  (send (pg b) set-position (pos-of b "numbered list 3"))
  (run-command 'docling-backspace)
  (check-true (sound? b))
  (define ts (blocks (saved b)))
  ;; the paragraph before "numbered list 3" on the page is "bullet list 2.3": it takes the text, and the sublist
  (define i (index-where ts (lambda (x) (equal? (map run-text (block-runs x)) '("bullet list 2.3numbered list 3")))))
  (check-not-false i)
  (check-equal? (map (lambda (x) (map run-text (block-runs x))) (take (drop ts (add1 i)) 2))
                '(("bullet list 3.0.1") ("Heading level 2: B")))
  (check-equal? (block-label (list-ref ts i)) "list_item"))

;; ---- Paragraph Type -----------------------------------------------------------------------------

(test-case "Paragraph Type: Heading 2 makes a paragraph a section header of level 2, in one undo step"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 3))
  (check-true (command-enabled? (find-command 'docling-type-heading-2)))
  (run-command 'docling-type-heading-2)
  (define d (saved b))
  (check-equal? (jref (docling-item d "#/texts/1") "label") "section_header")
  (check-equal? (level-of (docling-item d "#/texts/1")) 2)
  (check-equal? (page-caret b) (+ (pos-of b first-par) 3) "the caret stays")
  (check-true (command-checked? (find-command 'docling-type-heading-2)))
  (undo! b)
  (check-equal? (send b file-bytes) (original-bytes comments)))

(test-case "Paragraph Type to List Item has no marker and is not numbered; back to Text drops them"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 3))
  (run-command 'docling-type-list-item)
  (define it (docling-item (saved b) "#/texts/1"))
  (check-equal? (jref it "label") "list_item")
  (check-equal? (jref it "marker") "")
  (check-equal? (jref it "enumerated") #f)
  (run-command 'docling-type-text)
  (define it2 (docling-item (saved b) "#/texts/1"))
  (check-equal? (jref it2 "label") "text")
  (check-false (assoc "marker" (jobj-fields it2)))
  (check-false (assoc "enumerated" (jobj-fields it2)))
  (run-command 'docling-type-code)
  (check-equal? (jref (docling-item (saved b) "#/texts/1") "code_language") "unknown")
  (run-command 'docling-type-heading-3)
  (define it3 (docling-item (saved b) "#/texts/1"))
  (check-false (assoc "code_language" (jobj-fields it3)))
  (check-equal? (level-of it3) 3)
  (check-true (sound? b)))

(test-case "Paragraph Type on a paragraph of runs keeps the runs"
  (define b (open "unit_test_formatting.docx.json"))
  (send (pg b) set-position (+ (pos-of b "Normal") 2))
  (run-command 'docling-type-heading-1)
  (check-true (sound? b))
  (define ts (blocks (saved b)))
  (define h (findf (lambda (x) (and (equal? (block-label x) "section_header") (> (length (block-runs x)) 3))) ts))
  (check-not-false h)
  (check-equal? (map run-bold (block-runs h)) (map run-bold (block-runs (findf (lambda (x) (> (length (block-runs x)) 3))
                                                                               (blocks (string->jdoc (bytes->string/utf-8 (original-bytes "unit_test_formatting.docx.json")))))))))

;; ---- Move ---------------------------------------------------------------------------------------

(test-case "Move Down swaps a paragraph with the next one; Move Up puts it back; each one undo step"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 5))
  (run-command 'docling-move-down)
  (check-equal? (take (drop (texts b) 1) 2) '("This second paragraph also has a reviewer annotation." "This is the first paragraph that has a comment attached to it."))
  (check-equal? (page-caret b) (+ (pos-of b first-par) 5) "the caret goes with the paragraph")
  (check-true (sound? b))
  (run-command 'docling-move-up)
  (check-equal? (send b file-bytes) (original-bytes comments) "moving back is the original")
  (run-command 'docling-move-down)
  (undo! b)
  (check-equal? (send b file-bytes) (original-bytes comments)))

(test-case "Move Up at the first sibling and Move Down at the last do nothing"
  (define b (open comments))
  (send (pg b) set-position (+ 1 (paragraph-start b 0)))
  (run-command 'docling-move-up)
  (check-equal? (send b file-bytes) (original-bytes comments))
  (send (pg b) set-position (+ (pos-of b "anonymous") 1))
  (run-command 'docling-move-down)
  (check-equal? (send b file-bytes) (original-bytes comments)))

(test-case "Move Down on a heading takes the paragraphs nested under it; Move Up takes them back"
  (define b (open-nested))
  (send (pg b) set-position (+ (pos-of b "A") 1))
  (run-command 'docling-move-down)
  (check-true (sound? b))
  (check-equal? (texts b) '("B" "b1" "b2" "A" "a" "c"))
  (check-equal? (page-caret b) (+ (pos-of b "A") 1) "the caret goes with the heading")
  (run-command 'docling-move-down)
  (check-equal? (texts b) '("B" "b1" "b2" "c" "A" "a"))
  (check-true (sound? b))
  (run-command 'docling-move-up)
  (run-command 'docling-move-up)
  (check-equal? (send b file-bytes) (send (let ([p (make-temporary-file "nested~a.json" #f dir)])
                                           (call-with-output-file p #:exists 'truncate (lambda (o) (write-string (nested-json) o)))
                                           (open-file! p))
                                         file-bytes)
                "up twice is the original"))

(test-case "Move Up on a paragraph that is first under its heading does nothing"
  (define b (open-nested))
  (define bytes (send b file-bytes))
  (send (pg b) set-position (+ (pos-of b "a") 1))
  (run-command 'docling-move-up)
  (check-equal? (send b file-bytes) bytes))

(test-case "Move Down on a list item swaps it with the next item of its list"
  (define b (open lists))
  (send (pg b) set-position (+ (pos-of b "First ordered item") 2))
  (run-command 'docling-move-down)
  (check-true (sound? b))
  (check-equal? (take (drop (texts b) 1) 2) '("Second ordered item" "First ordered item")))

(test-case "a new paragraph can be moved, and split again"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 12))
  (run-command 'docling-enter)
  (run-command 'docling-move-down)
  (check-true (sound? b))
  (check-equal? (take (drop (texts b) 1) 3) '("This is the " "This second paragraph also has a reviewer annotation." "first paragraph that has a comment attached to it.")
                "only the new paragraph moved, so the second half now follows the second paragraph")
  (run-command 'docling-enter)
  (check-true (sound? b)))

;; ---- layers --------------------------------------------------------------------------------------

(test-case "Move to Furniture sets the layer; Move to Body sets it back (the file is the original again)"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 3))
  (run-command 'docling-move-to-furniture)
  (check-equal? (jref (docling-item (saved b) "#/texts/1") "content_layer") "furniture")
  (run-command 'docling-move-to-body)
  (check-equal? (send b file-bytes) (original-bytes comments)))

;; ---- the rest of the page follows -----------------------------------------------------------------

(test-case "the comments stay anchored after Enter, and after undo and redo"
  (define b (open comments))
  (define n (length (annotation-provider-list* b)))
  (check-true (> n 0))
  (send (pg b) set-position (+ (pos-of b first-par) 12))
  (run-command 'docling-enter)
  (check-equal? (length (annotation-provider-list* b)) n)
  (undo! b)
  (check-equal? (length (annotation-provider-list* b)) n)
  (redo! b)
  (check-equal? (length (annotation-provider-list* b)) n))

(test-case "the structure commands are off when the document is read-only or not a page"
  (define b (open comments))
  (send b set-read-only! "test")
  (send (pg b) set-position (+ (pos-of b first-par) 12))
  (define text (page-string b))
  (run-command 'docling-enter)
  (run-command 'docling-move-down)
  (run-command 'docling-type-heading-1)
  (check-equal? (page-string b) text)
  (send b set-read-only! #f))

(test-case "a split document survives Show JSON and Show Page, and a backup"
  (define b (open comments))
  (send (pg b) set-position (+ (pos-of b first-par) 12))
  (run-command 'docling-enter)
  (define bytes (send b file-bytes))
  (run-command 'toggle-docling-source)
  (run-command 'toggle-docling-source)
  (check-equal? (send b file-bytes) bytes)
  (check-equal? (length (blocks (saved b))) 6))
