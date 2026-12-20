#lang racket/base
;; rackmac/ext/markdown/api (MD-LIB; docs/MARKDOWN-API-DESIGN.md §7): Markdown's public door, the one module another
;; extension requires for the parsed note, list and format edits, heading keywords, links and front matter (rule 4:
;; another extension's api.rkt). Since Markdown's move it is ext/markdown/api.rkt, no longer a core module.
;;  1. What it leaves out on purpose is still left out.
;;  2. The vocabulary and the edits work through the module's names alone.
;;  3. It never clashes with rackmac/api.
;;  4. The bundle's resolver lets the library's own modules require each other while an extension loads.
;;  5. The layer table: rackmac/api is public, the door is an extension's (not the core's).
;; Static only (rule 6): the loader cases (an extension requires the door, the same instance, the bundle's names) are
;; tests/markdown-api-loader-test.rkt. The sorting of its exports (contract / struct name / value) is
;; tests/api-contract-lint-test.rkt's. The front-matter functions' own cases are
;; rackmac-markdown/tests/front-matter-field-test.rkt.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/list racket/string racket/runtime-path
         (only-in (submod "../rackmac/eval.rkt" for-tests) embedded-prefix extension-resolver)
         (prefix-in md: "../rackmac/ext/markdown/api.rkt")
         (only-in "../tools/layers.rkt" public-module? edge-rule))

(define-runtime-path root "..")

;; ---- 1. what is left out on purpose ------------------------------------------------------------------------------
(define api-file (build-path root "rackmac" "ext" "markdown" "api.rkt"))
(define exported
  (let-values ([(vars stxs) (module->exports api-file)])
    (for*/hasheq ([l (in-list (list vars stxs))] [ph (in-list l)] [e (in-list (cdr ph))]) (values (car e) #t))))

;; Taken today and left out ON PURPOSE (docs/MARKDOWN-API-DESIGN.md §2, "Left out"), with where each goes:
(define left-out
  (hasheq 'document "a struct constructor and struct-copy's binding: `document-with-children` is MD-3's open ask (EXTENSION-API-BACKLOG)"
          'heading-keywords "the library's list: the Library's setting `heading-state-keywords` pushes it in with set-heading-keywords!"
          'add-heading-keywords-listener! "Markdown's own reparse on a keyword change (md-engine-styles.rkt), with its undo"
          'remove-heading-keywords-listener! "Markdown's own reparse on a keyword change (md-engine-styles.rkt), with its undo"
          'selection-range "an alias of `buffer-selection`, which rackmac/api has"
          ;; Markdown's structure provider (md-structure.rkt) owns the engine's incremental parse
          'make-parse-memo "the incremental parser: Markdown's structure provider (md-structure.rkt) keeps the tree"
          'reparse "the incremental parser: Markdown's structure provider (md-structure.rkt) keeps the tree"
          'covering-edit "the incremental parser: Markdown's structure provider (md-structure.rkt) keeps the tree"
          'change-report-inline-changed "the incremental parser's report: read by md-structure.rkt's outline reuse"))

(test-case "what is left out is still a name the library has (so the list does not rot)"
  (for ([(n why) (in-hash left-out)])
    (check-false (hash-ref exported n #f) (format "~a is exported after all" n))
    (check-true (non-empty-string? why))))

;; ---- 2. the vocabulary and the edits work through the module's names ------------------------------------------
(define note "---\nmatter: Roe v. Doe\n---\n# TODO File the motion\n\nSee [the brief](docs/brief.md) and [[Other Note]].\n\n- [ ] draft\n- [x] sent\n")
(define doc (md:parse-document note #:extensions md:all-extensions))

(test-case "the parsed note is read with the module's names alone"
  (check-true (md:document? doc))
  (check-equal? (md:document-text doc) note)
  (define blocks (md:document-blocks doc))
  (check-true (md:front-matter? (car blocks)))
  (check-equal? (md:front-matter-fields (car blocks)) '(("matter" . "Roe v. Doe")))
  (define h (cadr blocks))
  (check-true (md:heading? h))
  (check-equal? (md:heading-level h) 1)
  (check-equal? (md:heading-keyword h) "TODO")
  (check-true (md:leaf-block? h))
  (check-true (md:state-keyword? (car (md:block-inlines h))))
  (check-equal? (+ (md:block-start h) 2) (md:inline-start (car (md:block-inlines h))) "the keyword starts the heading's text, after `# `")
  ;; links and wiki links, found by walking the inlines of the paragraph
  (define para (caddr blocks))
  (define inls (md:block-inlines para))
  (check-true (ormap md:link? inls))
  (check-true (ormap md:wiki-link? inls))
  (check-equal? (md:link-dest (findf md:link? inls)) "docs/brief.md")
  (check-equal? (md:wiki-link-target (findf md:wiki-link? inls)) "Other Note")
  ;; lists and tasks
  (define lst (findf md:list-block? blocks))
  (check-equal? (map md:list-item-task (md:list-block-children lst)) '(open done))
  ;; positions
  (check-eq? (md:block-at doc (md:block-start h)) h)
  (define-values (line col) (md:offset->line+col doc (md:block-start h)))
  (check-equal? (list line col) (list 3 0))
  (check-equal? (md:line+col->offset doc line col) (md:block-start h))
  ;; style runs and tokens
  (check-true (pair? (md:style-runs doc)))
  (check-true (md:run? (car (md:style-runs doc))))
  (check-true (md:token? (car (md:block-tokens h))))
  (check-eq? (md:token-role (car (md:block-tokens h))) 'heading-marker))

(test-case "list and format edits come back as edits and apply with the module's own apply-edits"
  (define task-pos (md:block-start (cadr (md:list-block-children (findf md:list-block? (md:document-blocks doc))))))
  (define es (md:toggle-task-edits doc task-pos))
  (check-true (andmap md:edit? es))
  (check-equal? (md:apply-edits note es) (string-replace note "- [x] sent" "- [ ] sent"))
  (check-true (pair? (call-with-values (lambda () (md:toggle-emphasis-edits doc 40 43 'strong)) (lambda (es s e) es))))
  (check-equal? (md:map-position (list (md:edit 0 0 "xx")) 5) 7 "a position moves past an insertion before it")
  (define e (md:edit 2 4 "ab"))
  (check-equal? (list (md:edit-start e) (md:edit-end e) (md:edit-text e)) '(2 4 "ab"))
  (check-exn exn:fail:contract? (lambda () (md:edit -1 0 "x")) "the edit constructor is under a contract")
  (check-exn exn:fail:contract? (lambda () (md:apply-edits 5 '()))))

(test-case "heading keywords cycle, and a keyword run has its role"
  (define h (cadr (md:document-blocks doc)))
  (check-true (md:heading-line-at? doc (md:block-start h)))
  (check-false (md:heading-line-at? doc (string-length note)))
  (define es (md:cycle-heading-keyword-edits doc (md:block-start h)))
  (check-equal? (md:apply-edits note es) (string-replace note "# TODO File" "# WAITING File"))
  (check-true (and (memq (md:heading-keyword-style-role (car (md:block-inlines h)))
                         '(keyword keyword-open keyword-waiting keyword-done))
                   #t))
  (check-exn exn:fail:contract? (lambda () (md:heading-keyword-style-role))))

(test-case "links: the target under a position as written, and where a target points"
  (define para (caddr (md:document-blocks doc)))
  (define link (findf md:link? (md:block-inlines para)))
  (check-equal? (md:link-target-at doc (md:inline-start link)) "docs/brief.md")
  (check-equal? (md:link-target-at doc (md:block-start (cadr (md:document-blocks doc)))) #f)
  (define wiki (findf md:wiki-link? (md:block-inlines para)))
  (check-equal? (md:link-target-at doc (md:inline-start wiki)) "[[Other Note]]")
  (define-values (kind where) (md:resolve-link "https://example.com/x" #f))
  (check-equal? (list kind where) '(url "https://example.com/x"))
  (define-values (kind2 where2) (md:resolve-link "docs/brief.md" #f))
  (check-eq? kind2 'missing "a relative path in an untitled note")
  (check-exn exn:fail:contract? (lambda () (md:link-target-at 'x 0))))

(test-case "front matter reads and writes on text, through the module"
  (check-equal? (md:front-matter-field note "matter") "Roe v. Doe")
  (define e (md:front-matter-field-edit note "matter" "Acme: merger"))
  (check-equal? (md:front-matter-field (md:apply-edits note (list e)) "matter") "Acme: merger"))

;; ---- 2b. the heading outline and the table model, re-exported with contracts ------------------------------------
(define outline-note "# One\n\ntext\n\n## Two\n\n## Three\n\n# Four\n")
(define outline-doc (md:parse-document outline-note #:extensions md:all-extensions))
(test-case "the heading outline: headings, subtree ends and siblings"
  (define o (md:document-outline outline-doc))
  (check-equal? (map md:outline-heading-level o) '(1 2 2 1))
  (check-true (andmap md:outline-heading? o))
  (check-equal? (md:outline-heading-start (car o)) 0)
  (define two (cadr o))
  (check-eq? (md:next-sibling o two) (caddr o))
  (check-false (md:previous-sibling o two) "the first child has no previous sibling")
  (check-equal? (md:heading-subtree-end o (car o) (string-length outline-note)) (md:outline-heading-start (cadddr o)))
  (check-equal? (md:heading-subtree-end o (cadddr o) (string-length outline-note)) (string-length outline-note))
  (check-exn exn:fail:contract? (lambda () (md:document-outline "# not a document")) "the contract names the argument")
  (check-exn exn:fail:contract? (lambda () (md:heading-subtree-end o two -1))))

(define table-note "Intro\n\n| Name | Qty |\n| --- | ---: |\n| bolts | 10 |\n| nuts | 9 |\n")
(define table-doc (md:parse-document table-note #:extensions md:all-extensions))
(test-case "the pipe-table model: find the table, read its cells, render and edit them"
  (check-false (md:table-at-caret table-doc 1) "outside a table")
  (define at (md:table-at-caret table-doc 40))   ; inside the first data row ("| bolts | 10 |" starts at 37)
  (check-true (md:table-at? at))
  (check-true (md:table? (md:table-at-t at)))
  (check-equal? (md:table-at-row at) 0)
  (define header (md:extract-header (md:table-at-t at) table-note))
  (define rows (md:extract-rows (md:table-at-t at) table-note))
  (check-equal? header '("Name" "Qty"))
  (check-equal? rows '(("bolts" "10") ("nuts" "9")))
  (define-values (text hs rs) (md:render-table header rows '(left right)))
  (check-true (string-contains? text "| bolts"))
  (define-values (h2 r2 a2 row2 col2) (md:insert-row-below header rows '(left right) 0 1))
  (check-equal? (length r2) 3)
  (check-true (md:row-blank? (cadr r2)))
  (check-equal? (list row2 col2) '(1 1))
  (define-values (h3 r3 a3 row3 col3) (md:delete-column header rows '(left right) 0 1))
  (check-equal? (list h3 r3) (list '("Name") '(("bolts") ("nuts"))))
  (define-values (h4 r4 a4 row4 col4) (md:sort-by-column header rows '(left right) 0 1))
  (check-equal? r4 '(("nuts" "9") ("bolts" "10")) "digit runs sort by value")
  (check-equal? (md:blank-row 3) '("" "" ""))
  (check-equal? (md:list-insert '(a c) 1 'b) '(a b c))
  (define-values (tr tc grow?) (md:tab-target 2 2 0 1 1))
  (check-equal? (list tr tc grow?) '(1 0 #f) "Tab from the last cell of a row goes to the next row's first")
  (define-values (gr gc grow2?) (md:tab-target 2 2 1 1 1))
  (check-equal? (list gr gc grow2?) '(2 0 #t) "Tab past the very last cell asks for a new row")
  (check-true (md:column-ascending? '(("a" "1") ("b" "2")) 1))
  (check-exn exn:fail:contract? (lambda () (md:insert-row-below "header" rows '(left right) 0 1)))
  (check-exn exn:fail:contract? (lambda () (md:table-at-caret table-doc -1))))


;; ---- 3. no clash with rackmac/api ------------------------------------------------------------------------------
(test-case "a module that requires rackmac/api and rackmac/ext/markdown/api compiles: no name is in both"
  (define api (path->string (build-path root "rackmac" "api.rkt")))
  (define mdapi (path->string api-file))
  (check-not-exn
   (lambda ()
     (parameterize ([current-namespace (make-base-namespace)])
       (expand `(module clash-check racket/base
                  (require racket/list racket/string racket/class (file ,api) (file ,mdapi))))))))


(test-case "Rackmac.app: the library's own modules require each other while an extension loads"
  ;; Since MD-LIB, Rackmac.app refused every extension (init.rkt, ext/, the built-ins): an extension's require of
  ;; rackmac/markdown-api (now rackmac/ext/markdown/api) reaches rackmac-markdown/main, which requires rackmac-markdown/ast. The requirer is an
  ;; embedded symbol that is not a core name, so the resolver took it for the extension being declared and refused
  ;; the library's own require. Driven here through the real resolver wrapper with the bundle's names: `orig` stands
  ;; in for raco exe's resolver and answers with the target's embedded name.
  (define (sym s) (string->symbol (string-append "#%embedded:" s ":")))
  (define (resolve-from requirer target)
    (define orig (case-lambda [(r ns) (void)]
                              [(mp rel stx load?) (make-resolved-module-path (sym target))]))
    ((extension-resolver orig) 'whatever (make-resolved-module-path (sym requirer)) #f #f))
  (parameterize ([embedded-prefix "#%embedded:rackmac/"]
                 [current-module-declare-name (make-resolved-module-path '|rackmac-run-extension|)])
    (check-equal? (resolve-from "rackmac-markdown/main" "rackmac-markdown/ast")
                  (make-resolved-module-path (sym "rackmac-markdown/ast"))
                  "a library module may require its own sibling")
    (check-equal? (resolve-from "rackmac-run-extension" "rackmac-markdown/ast")
                  (make-resolved-module-path (sym "rackmac-markdown/ast"))
                  "and so may an extension now (rule 1)")))

(test-case "the layer table: rackmac/api is public; the door is an extension's api.rkt, not a core module"
  (check-true (public-module? "rackmac/api.rkt"))
  (check-false (public-module? "rackmac/ext/markdown/api.rkt") "an extension's module, not the core's")
  (check-false (edge-rule "rackmac/ext/matters.rkt" "rackmac/ext/markdown/api.rkt") "rule 4: another extension may require it")
  (check-not-false (edge-rule "rackmac/ext/matters.rkt" "rackmac/ext/markdown/md-doc.rkt") "but only through its api.rkt")
  (check-false (public-module? "rackmac/app.rkt") "the private list"))
