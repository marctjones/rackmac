#lang rackmac/part
;; What the commands of a note read it and change it with, each as one step of undo.
(require racket/list racket/string rackmac/documents rackmac/markdown rackmac/shell rackmac/text)
(provide here in-note? in-writable-note?
         selected                ; a context -> from and to, the same twice where only the caret is
         tree-in text-in         ; a context -> the note as a tree, as a rope
         caret-in string-in      ; a context -> where the caret is, the note's text as a string
         as-list                 ; an md:edit -> (list from to words)
         words-between           ; a context, from, to -> string
         line-break-in           ; a string -> the line break that it has
         change!                 ; a context, the edits, each a (list from to words) or an md:edit, #:label for Undo -> void. Raises when the text cannot be changed. #:caret: where it goes then, in the new text
         put-below!              ; a context, (line break -> string), a place in that or #f, a label: puts it below the block that the caret is in
         select!                 ; a context, from, to; #:jump?: whether Go Back leads to where the caret was
         add-command!)           ; its name, title, help and what it does, with a context and the arguments; #:in: its (list menu group order)

(define here (in-kind 'markdown))
(define (in-note? ctx) (and (context-view ctx) (context-document ctx) #t))
(define (in-writable-note? ctx) (and (in-note? ctx) (not (read-only-here? ctx))))
(define (selected ctx) (apply values (or (context-selection ctx) '(0 0))))
(define (tree-in ctx) (parsed (context-value ctx)))
(define (text-in ctx) (document-text (context-value ctx)))
(define (string-in ctx) (rope->string (text-in ctx)))
(define (caret-in ctx) (first (or (context-selection ctx) '(0 0))))
(define (line-break-in text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
(define (words-between ctx from to) (rope-ref-string (text-in ctx) from to))

(define (change! ctx edits #:label label #:caret [caret #f])
  (unless (null? edits)
    (commit! ctx (map as-list edits) label)
    (when caret (select! ctx caret))))
(define (as-list e) (if (md:edit? e) (list (md:edit-start e) (md:edit-end e) (md:edit-text e)) e))
(define (commit! ctx edits label)
  (define number (context-document ctx))
  (define now (call-service 'documents 'read number))
  (unless (same-value? (snapshot-value now) (context-value ctx)) (error (format "~a: the document has moved on" label)))       ; the edits are of the text that the command was run in
  (unless (call-service 'documents 'commit-one number (snapshot-version now) (text-change (snapshot-value now) edits) (hasheq 'label label))
    (error "That part of the document cannot be changed here."))
  (void))
(define (select! ctx from [to from] #:jump? [jump? #f]) (void (run-named-command 'select-range ctx from to jump?)))

;; Below the block of the note that the caret is in, or on an empty line where it is, with an empty line around. made: is given the note's line break.
;; within: where in it the caret goes, or #f for after it.
(define (put-below! ctx made within label)
  (define text (string-in ctx))
  (define at (caret-in ctx))
  (define block (findf (lambda (b) (<= (md:block-start b) at (md:block-end b))) (md:document-children (tree-in ctx))))
  (define place (if block (md:block-end block) at))
  (define before (substring text (max 0 (- place 4)) place))
  (define after (substring text place (min (string-length text) (+ place 4))))
  (define break (line-break-in text))
  (define (breaks n) (string-append* (make-list n break)))
  (define lead (cond [(= place 0) ""] [(regexp-match? #px"\n[ \t]*\r?\n$" before) ""] [(regexp-match? #rx"\n$" before) (breaks 1)] [else (breaks 2)]))
  (define trail (cond [(regexp-match? #px"^\r?\n[ \t]*\r?\n" after) ""] [(regexp-match? #px"^\r?\n" after) (breaks 1)] [else (breaks 2)]))
  (define new (made break))
  (change! ctx (list (list place place (string-append lead new trail))) #:label label #:caret (+ place (string-length lead) (or within (string-length new)))))

;; A command of a note and its line in a menu: (list menu group order), or #f for none. proc: of the context and the arguments.
(define (add-command! name title help proc #:in [in #f] #:key [key #f] #:applies [applies in-writable-note?] #:arguments [arguments '()] #:scope [scope here] #:repeatable? [repeatable? #t])
  (register! 'command name (make-command name (lambda (ctx . answers) (void (apply proc ctx answers))) #:title title #:help help #:applies applies #:arguments arguments #:repeatable? repeatable?)
             #:scope scope)
  (when in (register! 'menu-item name (menu-item name (first in) (second in) (third in)) #:scope scope))
  (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope scope)))
