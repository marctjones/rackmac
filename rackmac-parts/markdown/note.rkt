#lang rackmac/part
;; What each command for a note does it with: where the caret is, the note as a tree, and a change of its text as one step of undo.
(require racket/list racket/string rackmac/documents rackmac/markdown rackmac/shell rackmac/text)
(provide here note? selected caret-of text-of tree-of its-line-break change! put-below! select! add-command! as-edit)

(define here (in-kind 'markdown))
;; Whether a command that changes the note can be chosen.
(define (note? ctx) (and (context-view ctx) (context-document ctx) (document-to-change? (context-document ctx))))

(define (selected ctx) (apply values (or (context-selection ctx) '(0 0))))      ; from, to
(define (caret-of ctx) (first (or (context-selection ctx) '(0 0))))
(define (text-of ctx) (rope->string (document-text (context-value ctx))))
(define (tree-of ctx) (parsed (context-value ctx)))
(define (its-line-break text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))

;; edits: (list from to new) each, in the text as the command found it. place: where the caret goes then, in the new text; or (list from to), what is selected; or #f, and it moves with the text.
(define (change! ctx edits label [place #f])
  (unless (null? edits)
    (define now (call-service 'documents 'read (context-document ctx)))
    (unless (and (eq? (snapshot-value now) (context-value ctx))
                 (call-service 'documents 'commit-one (context-document ctx) (snapshot-version now) (text-change (snapshot-value now) edits) (hasheq 'label label)))
      (error "The note has changed meanwhile, or cannot be changed here."))
    (when place (select! ctx place))))
(define (select! ctx place)
  (define-values (from to) (if (list? place) (apply values place) (values place place)))
  (void (run-named-command 'select-range ctx from to)))
(define (as-edit e) (list (md:edit-start e) (md:edit-end e) (md:edit-text e)))

;; Below the block of the note that the caret is in, or on an empty line where it is, with an empty line around. made: is given the note's line break.
;; within: where in it the caret goes, or #f for after it.
(define (put-below! ctx made within label)
  (define text (text-of ctx))
  (define at (caret-of ctx))
  (define block (findf (lambda (b) (<= (md:block-start b) at (md:block-end b))) (md:document-children (tree-of ctx))))
  (define place (if block (md:block-end block) at))
  (define before (substring text (max 0 (- place 4)) place))
  (define after (substring text place (min (string-length text) (+ place 4))))
  (define break (its-line-break text))
  (define (breaks n) (string-append* (make-list n break)))
  (define lead (cond [(= place 0) ""] [(regexp-match? #px"\n[ \t]*\r?\n$" before) ""] [(regexp-match? #rx"\n$" before) (breaks 1)] [else (breaks 2)]))
  (define trail (cond [(regexp-match? #px"^\r?\n[ \t]*\r?\n" after) ""] [(regexp-match? #px"^\r?\n" after) (breaks 1)] [else (breaks 2)]))
  (define new (made break))
  (change! ctx (list (list place place (string-append lead new trail))) label (+ place (string-length lead) (or within (string-length new)))))

;; A command of a note and its line in a menu: (list menu group order), or #f for none. proc: of the context and the arguments.
(define (add-command! name title help proc #:in [in #f] #:key [key #f] #:applies [applies note?] #:arguments [arguments '()] #:scope [scope here] #:repeatable? [repeatable? #t])
  (register! 'command name (make-command name (lambda (ctx . answers) (void (apply proc ctx answers))) #:title title #:help help #:applies applies #:arguments arguments #:repeatable? repeatable?)
             #:scope scope)
  (when in (register! 'menu-item name (menu-item name (first in) (second in) (third in)) #:scope scope))
  (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope scope)))
