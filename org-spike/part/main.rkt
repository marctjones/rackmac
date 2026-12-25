#lang rackmac/part
;; Org files in Rackmac, through nothing but what any part can use: the reading and the four commands of this spike, folding, links,
;; a list of the tasks in one folder, and Run for blocks of sh. parser.rkt and edits.rkt are those of the spike with another first line.
;; Opening, folding, listing and following a link run nothing and fetch nothing: only `run-code` below starts a program.
(require "parser.rkt" "edits.rkt" racket/list racket/string rackmac/text rackmac/documents rackmac/shell rackmac/editor)
(provide start)

(define here (in-kind 'org))
(define (org? context) (document? (context-value context)))

;; ---- reading ------------------------------------------------------------------------------------------

;; What was read last, as (cons text document). The next text is mostly that one with one edit in it, so only the edit is read.
(define last-read (box #f))
(define (reading s)
  (define old (unbox last-read))
  (define d (cond [(and old (string=? (car old) s)) (cdr old)]
                  [old (define-values (from to new) (difference (car old) s))
                       (if (> (+ (- to from) (string-length new)) (quotient (string-length s) 2)) (read-document s) (org-text-edit (cdr old) from to new))]
                  [else (read-document s)]))
  (set-box! last-read (cons s d))
  d)
(define (difference a b)               ; -> from, to in a, and what stands there in b
  (define na (string-length a))
  (define nb (string-length b))
  (define least (min na nb))
  (define from (let loop ([i 0]) (if (and (< i least) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define same (let loop ([k 0]) (if (and (< k (- least from)) (char=? (string-ref a (- na k 1)) (string-ref b (- nb k 1)))) (loop (add1 k)) k)))
  (values from (- na same) (substring b from (- nb same))))
(define (text-of value) (rope->string (document-text value)))

;; ---- commands on the text -----------------------------------------------------------------------------

;; edit: a document of the parser and a place -> changes, or #f. They become one step of Undo.
(define (change! document label edit context)
  (define now (call-service 'documents 'read document))
  (define changes (edit (reading (text-of (snapshot-value now))) (car (or (context-selection context) '(0 0)))))
  (when (pair? changes)
    (call-service 'documents 'commit-one document (snapshot-version now) (text-change (snapshot-value now) changes) (hasheq 'label label)))
  (void))
(define document-argument (make-argument 'document document-handle-type))
(define (add-command! name title help procedure . more)
  (register! 'command name (make-command name procedure #:title title #:help help #:applies org? #:arguments (cons document-argument more)) #:scope here))

;; ---- folding ------------------------------------------------------------------------------------------

;; A fold is a property of its heading's line, so it goes with the heading when the text changes. It is not in the file.
(define (fold! context document)
  (define now (call-service 'documents 'read document))
  (define value (snapshot-value now))
  (define place (car (or (context-selection context) '(0 0))))
  (define h (for/last ([h (in-list (headings-of (reading (text-of value))))] #:when (<= (node-begin h) place (sub1 (node-end h)))) h))
  (when h
    (define from (node-begin h))
    (define to (add1 from))
    (define folded? (for/or ([p (in-list (folds value))]) (= (car p) from)))
    (call-service 'documents 'commit-one document (snapshot-version now)
                  (if folded? (text-change value '() #:remove (list (list from to 'org-fold))) (text-change value '() #:set (list (list from to 'org-fold #t))))
                  (hasheq 'label "Fold" 'purpose 'background)))
  (void))
(define (folds value) (filter (lambda (p) (eq? (caddr p) 'org-fold)) (property-set->list (document-properties value))))
;; What is hidden: from the end of the heading's line to the next heading that is not under it.
(define (hidden value)
  (define all (folds value))
  (cond
    [(null? all) '()]
    [else
     (define s (text-of value))
     (define n (string-length s))
     (for*/list ([p (in-list all)]
                 [stars (in-value (regexp-match #px"^\\*+(?= )" s (car p)))] #:when stars
                 [from (in-value (line-end s (car p) n))]
                 [next (in-value (regexp-match-positions (pregexp (format "\n\\*{1,~a} " (string-length (car stars)))) s from))]
                 [to (in-value (if next (caar next) (if (and (> n 0) (char=? (string-ref s (sub1 n)) #\newline)) (sub1 n) n)))]
                 #:when (< from to))
       (cons from to))]))

;; ---- looks, outline and links -------------------------------------------------------------------------

(define (looks record)
  (define read (hash-ref (document-record-derived record) 'org #f))
  (define value (document-record-value record))
  (append (if read (list read) '())
          (list (decoration-set (for/list ([h (in-list (hidden value))]) (replace-range (car h) (cdr h) " \u2026" #:style 'dim))))))
;; Worked out in the background. A set of decorations is moved with each key until the next one, when it is all that is given.
(define (work-out-looks value)
  (define s (text-of value))
  (define d (reading s))
  (define tree (org-text-tree d))
  (define all (headings-of d))
  (decoration-set
         (append
          (for/list ([h (in-list all)]) (style-range (node-begin h) (line-end s (node-begin h) (string-length s)) 'keyword))
          (append* (for/list ([l (in-list (nodes-of tree 'link))] #:when (and (memq 'bracket (node-facts l)) (node-inside l)))
                     (filter values (list (and (< (node-begin l) (node-inside l)) (hide-range (node-begin l) (node-inside l)))
                                          (hide-range (node-inside-end l) (- (node-end l) (node-blank l))))))))))
(define (work-out-headings value)      ; -> list of (level title place)
  (define s (text-of value))
  (for/list ([h (in-list (headings-of (reading s)))]) (list (car (node-facts h)) (title-of s h) (node-begin h))))
(define (title-of s h)
  (define line (substring s (node-begin h) (line-end s (node-begin h) (string-length s))))
  (string-trim (regexp-replace #px"[ \t]+:[^ \t]+:[ \t]*$" (regexp-replace #px"^\\*+[ \t]*" line "") "")))
(define (outline record)
  (for/list ([h (in-list (hash-ref (document-record-derived record) 'org-headings '()))]) (outline-entry (car h) (cadr h) (caddr h))))
;; Only what the file itself says is an address of the web or of mail. Nothing that a file defines (#+LINK) is followed, and
;; shell: and elisp: lead nowhere.
(define (link-at record place)
  (define s (text-of (document-record-value record)))
  (for/first ([l (in-list (nodes-of (org-text-tree (reading s)) 'link))]
              #:when (and (<= (node-begin l) place) (< place (node-end l)))
              [m (in-value (regexp-match #px"^(?:\\[\\[|<)?((?i:https?://|mailto:)[^]>\\s]+)" (substring s (node-begin l) (- (node-end l) (node-blank l)))))] #:when m)
    (document-link (node-begin l) (- (node-end l) (node-blank l)) (cadr m) (if (node-inside l) (substring s (node-inside l) (node-inside-end l)) (cadr m)))))

;; ---- tasks in one folder ------------------------------------------------------------------------------

(define tasks (box '()))               ; panel-items
(define (find-tasks folder)
  (append*
   (for/list ([f (in-list (sort (folder-list folder) string<? #:key car))] #:when (and (eq? (cdr f) 'file) (string-suffix? (car f) ".org")))
     (define s (bytes->string/utf-8 (file-read (folder-file folder (car f) 'read)) #\uFFFD))
     (define d (read-document s))
     (define open-words (remove "DONE" (settings-todo (org-text-settings d))))
     (for/list ([h (in-list (headings-of d))] #:when (member (cadr (node-facts h)) open-words))
       (define date (regexp-match #px"^[^\n]*\n[ \t]*(?:SCHEDULED|DEADLINE):[ \t]*<([0-9-]{10})" (substring s (node-begin h) (node-end h))))
       (panel-item (list (car f) (node-begin h)) (list (title-of s h) (if date (cadr date) "") (car f)) #f '() #f)))))

;; ---- running a block ----------------------------------------------------------------------------------

;; What the person allowed since Rackmac started: the language, the words after it and the code of a block, exactly. A block in
;; which anything changed is another one.
(define allowed (box '()))
(define (allowed? block) (and (member block (unbox allowed)) #t))
(define plain-words '("" ":results output" ":exports both" ":exports results" ":results output :exports both"))
(define (blocks s)                     ; -> list of (block . node)
  (for/list ([b (in-list (nodes-of (org-text-tree (reading s)) 'src-block))])
    (define line (car (regexp-match #px"#\\+(?i:begin_src)[^\n]*" s (node-begin b))))
    (define words (cdr (regexp-match #px"^\\S+[ \t]*(\\S*)[ \t]*(.*?)[ \t\r]*$" line)))
    (define code (regexp-match #px"#\\+(?i:begin_src)[^\n]*\n(.*?)(?m:^[ \t]*#\\+(?i:end_src)[ \t]*\r?$)" s (node-begin b) (node-end b)))
    (cons (list (car words) (cadr words) (if code (code-of (cadr code)) "")) b)))
;; The code without the indentation that all its lines have, and without the commas that keep * and #+ from meaning something to Org.
(define (code-of text)
  (define lines (string-split (string-replace text "\r\n" "\n") "\n" #:trim? #f))
  (define (indent l) (string-length (car (regexp-match #px"^[ \t]*" l))))
  (define full (filter (lambda (l) (not (string=? (string-trim l) ""))) lines))
  (define all (if (null? full) 0 (apply min (map indent full))))
  (string-join (for/list ([l (in-list lines)]) (regexp-replace #px"^([ \t]*),(,*(?:[*]|#[+]))" (substring l (min all (string-length l))) "\\1\\2")) "\n"))
(define (run-block context document)
  (define s (text-of (snapshot-value (call-service 'documents 'read document))))
  (define place (car (or (context-selection context) '(0 0))))
  (define found (for/first ([b (in-list (blocks s))] #:when (and (<= (node-begin (cdr b)) place) (< place (- (node-end (cdr b)) (node-blank (cdr b)))))) (car b)))
  (cond
    [(not found) (log-info "There is no block of code here.")]
    [(not (equal? (car found) "sh")) (log-info "Only blocks of sh can be run.")]
    [(not (member (cadr found) plain-words)) (log-info "This block has settings that Run does not know.")]
    [(allowed? found) (make-invocation 'org-run-this context #:arguments (list document found "Run"))]
    [else (make-invocation 'org-run-this context #:arguments (list document found))]))          ; the answer is asked for
(define ((run-code shell) context document block answer)
  (when (equal? answer "Run")
    (unless (allowed? block) (set-box! allowed (cons block (unbox allowed))))
    (start-work
     (lambda ()
       (define-values (code out errors) (program-run shell '() #:input (string->bytes/utf-8 (caddr block))))
       (ask-for-command 'org-put-result context document block
                        (bytes->string/utf-8 (if (= code 0) out (bytes-append out errors)) #\uFFFD)))))
  (void))
;; Under the block, when it still is as it was run. A result that stands there and is no plain text stays, and nothing is written.
(define (put-result context document block output)
  (change! document "Run"
           (lambda (d _place)
             (define s (document-text* d))
             (define b (for/first ([b (in-list (blocks s))] #:when (equal? (car b) block)) (cdr b)))
             (and b
                  (let* ([end (let back ([i (node-end b)] [k (node-blank b)]) (if (= k 0) i (back (previous-line s i) (sub1 k))))]
                         [newline (if (regexp-match? #rx"\r\n" (substring s (node-begin b) end)) "\r\n" "\n")]
                         [indent (car (regexp-match #px"^[ \t]*" s (node-begin b)))]
                         [result (string-append indent "#+RESULTS:" newline
                                                (string-append* (for/list ([l (in-list (string-split (string-trim output #px"\n+" #:left? #f) "\n" #:trim? #f))] #:unless (string=? output ""))
                                                                  (define line (list->string (filter (lambda (c) (or (char=? c #\tab) (char>=? c #\space))) (string->list l))))
                                                                  (string-append indent ": " line newline))))]
                         ;; the result that stands there: its line, and the plain text or the example under it
                         [old (regexp-match-positions #px"^(?:[ \t]*\r?\n)*([ \t]*#\\+(?i:results)[^\n]*(?:\n|$)(?:[ \t]*#\\+(?i:begin_example)[^\n]*\n.*?\n[ \t]*#\\+(?i:end_example)[ \t]*\r?(?:\n|$)|(?:[ \t]*:(?: [^\n]*)?\r?(?:\n|$))*))" s end)]
                         [other? (and old (not (regexp-match? #px"^[ \t]*(?:\r?\n|$)" s (cdr (cadr old)))) (regexp-match? #px"^[^\n]*\n$" (substring s (car (cadr old)) (cdr (cadr old)))))])
                    (cond [other? (log-info "The result under this block is of a kind that Run does not write, so it was left.") #f]
                          [(and old (string=? result (substring s (car (cadr old)) (cdr (cadr old))))) '()]   ; no empty step of Undo
                          [old (list (list (car (cadr old)) (cdr (cadr old)) result))]
                          [else (list (list end end (string-append (if (char=? (string-ref s (sub1 end)) #\newline) "" newline) newline result)))]))))
           context))
(define (char>=? a b) (not (char<? a b)))
(define (document-text* d) (string-append* (map chunk-text (org-text-chunks d))))
(define (previous-line s i) (let loop ([i (sub1 i)]) (if (or (<= i 0) (char=? (string-ref s (sub1 i)) #\newline)) (max i 0) (loop (sub1 i)))))

;; -------------------------------------------------------------------------------------------------------

(define (start grants)
  (define (grant what) (for/first ([(request g) (in-hash grants)] #:when (eq? (car request) what)) g))
  (define folder (grant 'folder))
  (define shell (grant 'program))
  (register! 'document-kind 'org
             (make-text-kind 'org #:doc "An Org file." #:files '("*.org") #:examples '("* TODO Call the printer\n- [ ] ask about paper\n")))
  (register! 'derived 'org (derived work-out-looks 40) #:scope here)
  (register! 'derived 'org-headings (derived work-out-headings 40) #:scope here)
  (register! 'text-decorations 'org looks #:scope here)
  (register! 'text-outline 'org outline #:scope here)
  (register! 'text-links 'org link-at #:scope here)
  (add-command! 'org-next-state "Next State" "Gives the task at the caret its next state." (lambda (c d) (change! d "Next State" next-state c)))
  (add-command! 'org-move-down "Move Heading Down" "Moves the heading at the caret, with all under it." (lambda (c d) (change! d "Move Heading Down" move-heading-down c)))
  (add-command! 'org-tick "Tick" "Ticks the box at the caret, or unticks it." (lambda (c d) (change! d "Tick" toggle-checkbox c)))
  (add-command! 'org-set-cell "Edit Cell…" "Changes what the cell at the caret says."
                (lambda (c d text) (change! d "Edit Cell" (lambda (o place) (set-cell o place text)) c)) (make-argument 'text string-type #:prompt "What the cell says"))
  (add-command! 'org-fold "Fold or Unfold" "Hides what is under the heading at the caret, or shows it." fold!)
  (when folder
    (register! 'panel 'org-tasks (panel "Org Tasks" 'right (lambda (_context) (unbox tasks)) #:columns '(("Task" #f) ("Date" 90) ("File" 90)) #:empty "No open tasks"))
    (register! 'command 'org-tasks-found (make-command 'org-tasks-found (lambda (_context) (void)) #:title "Show Org Tasks" #:help "Shows the tasks that were found." #:repeatable? #f))
    (register! 'command 'org-find-tasks
               (make-command 'org-find-tasks
                             (lambda (context) (start-work (lambda () (set-box! tasks (find-tasks folder)) (ask-for-command 'org-tasks-found context))) (void))
                             #:title "Find Org Tasks" #:help "Reads the open tasks of your Org folder.")))
  (when shell
    (add-command! 'org-run "Run Block" "Runs the block of code at the caret and writes under it what it says. The first time, it asks." run-block)
    (add-command! 'org-run-this "Run This Block…" "Runs a block of code once you have said so." (run-code shell)
                  (make-argument 'block value-type)
                  (make-argument 'answer (one-of-type "answer" '("Run" "Do Not Run")) #:prompt "Run this block? It can do whatever you can."))
    (add-command! 'org-put-result "Put Result" "Writes what a block said under it." put-result (make-argument 'block value-type) (make-argument 'output string-type)))
  (hasheq))
