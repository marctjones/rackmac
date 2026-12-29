#lang rackmac/part
;; Org files in Rackmac (docs/ORG-EXTENSION-DESIGN.md), as a part from outside: it uses what any part can. parser.rkt reads the text,
;; looks.rkt shows it, links.rkt says where a link leads, tasks.rkt which tasks it has for Today, sections.rkt how a heading reads elsewhere, agenda-panel.rkt shows the days and tasks of all files, exports.rkt makes files of other kinds, code-commands.rkt runs a block when it is asked to, clocks.rkt how long it took, and edits.rkt says what each command changes. Opening a file, clicking in it and
;; editing it run nothing and fetch nothing.
(require racket/list racket/string rackmac/text rackmac/documents rackmac/shell rackmac/characters rackmac/editor rackmac/days
         "parser.rkt" "edits.rkt" "lists.rkt" "tables.rkt" "dates.rkt" "looks.rkt" "links.rkt" "tasks.rkt" "sections.rkt" "clocks.rkt" "agenda-panel.rkt" "exports.rkt" "code-commands.rkt" "tangle-command.rkt")
(provide start)

(define here (in-kind 'org))
(define (org? context) (document? (context-value context)))

;; ---- reading ------------------------------------------------------------------------------------------

;; The last texts that were read, the latest first, each as (cons text reading). A text is mostly one of them with an edit in it, and then
;; only the edit is read. A few, since several files can be open; the one with the most at its start and end in common is the one.
(define kept 4)
(define with-characters (settings-with-entities default-settings (lambda (name) (and (named-character name) #t))))
(define readings (box '()))
(define (reading s)
  (define all (unbox readings))
  (define same (findf (lambda (r) (string=? (car r) s)) all))
  (define d (if same (cdr same) (read-anew s all)))
  (unless (and same (eq? same (first all)))
    (define others (filter (lambda (r) (not (string=? (car r) s))) all))
    (set-box! readings (cons (cons s d) (take others (min (length others) (sub1 kept))))))
  d)
(define (read-anew s all)
  (define-values (old from to new)
    (for/fold ([old #f] [from 0] [to 0] [new s]) ([r (in-list all)])
      (define-values (a b text) (difference (car r) s))
      (if (< (string-length text) (string-length new)) (values r a b text) (values old from to new))))
  (if (and old (<= (+ (- to from) (string-length new)) (quotient (string-length s) 2))) (org-text-edit (cdr old) from to new) (read-document s with-characters)))
(define (difference a b)               ; -> from, to in a, and what stands there in b
  (define na (string-length a))
  (define nb (string-length b))
  (define least (min na nb))
  (define from (let loop ([i 0]) (if (and (< i least) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define same (let loop ([k 0]) (if (and (< k (- least from)) (char=? (string-ref a (- na k 1)) (string-ref b (- nb k 1)))) (loop (add1 k)) k)))
  (values from (- na same) (substring b from (- nb same))))
(define (text-of value) (rope->string (document-text value)))
(define (reading-of record) (reading (text-of (document-record-value record))))

;; ---- looks, outline and links -------------------------------------------------------------------------

;; Worked out in the background. Each is an entry of its own, since a set of decorations is moved with every key only when it is all that
;; was worked out.
(define (work-out-looks value)
  (define d (reading (text-of value)))
  (look (org-text-text d) (org-text-tree d) (org-text-settings d)))
(define (work-out-headings value)      ; -> list of (level title place)
  (each-heading (reading (text-of value)) (lambda (h s place) (list (first (node-facts h)) (title-of s h) place))))

(define (shown record selection)
  (define all (hash-ref (document-record-derived record) 'org #f))
  (define main (and selection (selection-main selection)))
  (cond [(not (decoration-set? all)) '()]
        [main (list (without-hiding-at all (sel-range-from main) (sel-range-to main) (rope-length (document-text (document-record-value record)))))]
        [else (list all)]))
(define (outline record)
  (for/list ([h (in-list (hash-ref (document-record-derived record) 'org-headings '()))]) (outline-entry (first h) (second h) (third h))))
(define (link-at record place)
  (define d (reading-of record))
  (define box (box-at d place))
  (define found (and (not box) (link-at-place d place)))
  (if box
      (pressed-link (car box) (cdr box) "" "" 'org-press-box (list (car box)))
      (and found
       (let-values ([(from to where words) (apply values found)])
         (if (string? where) (document-link from to where words) (command-link from to (string-append "#" words) words 'org-go-to (list where)))))))
(define (go-to context place) (run-named-command 'select-range context place place))

;; ---- commands on the text -----------------------------------------------------------------------------

(define (place-in context) (first (or (context-selection context) '(0 0))))
;; What a command asks for begins with what is there now.
(define ((now-there find) context) (or (find (reading (text-of (context-value context))) (place-in context)) ""))

;; edit: a reading and a place -> what edits.rkt says: changes, those in a `moved`, either in a `noted` with what the person is told as well, a text that says why not, or #f, for which
;; the person is told `nothing`. They become one step of Undo.
(define (change! context document label nothing edit)
  (define now (call-service 'documents 'read document))
  (define its (edit (reading (text-of (snapshot-value now))) (place-in context)))
  (define result (if (noted? its) (noted-answer its) its))
  (define changes (if (moved? result) (moved-changes result) result))
  (cond [(not changes) (error nothing)]
        [(string? changes) (error changes)]
        [(pair? changes)
         (unless (call-service 'documents 'commit-one document (snapshot-version now) (text-change (snapshot-value now) changes) (hasheq 'label label))
           (error "The text cannot be changed here."))
         (when (moved? result) (go-to context (moved-caret result)))])
  (when (noted? its) (tell-person! (noted-words its)))
  (void))
(define document-argument (make-argument 'document document-handle-type))
(define (plain-title title) (string-replace (string-replace title "&" "") "\u2026" ""))
;; A command that changes the text. where: the menu, and its group and order there. arguments: what it asks for; edit is given their
;; values after the reading and the place.
(define (add-edit! name title help nothing where edit #:key [key #f] . arguments)
  (register! 'command name
             (make-command name (lambda (context document . values) (change! context document (plain-title title) nothing (lambda (d place) (apply edit d place values))))
                           #:title title #:help help #:applies org? #:arguments (cons document-argument arguments))
             #:scope here)
  (register! 'menu-item name (menu-item name (first where) (second where) (third where)) #:scope here)
  (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here)))

(define no-heading "There is no heading here.")
(define no-item "There is no list item here.")
(define no-table "There is no table here.")

(define (add-text-commands!)
  (register! 'menu 'org-format (menu-title "F&ormat" 25) #:scope here)
  (for ([m (in-list '(("bold" "&Bold" "*" "Mod+B" "bold") ("italic" "&Italic" "/" "Mod+I" "italic") ("underline" "&Underline" "_" "Mod+U" "underlined")
                      ("strikethrough" "&Strikethrough" "+" #f "struck through") ("code" "Inline &Code" "~" "Mod+Shift+C" "code")))]
        [k (in-naturals 1)])
    (define-values (name title mark key words) (apply values m))
    (register! 'command (string->symbol (string-append "org-" name))
               (make-command (string->symbol (string-append "org-" name))
                             (lambda (context document)
                               (define its (or (context-selection context) '(0 0)))
                               (change! context document (plain-title title) "Select some words first." (lambda (d _place) (toggle-mark d (first its) (second its) mark))))
                             #:title title #:help (format "Makes the selected words ~a, or no longer." words) #:applies org? #:arguments (list document-argument))
               #:scope here)
    (define id (string->symbol (string-append "org-" name)))
    (register! 'menu-item id (menu-item id 'org-format 10 (* 10 k)) #:scope here)
    (when key (register! 'key-binding (key-chord key) (invocation-template id '()) #:scope here)))
  (for ([level (in-list '(1 2 3 0))] [k (in-naturals 1)])
    (define name (if (zero? level) 'org-body-text (string->symbol (format "org-heading-~a" level))))
    (define title (if (zero? level) "Body &Text" (format "Heading &~a" level)))
    (register! 'command name
               (make-command name
                             (lambda (context document)
                               (define its (or (context-selection context) '(0 0)))
                               (change! context document (plain-title title) no-heading (lambda (d _place) (set-heading-level d (first its) (second its) level))))
                             #:title title
                             #:help (if (zero? level) "Makes the selected headings ordinary text." (format "Makes the selected lines headings of level ~a." level))
                             #:applies org? #:arguments (list document-argument))
               #:scope here)
    (register! 'menu-item name (menu-item name 'org-format 20 (* 10 k)) #:scope here)
    (register! 'key-binding (key-chord (format "Mod+Alt+~a" level)) (invocation-template name '()) #:scope here)))

(define (add-heading-commands!)
  (add-edit! 'org-move-up "Move Heading U&p" "Moves the heading at the caret, with all under it, before the one above it." "There is no heading of this level above it." '(org-format 25 10) move-heading-up)
  (add-edit! 'org-move-down "Move Heading Do&wn" "Moves the heading at the caret, with all under it, after the one below it." "There is no heading of this level below it." '(org-format 25 20) move-heading-down)
  (add-edit! 'org-deeper "Inc&rease Level" "Moves the list item at the caret, or else the heading with all under it, one level in." no-heading '(org-format 25 30)
             (lambda (d place) (if (item-at d place) (indent-item d place) (demote-heading d place))) #:key "Mod+]")
  (add-edit! 'org-higher "D&ecrease Level" "Moves the list item at the caret, or else the heading with all under it, one level out." "This heading is at the first level." '(org-format 25 40)
             (lambda (d place) (if (item-at d place) (outdent-item d place) (promote-heading d place))) #:key "Mod+[")
  (add-edit! 'org-set-tags "Ta&gs\u2026" "Says which tags the heading at the caret has." no-heading '(org-format 25 50)
             (lambda (d place words)
               (define tags (string-split words #px"[\\s:,]+"))
               (define wrong (findf (lambda (t) (not (regexp-match? #px"^(?:\\p{L}|\\p{N}|[_@#%])+$" t))) tags))
               (if wrong (format "\u201C~a\u201D cannot be a tag. Tags have letters, digits, _, @, # and %." wrong) (set-tags d place tags)))
             (make-argument 'tags string-type #:prompt "Tags, with spaces between them" #:default (now-there (lambda (d place) (string-join (tags-at d place) " "))))))

;; ---- tasks --------------------------------------------------------------------------------------------

(define (in-states d place word) (state-changed d place word (today) (clock-time)))
(define (to-next-state d place) (define word (next-state d place)) (if (eq? word 'nowhere) #f (in-states d place word)))
(define priorities '("A" "B" "C" "None"))
(define (day-edit word)
  (lambda (d place words)
    (define day (and (not (no-day? words)) (day-from-words words (today))))
    (if (or day (no-day? words)) (set-planning d place word day) (not-a-day words))))
(define day-prompt "(tomorrow, Friday, in 2 weeks, Dec 21, none)")
(define (add-task-commands!)
  (add-edit! 'org-next-state "Ne&xt State" "Gives the task at the caret its next state. One that repeats goes to its next date when it is done." no-heading '(org-format 30 10)
             to-next-state #:key "Mod+Shift+U")
  (add-edit! 'org-set-state "St&ate\u2026" "Gives the task at the caret the state that you choose." no-heading '(org-format 30 20)
             (lambda (d place word) (in-states d place (if (string=? word "None") #f word)))
             (make-argument 'state (one-of-type "state" (lambda (context) (append (settings-todo (org-text-settings (reading (text-of (context-value context))))) '("None")))) #:prompt "State"))
  (add-edit! 'org-set-priority "Priorit&y\u2026" "Says how much the task at the caret matters." no-heading '(org-format 30 30)
             (lambda (d place word) (set-priority d place (if (string=? word "None") #f word)))
             (make-argument 'priority (one-of-type "priority" priorities) #:prompt "Priority"))
  (add-edit! 'org-schedule "Sche&duled\u2026" "Says from which day on you mean to do the task at the caret." no-heading '(org-format 30 40) (day-edit "SCHEDULED")
             (make-argument 'day day-type #:prompt (string-append "Scheduled " day-prompt) #:default (now-there (lambda (d place) (planned-at d place "SCHEDULED")))))
  (add-edit! 'org-deadline "Dead&line\u2026" "Says when the task at the caret is due." no-heading '(org-format 30 50) (day-edit "DEADLINE")
             (make-argument 'day day-type #:prompt (string-append "Due " day-prompt) #:default (now-there (lambda (d place) (planned-at d place "DEADLINE")))))
  (add-edit! 'org-date "Date\u2026" "Puts a date at the caret, or changes the one that is there." "Say which day." '(org-format 50 10)
             (lambda (d place words)
               (define day (and (not (no-day? words)) (day-from-words words (today))))
               (cond [day (set-date d place day)] [(no-day? words) '()] [else (not-a-day words)]))
             (make-argument 'day day-type #:prompt "Date (tomorrow, Friday, in 2 weeks, Dec 21)" #:default (now-there date-at))))

;; ---- time ---------------------------------------------------------------------------------------------

;; The file says what is being timed in it. This is the document where something was timed last, so that it ends when a heading of another file is timed; a file that was closed
;; meanwhile keeps its open time, and says so when it is opened again.
(define timed-document (box #f))
(define (stop-in! document)
  (define now (with-handlers ([exn:fail? (lambda (_) #f)]) (call-service 'documents 'read document)))
  (define changes (and now (stop-timing (reading (text-of (snapshot-value now))) (today) (clock-time))))
  (when (string? changes) (error changes))
  (when (and (pair? changes) (not (call-service 'documents 'commit-one document (snapshot-version now) (text-change (snapshot-value now) changes) (hasheq 'label "Stop Timing"))))
    (error "The time in the other file could not be ended.")))
(define (start-timing! context document)
  (define other (unbox timed-document))
  (define (its-start d place) (start-timing d place (today) (clock-time)))
  ;; nothing ends in the other file when nothing can begin here
  (when (and other (not (equal? other document)) (pair? (its-start (reading (text-of (context-value context))) (place-in context)))) (stop-in! other))
  (change! context document "Start Timing" no-heading its-start)
  (set-box! timed-document document))
(define (timed-words context)
  (define its (context-derived context 'org-timed))
  (and its (let-values ([(title _place day time) (apply values its)]) (format "Timing \u201C~a\u201D since ~a" title (if (string=? day (today)) time (string-append (named day) " " time))))))
(define nothing-timed "Nothing in this file is being timed.")

(define (add-time-commands!)
  (register! 'derived 'org-timed (derived (lambda (value) (timed-in (reading (text-of value)))) 40) #:scope here)
  (register! 'command 'org-start-timing
             (make-command 'org-start-timing start-timing! #:title "Start Ti&ming" #:applies org? #:arguments (list document-argument)
                           #:help "Notes in the file from when on you work on the heading at the caret. What was timed before ends.")
             #:scope here)
  (register! 'menu-item 'org-start-timing (menu-item 'org-start-timing 'org-format 35 10) #:scope here)
  (add-edit! 'org-stop-timing "St&op Timing" "Notes when you stopped, and how long it took." nothing-timed '(org-format 35 20) (lambda (d _place) (stop-timing d (today) (clock-time))))
  (add-edit! 'org-cancel-timing "Forget This T&ime" "Takes away the time that is running, as if it had not been started." nothing-timed '(org-format 35 30) (lambda (d _place) (cancel-timing d)))
  (register! 'command 'org-go-to-timed
             (make-command 'org-go-to-timed (lambda (context) (let ([its (timed-in (reading (text-of (context-value context))))]) (if its (go-to context (second its)) (error nothing-timed))))
                           #:title "&Go to What Is Timed" #:help "Shows the heading that is being timed." #:applies org? #:repeatable? #f)
             #:scope here)
  (register! 'status-segment 'org-timed (status-segment timed-words 'org-go-to-timed 30) #:scope here)
  (register! 'menu-item 'org-go-to-timed (menu-item 'org-go-to-timed 'org-format 35 40) #:scope here)
  (add-edit! 'org-time-table "Table of Time\u2026" "Puts a table at the caret that says how long each heading of this file took." "There is no place for a table here." '(org-format 35 50)
             (lambda (d place period) (new-time-table d place (cdr (assoc period periods)) (today) (clock-time)))
             (make-argument 'period (one-of-type "period" (map car periods)) #:prompt "Time from"))
  (add-edit! 'org-update-time-tables "Update Tables of Time" "Counts again in all tables of time in this file." "There is no table of time in this file." '(org-format 35 60)
             (lambda (d _place) (update-time-tables d (today) (clock-time)))))

;; ---- lists and tables ---------------------------------------------------------------------------------

(define (add-list-commands!)
  (add-edit! 'org-new-item "&New Item" "Puts a list item below the one at the caret and all under it." no-item '(org-format 40 10) new-item #:key "Mod+Enter")
  (add-edit! 'org-tick "Tic&k" "Ticks the box of the item at the caret, or unticks it, and counts again what is done." "There is no box here." '(org-format 40 20) toggle-checkbox))
(define (this-moment) (string-append (today) " " (clock-time)))
(define (add-table-commands!)
  (register! 'menu 'org-table (menu-title "T&able" 28) #:scope here)
  (add-edit! 'org-new-table "&Insert Table\u2026" "Puts an empty table at the caret." "Say how many columns, from 1 to 50." '(org-table 10 10)
             (lambda (d place columns) (and (exact-integer? columns) (<= 1 columns 50) (new-table d place columns)))
             (make-argument 'columns number-type #:prompt "Number of columns" #:default (lambda (_) 3)))
  (add-edit! 'org-set-cell "&Edit Cell\u2026" "Changes what the cell at the caret says." "There is no table cell here." '(org-table 10 20) set-cell
             (make-argument 'text string-type #:prompt "What the cell says" #:default (now-there cell-text)))
  (add-edit! 'org-align-table "Line Up &Columns" "Makes the columns of the table at the caret as wide as what is in them." no-table '(org-table 10 30) align-table)
  (add-edit! 'org-row-above "Insert Row &Above" "Puts an empty row above this one." no-table '(org-table 20 10) (insert-row #t))
  (add-edit! 'org-row-below "Insert Row &Below" "Puts an empty row below this one." no-table '(org-table 20 20) (insert-row #f))
  (add-edit! 'org-column-left "Insert Column &Left" "Puts an empty column left of this one." no-table '(org-table 20 30) (insert-column #t))
  (add-edit! 'org-column-right "Insert Column &Right" "Puts an empty column right of this one." no-table '(org-table 20 40) (insert-column #f))
  (add-edit! 'org-row-up "Move Row &Up" "Moves this row above the one before it." no-table '(org-table 25 10) (move-row #t))
  (add-edit! 'org-row-down "Move Row &Down" "Moves this row below the one after it." no-table '(org-table 25 20) (move-row #f))
  (add-edit! 'org-move-column-left "Move Column Le&ft" "Moves this column before the one left of it." no-table '(org-table 25 30) (move-column #t))
  (add-edit! 'org-move-column-right "Move Column Ri&ght" "Moves this column after the one right of it." no-table '(org-table 25 40) (move-column #f))
  (add-edit! 'org-column-formula "Column &Formula\u2026" "Says how the column at the caret is worked out, and works out the table. An empty formula takes it away." no-table '(org-table 40 10)
             (lambda (d place words) ((set-table-formula #f) d place words (this-moment)))
             (make-argument 'formula string-type #:prompt "Formula for this column, such as $2*$3" #:default (now-there (formula-at #f))))
  (add-edit! 'org-cell-formula "Cell For&mula\u2026" "Says how the cell at the caret is worked out, and works out the table. An empty formula takes it away." "There is no table cell here." '(org-table 40 20)
             (lambda (d place words) ((set-table-formula #t) d place words (this-moment)))
             (make-argument 'formula string-type #:prompt "Formula for this cell, such as vsum(@2..@-1)" #:default (now-there (formula-at #t))))
  (add-edit! 'org-calculate-table "&Calculate Table" "Works out the formulas of the table at the caret." no-table '(org-table 40 30) (lambda (d place) (calculate-table d place (this-moment))))
  (add-edit! 'org-calculate-tables "Calculate All &Tables" "Works out the formulas of all tables of this file, one after another." "No table of this file has formulas." '(org-table 40 40)
             (lambda (d place) (calculate-tables d place (this-moment))))
  (add-edit! 'org-rule-below "Insert Li&ne Below" "Draws a line below this row." no-table '(org-table 20 50) insert-rule)
  (add-edit! 'org-delete-row "Delete Ro&w" "Takes away this row, with what is in it." no-table '(org-table 30 10) delete-row)
  (add-edit! 'org-delete-column "Delete Col&umn" "Takes away this column, with what is in it." no-table '(org-table 30 20) delete-column))

;; A click on a box ticks it.
(define (box-at d place)
  (define s (org-text-text d))
  (define from (line-start s place))
  (define m (regexp-match-positions #px"^[ \t]*((?:[-+*]|[0-9]+[.)])[ \t]+(?:\\[@[^]]*\\][ \t]*)?\\[[ Xx-]\\])" s from (line-end s from (string-length s))))
  (define range (and m (second m)))
  (and range (<= (car range) place) (< place (cdr range)) (let ([item (item-at d place)]) (and item (= (line-start s (node-begin item)) from))) range))

;; -------------------------------------------------------------------------------------------------------

(define (start _grants)
  (register! 'document-kind 'org
             (make-text-kind 'org #:doc "An Org file." #:files '("*.org") #:examples '("* TODO Call the printer\n- [ ] ask about paper\n")))
  (register! 'derived 'org (derived work-out-looks 40) #:scope here)
  (register! 'derived 'org-headings (derived work-out-headings 40) #:scope here)
  (register! 'selection-decorations 'org shown #:scope here)
  (register! 'text-outline 'org outline #:scope here)
  (register! 'command 'org-go-to
             (make-command 'org-go-to go-to #:title "Go to a Place in This File" #:help "Shows the place that a link in this file leads to." #:applies org?
                           #:arguments (list (make-argument 'place number-type)) #:repeatable? #f)
             #:scope here)
  (register! 'command 'org-press-box
             (make-command 'org-press-box (lambda (context place document) (change! context document "Tick" "There is no box here." (lambda (d _place) (toggle-checkbox d place))))
                           #:title "Tick This Box" #:help "Ticks the box that was clicked, or unticks it." #:applies org? #:repeatable? #f
                           #:arguments (list (make-argument 'place number-type) document-argument))
             #:scope here)
  (register! 'text-links 'org link-at #:scope here)
  ;; Of files that need not be open, so none of them takes a place among the readings that are kept.
  (register! 'text-tasks 'org (task-format (lambda (s) (tasks-in (read-document s with-characters)))
                                           (lambda (s place what) (task-change (read-document s with-characters) place what (today) (clock-time)))
                                           (lambda (s task) (task-added (read-document s with-characters) task))
                                           (lambda (s) (dates-in (read-document s with-characters)))))
  (register! 'text-sections 'org (section-format (lambda (s place) (section-at (reading s) place))
                                                 (lambda (s) (headings-for-moving (read-document s with-characters)))
                                                 (lambda (s place to to-place) (section-moved (read-document s with-characters) place (read-document to with-characters) to-place))))
  ;; An archive opens as an Org file does. It is a kind of its own so that it is not listed among the notes, and what is in it is no task.
  (register! 'document-kind 'org-archive (make-text-kind 'org-archive #:parent 'org #:doc "An archive of an Org file." #:files '("*.org_archive")))
  (register! 'text-archives 'org (archive-format (lambda (s) (finished-sections (read-document s with-characters)))
                                                 (lambda (s places name) (archived (read-document s with-characters) places name (string-append (named (today)) " " (clock-time))))))
  (add-text-commands!)
  (add-heading-commands!)
  (add-task-commands!)
  (add-time-commands!)
  (add-list-commands!)
  (add-table-commands!)
  (add-agenda! (lambda (s) (read-document s with-characters)) to-next-state (day-edit "SCHEDULED") (day-edit "DEADLINE"))
  (add-exports! (lambda (s) (read-document s with-characters)) here org?)
  (add-code! reading change! here org?)
  (add-tangling! reading here org?))
