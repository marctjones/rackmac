#lang racket/base
;; What the assistant can do, as the tools that its model is told of (docs/ASSISTANT.md). Each says which level it needs. None of them reaches the network, or a
;; file but those of parts; what changes something shows the person what it is and waits for the answer. A tool raises an exn:fail:user for what went wrong,
;; and the model is told that.
(require racket/contract/base racket/file racket/list racket/path racket/string
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" names-for-parts) (only-in "../rackmac-kernel/part/text.rkt" document?) (only-in "../rackmac-kernel/part/undo.rkt" assistant-source?)
         "../rackmac-kernel/part/documents.rkt" "../rackmac-llm/turns.rkt" "approvals.rkt" "assistant-access.rkt" "assistant-changes.rkt" "assistant-review.rkt" "assistant-tool-list.rkt" "commands.rkt" "document-pane.rkt" "document-words.rkt" "entries.rkt" "own-command.rkt" "parts.rkt" "settings.rkt" "start.rkt"
         "versions.rkt" "what-does-this.rkt" "window.rkt" "workspace.rkt")
(provide
 (contract-out
  [tools-for (-> level? (listof tool-description?))]
  ;; The answer for the model. documents: the numbers of those that the person gave it. It waits while the person is asked.
  ;; from: the tools that there are.
  [run-tool (->* (tool-call? level? (listof exact-positive-integer?)) (#:from (listof listed?)) tool-result?)]
  [changes-at-once? (-> boolean?)]                                     ; whether changes to documents are made without asking first
  [run-at-once? (-> tool-call? boolean?)]                              ; one that can be done while the model still writes the rest of its answer
  [not-allowed string?]                                                ; what the model is told when the person says no
  [document-title (-> exact-positive-integer? (or/c #f string?))]))    ; #f when it is not open any more

(define (fail text . arguments) (raise-user-error (apply format text arguments)))

;; ---- how a tool is called ----------------------------------------------------------------------------

(define (described t) (tool-description (listed-name t) (listed-help t) (listed-schema t)))
(define (field-value f input)
  (define v (hash-ref input (first f) #f))
  (define left-out? (pair? (second f)))
  (define (pairs a b)
    (and (list? v) (pair? v) (andmap (lambda (h) (and (hash? h) (string? (hash-ref h a #f)) (string? (hash-ref h b #f)))) v)
         (for/list ([h (in-list v)]) (cons (hash-ref h a) (hash-ref h b)))))
  (cond [(and left-out? (or (not v) (eq? v 'null))) #f]
        [else (or (case (if left-out? (first (second f)) (second f))
                    [(string) (and (string? v) v)]
                    [(integer) (and (exact-integer? v) v)]
                    [(changes) (pairs 'old_text 'new_text)]
                    [(files) (pairs 'name 'text)]
                    [(cells) (pairs 'cell 'content)]
                    [else (if (hash-has-key? input (first f)) (box v) #f)])       ; anything: a value that may be #f
                  (fail "~a is missing, or is not what it has to be: ~a" (first f) (third f)))]))

(define (tools-for level) (for/list ([t (in-list assistant-list)] #:when (level-allows? level (listed-needs t))) (described t)))
(define (run-tool call level documents #:from [its assistant-list])
  (define t (findf (lambda (t) (equal? (listed-name t) (tool-call-name call))) its))
  (define input (tool-call-input call))
  (define (answer text error?) (tool-result (tool-call-id call) text error?))
  (define (run) (apply (hash-ref runs (listed-name t)) documents (for/list ([f (in-list (listed-fields t))]) (field-value f input))))
  (cond [(not (and t (level-allows? level (listed-needs t)))) (answer "There is no such tool in this conversation." #t)]
        [(not input) (answer "The input was no valid JSON object. Call the tool again." #t)]
        [else (with-handlers ([exn:fail? (lambda (e) (answer (exn-message e) #t))])
                ;; one question to the person at a time, whoever asks: none may take the place of another as they press a button
                (answer (if (and (listed-asks? t) (not (run-at-once? call))) (in-turn run) (run)) #f))]))
(define (changes-at-once?) (not (setting-now 'assistant.ask-first)))
(define (run-at-once? call)
  (define r (and (member (tool-call-name call) '("change_document" "change_cells")) (changes-at-once?) (tool-call-input call)
                 (let ([number (hash-ref (tool-call-input call) 'document #f)]) (and (exact-positive-integer? number) (record-of number)))))
  (and r (not (program? r))))

(define not-allowed "The person did not allow it. Nothing was changed. Ask what they want instead of trying the same again.")

;; ---- documents ----------------------------------------------------------------------------------------

(define (record-of number) (workspace-document (current-workspace) number))
(define (document-title number) (let ([r (record-of number)]) (and r (or (document-name r) "Untitled"))))
(define (given number documents)
  (or (and (memv number documents) (record-of number)) (fail "Document ~a is not one that the person gave you, or it is closed." number)))
;; As the model reads it (document-words.rkt), or #f for what is no text, such as a workbook.
(define (reading-in record) (let ([v (document-record-value record)]) (and (document? v) (reading-of v))))

;; For who may read all that is open: each with its file, since a program from outside can have use for that.
(define (view-with number)
  (or (for/first ([(id v) (in-hash (workspace-views (current-workspace)))] #:when (eqv? (view-state-ref v) number)) id) (fail "The document was closed.")))
(define (list-documents documents)
  (define front (let* ([w (current-workspace)] [view (active-view w)]) (and view (view-state-ref (view-of w view)))))
  (define lines
    (for*/list ([number (in-list documents)] [r (in-value (record-of number))] #:when r)
      (define source (document-record-source r))
      (format "~a ~s~a~a~a" number (document-title number) (if (path? source) (format ", ~a" source) ", in no file yet")
              (if (document-modified? r) ", with changes that are not saved" "") (if (eqv? number front) ", in front" ""))))
  (if (null? lines) "No document is open." (string-join lines "\n")))

(define most-lines 1500)
(define most-characters 150000)
(define (read-document documents number from)
  (define r (given number documents))
  (define reading (reading-in r))
  (define words (if reading (reading-words reading) (or (words-of-view (current-workspace) (view-with number)) (fail "The text of this document cannot be read, or not yet."))))
  (define lines (string-split words "\n" #:trim? #f))
  (define start (max 1 (or from 1)))
  (define-values (taken _size)
    (for/fold ([taken '()] [size 0]) ([l (in-list (if (> start (length lines)) '() (drop lines (sub1 start))))] [_ (in-range most-lines)] #:break (> size most-characters))
      (values (cons l taken) (+ size (string-length l) 1))))
  (define end (+ start (length taken) -1))
  (define (size-of lines) (for/sum ([l (in-list lines)]) (add1 (string-length l))))
  (define begins (size-of (take lines (min (length lines) (sub1 start)))))
  (define notes (if reading (reading-notes reading begins (+ begins (size-of taken))) '()))
  (string-append (format "~a, lines ~a to ~a of ~a~a\n\n" (document-title number) start end (length lines)
                         (cond [(read-only-document? r) "; it can be read and not changed"] [reading ""] [(cells-change? r) "; its cells are changed with change_cells"] [else "; it can be read and not changed"]))
                 (string-join (reverse taken) "\n")
                 (if (null? notes) "" (string-append "\n\n[What the notes on these lines say. It can be read and not changed.]\n" (string-join notes "\n")))))

;; Where each old text is, as edits. It has to be there once, so that nothing is changed that was not meant.
(define (edits-for text changes)
  (define edits
    (for/list ([c (in-list changes)])
      (define old (car c))
      (when (string=? old "") (unless (string=? text "") (fail "old_text may be empty only in an empty document. To insert, repeat the words beside the place in both.")))
      (define places (if (string=? old "") '((0 . 0)) (regexp-match-positions* (regexp-quote old) text)))
      (case (length places)
        [(0) (fail "This text is not in the document as it is now: ~s" (short old))]
        [(1) (list (car (first places)) (cdr (first places)) (string->immutable-string (regexp-replace* #rx"\r\n?" (cdr c) "\n")))]
        [else (fail "This text is in the document ~a times. Give more of the words round it: ~s" (length places) (short old))])))
  (define sorted (sort edits < #:key first))
  (for ([a (in-list sorted)] [b (in-list (if (null? sorted) '() (rest sorted)))]) (when (> (second a) (first b)) (fail "Two of the changes overlap.")))
  sorted)
(define (short s) (if (> (string-length s) 80) (string-append (substring s 0 80) "\u2026") s))
;; The text of a part of the person's is a program, and what a program becomes they always see first.
(define (program? record) (let ([source (document-record-source record)]) (and (path? source) (part-of-file source) #t)))

(define (change-document documents number changes why)
  (define (now)
    (define r (given number documents))
    (when (read-only-document? r) (fail "This document can be read here, and not changed."))
    (when (cells-change? r) (fail "This is a spreadsheet. Change its cells with change_cells."))
    (unless (reading-in r) (fail "The assistant can change the text of notes, Word documents, code and other text. This document it can only read."))
    r)
  (define before (now))
  (define text (reading-words (reading-in before)))
  (define after (with-edits text (edits-for text changes)))
  (define name (document-title number))
  (cond
    [(equal? text after) (fail "This would change nothing.")]
    [(or (and (changes-at-once?) (not (program? before)))
         (allowed? (format "Change \u201c~a\u201d?" name) #:why (or why "") #:shows (difference text after) #:yes "Make the Change"))
     ;; the person may have typed meanwhile: the same words are looked for again, and not the places
     (define r (now))
     (define w (current-workspace))
     (define view (view-with number))
     (define reading (reading-in r))
     (define edits (edits-for (reading-words reading) changes))
     (define all?
       (for/fold ([base (document-record-version r)] [made '()] #:result (as-asked? (reverse made) (with-edits (reading-words reading) edits)))
                 ([step (in-list (reading-steps reading edits))])
         (define done (sync (run-command-evt 'assistant-change (make-context w #:view view) #:arguments (list step base))))
         (unless (eq? done 'done) (fail "~a: ~a" (if (null? made) "The change was not made" "Only a part of the change was made. Read the document again") done))
         (define its (or (call-service 'documents 'since number base) '()))
         (values (if (null? its) base (commit-version (last its))) (append (reverse its) made))))
     (if all?
         "The change is made and marked in the text."
         (fail "Not all of this could be changed as you asked. Words such as those of a field, a table of contents or a protected part stay as they are. Read the document again to see how it is now."))]
    [else not-allowed]))

;; Whether its cells can be changed by name: its kind has a command for it.
(define (cells-change? record) (and (resolve 'command 'change-cells-by-name (context-scope (make-context (current-workspace) #:view (view-with (document-record-ref record))))) #t))
(define (change-cells documents number sheet cells why)
  (define r (given number documents))
  (when (read-only-document? r) (fail "This document can be read here, and not changed."))
  (unless (cells-change? r) (fail "This is no spreadsheet that can be changed. Use change_document for a text."))
  (define its (for/list ([c (in-list cells)]) (cons (string->immutable-string (car c)) (string->immutable-string (cdr c)))))
  (define in (and sheet (string->immutable-string sheet)))
  (define (shown) (string-join (for/list ([c (in-list its)]) (format "~a~a: ~a" (if in (string-append in " ") "") (car c) (if (string=? (cdr c) "") "(empty)" (cdr c)))) "\n"))
  (cond
    [(or (changes-at-once?) (allowed? (format "Change \u201c~a\u201d?" (document-title number)) #:why (or why "") #:shows (shown) #:yes "Make the Change"))
     (define before (document-record-version (given number documents)))
     (define done (sync (run-command-evt 'change-cells-by-name (make-context (current-workspace) #:view (view-with number)) #:arguments (list in its (request-note)))))
     (unless (eq? done 'done) (fail "The change was not made: ~a" done))
     "The change is made. If formulas depend on these cells, read the document again to see what they show now."]
    [else not-allowed]))

;; Whether the document says now what it was to say. When the person did something to it meanwhile that is not known, and is taken to be so.
(define (as-asked? commits words)
  (or (null? commits) (ormap (lambda (c) (not (assistant-source? (hash-ref (commit-note c) 'source #f)))) commits)
      (equal? (reading-words (reading-of (commit-after (last commits)))) words)))

;; ---- how Rackmac works -----------------------------------------------------------------------------------

(define most-found 40)
(define (search-rackmac _documents words)
  (define wanted (string-split (string-foldcase words)))
  (when (null? wanted) (fail "Give at least one word."))
  (define found
    (for*/list ([t (in-list (things))]
                [line (in-value (format "~a ~s: ~a. ~a" (thing-kind t) (thing-key t) (thing-title t) (or (thing-help t) "")))]
                #:when (let ([its (string-foldcase line)]) (andmap (lambda (w) (string-contains? its w)) wanted)))
      line))
  (cond [(null? found) "Nothing has all of these words."]
        [else (string-append (string-join (take found (min most-found (length found))) "\n")
                             (if (> (length found) most-found) (format "\nand ~a more; use more words" (- (length found) most-found)) ""))]))

(define (describe-thing _documents kind key)
  (define t (or (findf (lambda (t) (and (equal? (symbol->string (thing-kind t)) kind) (equal? (format "~a" (thing-key t)) key))) (things)) (fail "There is no ~a ~a. Look for it with search_rackmac." kind key)))
  (string-join (cons (format "~a. ~a" (thing-title t) (or (thing-help t) "")) (thing-lines-in-words t)) "\n"))

(define (list-parts _documents)
  (string-join
   (append (for/list ([p (in-list (in-window own-parts))])
             (format "~a, the person's own~a: ~a; asks for ~s~a" (own-part-id p) (if (own-part-copy p) ", a copy of Rackmac's" "") (own-part-state p) (own-part-requests p)
                     (if (own-part-problem p) (string-append "; last problem: " (own-part-problem p)) "")))
           (for/list ([id (in-list (shipped-parts))]) (format "~a, Rackmac's own" id))
           (for/list ([(library names) (in-hash (names-for-parts))]) (format "library ~a: ~a" library (string-join (map symbol->string (sort names symbol<?)) " "))))
   "\n"))

;; The folder of the part with this name: the person's, or Rackmac's own.
(define (own-folder id) (for/first ([p (in-list (in-window own-parts))] #:when (eq? (own-part-id p) id)) (own-part-path p)))
(define (shipped-part-folder id) (and (memq id (shipped-parts)) (build-path shipped-folder (symbol->string id))))
(define (id-of name) (if (regexp-match? #px"^[a-z][a-z0-9-]{0,60}$" name) (string->symbol name) (fail "The name of a part is small letters, digits and hyphens.")))
;; name -> text, of the files that a part can have.
(define (files-in folder)
  (for/hash ([f (in-list (directory-list folder))] #:when (or (equal? (path->string f) "part.rktd") (path-has-extension? f #".rkt"))) (values (path->string f) (file->string (build-path folder f)))))
(define (read-part _documents name file)
  (define id (id-of name))
  (define files (files-in (or (own-folder id) (shipped-part-folder id) (fail "There is no part ~a." id))))
  (cond [file (hash-ref files file (lambda () (fail "The part has no file ~a. It has: ~a" file (string-join (hash-keys files) ", "))))]
        [else (string-join (cons (format "It has these files: ~a" (string-join (sort (hash-keys files) string<?) ", ")) (list "part.rktd:" (hash-ref files "part.rktd" ""))) "\n")]))

(define (recent-problems _documents)
  (define its (for/list ([r (in-list (recent-reports 100))] #:unless (eq? (report-level r) 'info)) (format "~a, ~a, ~a: ~a" (owner-id (report-owner r)) (report-level r) (report-subject r) (report-message r))))
  (if (null? its) "None." (string-join (take its (min 30 (length its))) "\n")))

;; A new part, another version of one of the person's, or a changed copy of one of Rackmac's own, as files that are not on the disk until the person has seen them.
;; Then the usual question asks what the part may reach, and allows exactly these files.
(define (propose-part _documents name files why)
  (when (safe-mode?) (fail "Rackmac is in safe mode, where only its own parts are on."))
  (define id (id-of name))
  (define own (own-folder id))
  (define its-own (shipped-part-folder id))
  (define before (cond [own (files-in own)] [its-own (files-in its-own)] [else (hash)]))
  (for ([f (in-list files)])
    (unless (or (equal? (car f) "part.rktd") (regexp-match? #px"^[A-Za-z0-9][A-Za-z0-9_-]{0,60}[.]rkt$" (car f))) (fail "A part has part.rktd and files that end in .rkt, all in one folder: ~s" (car f)))
    ;; one that runs apart from the question of what it may reach is refused by the loader too
    (when (and its-own (not own) (equal? (car f) "part.rktd")) (fail "The first copy of one of Rackmac's own parts keeps its part.rktd. Leave that file out.")))
  (define after (for/fold ([h before]) ([f (in-list files)]) (hash-set h (car f) (cdr f))))
  (unless (hash-has-key? after "part.rktd") (fail "A new part needs a part.rktd, such as (part 1 (id ~a))." id))
  (check-manifest! id (hash-ref after "part.rktd"))
  (when (equal? before after) (fail "These files are as they are already."))
  (when own (for ([(f _) (in-hash before)]) (check-not-being-written! (build-path own f))))
  (define changed (for/list ([f (in-list (sort (hash-keys after) string<?))] #:unless (equal? (hash-ref after f) (hash-ref before f #f))) f))
  (define shows
    (string-join (for/list ([f (in-list changed)])
                   (define old (hash-ref before f #f))
                   (format "==== ~a~a ====\n~a" f (if old ", what differs" ", new") (if old (difference old (hash-ref after f)) (hash-ref after f))))
                 "\n\n"))
  (define title (cond [own "Change your part \u201c~a\u201d?"] [its-own "Use a changed copy of Rackmac\u2019s part \u201c~a\u201d?"] [else "Add the part \u201c~a\u201d?"]))
  (cond
    [(not (allowed? (format title id) #:why why #:shows shows #:yes "Continue\u2026")) not-allowed]
    [else
     (when own
       (for ([(f _) (in-hash before)]) (check-not-being-written! (build-path own f)))
       (unless (equal? (files-in own) before) (fail "The part's files were changed meanwhile. Read them again.")))
     (define folder (cond [own own] [its-own (copy-of-shipped! id)] [else (build-path (parts-folder) name)]))
     (when (and (not own) (not its-own) (directory-exists? folder)) (fail "There is a folder with this name already."))
     (make-directory* folder)
     (disown-part! id)      ; what the assistant wrote is asked about as somebody else's, until the person says that it is theirs
     (for ([f (in-list changed)])
       (define path (build-path folder f))
       (define bytes (string->bytes/utf-8 (hash-ref after f)))
       (when (file-exists? path) (when (keeps-versions? path) (saved! path (cons (file->bytes path) (file-or-directory-modify-seconds path)) bytes)))
       (write-whole-file! path bytes))
     (turn-on! id folder)]))

(define (check-manifest! id text)
  (define folder (make-temporary-directory "rackmac-part-~a"))
  (dynamic-wind
   void
   (lambda ()
     (display-to-file text (build-path folder "part.rktd"))
     (display-to-file "" (build-path folder "main.rkt"))
     (define-values (manifest _hash) (read-part-manifest folder))
     (unless (eq? (part-manifest-id manifest) id) (fail "The id in part.rktd has to be ~a." id)))
   (lambda () (delete-directory/files folder))))
;; What the person has typed into a part's file and not saved.
(define (check-not-being-written! path)
  (for ([(number r) (in-hash (workspace-documents (current-workspace)))] #:when (equal? (document-record-source r) path))
    (when (document-modified? r) (fail "The person is changing ~a and has not saved it. Ask them to." path))))

;; Asks what the part may reach, by the window that asks this for every part, and says how it ended.
(define (turn-on! id folder)
  (define allowed (make-semaphore))
  (in-window (lambda () (load-with-approval! folder #:owner (open-shell!) #:on-allowed (lambda (_id) (semaphore-post allowed)))))
  (define (still-asking?) (in-window (lambda () (or (asked-now? id) (and (asking-window) #t)))))
  (let wait ()
    (cond [(sync/timeout 0.3 allowed) "The part is on."]
          [(still-asking?) (wait)]
          [(or (sync/timeout 0 allowed) (in-window (lambda () (for/or ([p (in-list (own-parts))]) (and (eq? (own-part-id p) id) (eq? (own-part-state p) 'on)))))) "The part is on."]
          [else
           (define p (findf (lambda (p) (eq? (own-part-id p) id)) (in-window own-parts)))
           (fail "The part is written and is not on: ~a" (or (and p (own-part-problem p)) "the person did not turn it on."))])))

(define (propose-setting _documents name value why)
  (define key (string->symbol name))
  (when (regexp-match? #rx"^(assistant|services)[.]" name) (fail "Only the person changes this setting."))
  (define spec (let ([e (registry-lookup 'setting key)]) (if e (entry-value e) (fail "There is no setting ~a. Look for it with search_rackmac." name))))
  (define given (unbox value))
  ;; what is a symbol in Rackmac comes as a string
  (define v (or (for/first ([o (in-list (if (string? given) (list (string->immutable-string given) (string->symbol given)) (list given)))]
                            #:when (with-handlers ([exn:fail? (lambda (_) #f)]) (contract (setting-spec-contract spec) o 'x 'y) #t)) (box o))
                (fail "The setting does not take this value. ~a" (setting-spec-doc spec))))
  (cond [(allowed? (format "Change the setting \u201c~a\u201d?" name) #:why why #:shows (format "~a\n\nnow:  ~s\nthen: ~s" (setting-spec-doc spec) (setting-now key) (unbox v)) #:yes "Change It")
         (in-window (lambda () (set-setting! key (unbox v))))
         "The setting is changed. The person can change it back in Settings."]
        [else not-allowed]))

(define (propose-command _documents name why)
  (define key (string->symbol name))
  (when (regexp-match? #rx"^assistant" name) (fail "Only the person runs this command."))
  (define c (let ([e (registry-lookup 'command key)]) (if e (entry-value e) (fail "There is no command ~a. Look for it with search_rackmac." name))))
  (cond [(allowed? (format "Run the command \u201c~a\u201d?" (thing-title (thing 'command key))) #:why why #:shows (command-help c) #:yes "Run It")
         ;; as if the person had chosen it: it asks them for what else it needs, and a failure is told to them
         (in-window (lambda () (run-from-window! (active-view (current-workspace)) key)))
         "The command was started. What it did, the person sees."]
        [else not-allowed]))

;; ---- all of them -------------------------------------------------------------------------------------------

;; Each is given the documents, and the values of the tool's fields in order, #f for one that is left out.
(define runs
  (hash "list_documents" list-documents "read_document" read-document "change_document" change-document "change_cells" change-cells
        "search_rackmac" search-rackmac "describe" describe-thing "list_parts" list-parts "read_part" read-part "recent_problems" recent-problems
        "propose_part" propose-part "change_setting" propose-setting "run_command" propose-command))
