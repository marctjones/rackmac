#lang racket/base
;; What the assistant can do, as the tools that its model is told of (docs/ASSISTANT.md). Each says which level it needs. None of them reaches the network, or a
;; file but those of parts; what changes something shows the person what it is and waits for the answer. A tool raises an exn:fail:user for what went wrong,
;; and the model is told that.
(require racket/contract/base racket/file racket/list racket/path racket/string
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" names-for-parts) (only-in "../rackmac-kernel/part/text.rkt" document? document-properties document-text property-set-count rope->string)
         "../rackmac-llm/main.rkt" "approvals.rkt" "assistant-access.rkt" "assistant-review.rkt" "commands.rkt" "entries.rkt" "own-command.rkt" "parts.rkt" "settings.rkt" "start.rkt"
         "versions.rkt" "what-does-this.rkt" "window.rkt" "workspace.rkt")
(provide assistant-change
 (contract-out
  [tools-for (-> level? (listof tool-description?))]
  ;; The answer for the model. documents: the numbers of those that the person gave it. It waits while the person is asked.
  [run-tool (-> tool-call? level? (listof exact-positive-integer?) tool-result?)]
  [document-title (-> exact-positive-integer? (or/c #f string?))]))    ; #f when it is not open any more

(define (fail text . arguments) (raise-user-error (apply format text arguments)))

;; ---- how a tool is written ----------------------------------------------------------------------------

;; fields: (list name type what) each, all of them needed but those whose type is in a list. type: 'string, 'integer, or 'changes or 'files, lists of two strings.
;; run: is given the documents, and the fields' values in order, #f for one that is left out.
(struct tool (name needs help fields run))
(define (pair-schema a b) (hasheq 'type "array" 'items (hasheq 'type "object" 'properties (hasheq a (hasheq 'type "string") b (hasheq 'type "string")) 'required (list (symbol->string a) (symbol->string b)))))
(define (field-schema f)
  (define type (if (pair? (second f)) (first (second f)) (second f)))
  (hash-set (case type [(string) (hasheq 'type "string")] [(integer) (hasheq 'type "integer")] [(changes) (pair-schema 'old_text 'new_text)] [(files) (pair-schema 'name 'text)] [else (hasheq)])
            'description (third f)))
(define (described t)
  (tool-description (tool-name t) (tool-help t)
                    (hasheq 'type "object" 'properties (for/hasheq ([f (in-list (tool-fields t))]) (values (first f) (field-schema f)))
                            'required (for/list ([f (in-list (tool-fields t))] #:unless (pair? (second f))) (symbol->string (first f))))))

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
                    [else (if (hash-has-key? input (first f)) (box v) #f)])       ; anything: a value that may be #f
                  (fail "~a is missing, or is not what it has to be: ~a" (first f) (third f)))]))

(define (tools-for level) (for/list ([t (in-list tools)] #:when (level-allows? level (tool-needs t))) (described t)))
(define (run-tool call level documents)
  (define t (findf (lambda (t) (equal? (tool-name t) (tool-call-name call))) tools))
  (define input (tool-call-input call))
  (define (answer text error?) (tool-result (tool-call-id call) text error?))
  (cond [(not (and t (level-allows? level (tool-needs t)))) (answer "There is no such tool in this conversation." #t)]
        [(not input) (answer "The input was no valid JSON object. Call the tool again." #t)]
        [else (with-handlers ([exn:fail? (lambda (e) (answer (exn-message e) #t))])
                (answer (apply (tool-run t) documents (for/list ([f (in-list (tool-fields t))]) (field-value f input))) #f))]))

(define not-allowed "The person did not allow it. Nothing was changed. Ask what they want instead of trying the same again.")

;; ---- documents ----------------------------------------------------------------------------------------

(define (record-of number) (workspace-document (current-workspace) number))
(define (document-title number) (let ([r (record-of number)]) (and r (or (document-name r) "Untitled"))))
(define (given number documents)
  (or (and (memv number documents) (record-of number)) (fail "Document ~a is not one that the person gave you, or it is closed." number)))
(define (text-of record)
  (define v (document-record-value record))
  (if (document? v) (rope->string (document-text v)) (present-text v)))
;; A text without properties: a note, code, any file of plain text. What else a text says, such as tracked changes, a change of the words alone would lose.
(define (plain? record) (let ([v (document-record-value record)]) (and (document? v) (zero? (property-set-count (document-properties v))))))

(define most-lines 1500)
(define most-characters 150000)
(define (read-document documents number from)
  (define r (given number documents))
  (define lines (string-split (text-of r) "\n" #:trim? #f))
  (define start (max 1 (or from 1)))
  (define-values (taken _size)
    (for/fold ([taken '()] [size 0]) ([l (in-list (if (> start (length lines)) '() (drop lines (sub1 start))))] [_ (in-range most-lines)] #:break (> size most-characters))
      (values (cons l taken) (+ size (string-length l) 1))))
  (define end (+ start (length taken) -1))
  (string-append (format "~a, lines ~a to ~a of ~a~a\n\n" (document-title number) start end (length lines)
                         (cond [(or (read-only-document? r) (not (plain? r))) "; it can be read and not changed"] [else ""]))
                 (string-join (reverse taken) "\n")))

;; Where each old text is, as edits. It has to be there once, so that nothing is changed that was not meant.
(define (edits-for text changes)
  (define edits
    (for/list ([c (in-list changes)])
      (define old (car c))
      (when (string=? old "") (unless (string=? text "") (fail "old_text may be empty only in an empty document. To insert, repeat the words beside the place in both.")))
      (define places (if (string=? old "") '((0 . 0)) (regexp-match-positions* (regexp-quote old) text)))
      (case (length places)
        [(0) (fail "This text is not in the document as it is now: ~s" (short old))]
        [(1) (list (car (first places)) (cdr (first places)) (string->immutable-string (cdr c)))]
        [else (fail "This text is in the document ~a times. Give more of the words round it: ~s" (length places) (short old))])))
  (define sorted (sort edits < #:key first))
  (for ([a (in-list sorted)] [b (in-list (if (null? sorted) '() (rest sorted)))]) (when (> (second a) (first b)) (fail "Two of the changes overlap.")))
  sorted)
(define (short s) (if (> (string-length s) 80) (string-append (substring s 0 80) "\u2026") s))
(define (with-edits text edits)
  (define-values (pieces at)
    (for/fold ([pieces '()] [at 0]) ([e (in-list edits)]) (values (list* (third e) (substring text at (first e)) pieces) (second e))))
  (string-append* (reverse (cons (substring text at) pieces))))

;; One step of Undo, with a name of its own there.
(define-command (assistant-change [edits text-edits-type] [version number-type])
  #:title "Assistant\u2019s Change" #:help "Makes a change to the text that the assistant offered."
  #:applies (lambda (ctx) (document? (context-value ctx))) #:repeatable? #f
  (edit-document! ctx edits #:base version #:label "Assistant\u2019s Change"))

(define (change-document documents number changes why)
  (define (now)
    (define r (given number documents))
    (when (read-only-document? r) (fail "This document can be read here, and not changed."))
    (unless (plain? r) (fail "The assistant can change notes, code and other plain text. This document it can only read."))
    r)
  (define before (now))
  (define text (text-of before))
  (define after (with-edits text (edits-for text changes)))
  (define name (document-title number))
  (cond
    [(equal? text after) (fail "This would change nothing.")]
    [(or (not (setting-now 'assistant.ask-first))
         (allowed? (format "Change \u201c~a\u201d?" name) #:why why #:shows (difference text after) #:yes "Make the Change"))
     ;; the person may have typed meanwhile: the same words are looked for again, and not the places
     (define r (now))
     (define w (current-workspace))
     (define view (or (for/first ([(id v) (in-hash (workspace-views w))] #:when (eqv? (view-state-ref v) number)) id) (fail "The document was closed.")))
     (define done (sync (run-command-evt 'assistant-change (make-context w #:view view) #:arguments (list (edits-for (text-of r) changes) (document-record-version r)))))
     (unless (eq? done 'done) (fail "The change was not made: ~a" done))
     "The change is made. It is one step of Undo, and the file is not saved."]
    [else not-allowed]))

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
  (define (still-asking?) (in-window (lambda () (and (asking-window) #t))))
  (let wait ()
    (cond [(sync/timeout 0.3 allowed) "The part is on."]
          [(still-asking?) (wait)]
          [(sync/timeout 0 allowed) "The part is on."]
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

(define why '(why string "In one or two sentences for the person, what this does and why."))
(define tools
  (list
   (tool "read_document" 'read "Reads one of the documents that the person gave you, as it is now, by its number. A long one comes in parts."
         '((document integer "The document's number.") (from_line (integer) "The first line to read, from 1. Leave it out to begin at the start.")) read-document)
   (tool "change_document" 'content
         "Offers changes to a document of plain text. The person sees what differs and allows it or not. Put all that belongs together into one call. Each old_text has to be in the document exactly once, word for word."
         `((document integer "The document's number.") (changes changes "Each puts new_text in the place of old_text.") ,why) change-document)
   (tool "search_rackmac" 'programming "Finds commands, keys, settings, parts, panels, services and names for parts by words in their title, name or description."
         '((words string "Words that all have to be in it.")) search-rackmac)
   (tool "describe" 'programming "Says of one thing that search_rackmac found what it does, which part made it, and which others change it."
         '((kind string "Its kind, such as command.") (key string "Its name, as search_rackmac gave it.")) describe-thing)
   (tool "list_parts" 'programming "Lists all parts, how each of the person's own is doing, and the libraries that a part can require with the names in them." '() list-parts)
   (tool "read_part" 'programming "Reads a file of a part, the person's own or one of Rackmac's, which are good examples. Without a file it lists the files."
         '((part string "The part's name.") (file (string) "The name of the file, such as main.rkt.")) read-part)
   (tool "recent_problems" 'programming "Lists what went wrong in parts lately, such as why one did not load." '() recent-problems)
   (tool "propose_part" 'programming
         "Offers a new part, a new version of one of the person's, or a changed copy of one of Rackmac's own (use that part's name). Give only the files that are new or that differ, each whole. The person sees the code, and is then asked what the part may reach."
         `((part string "The part's name.") (files files "The files, by name.") ,why) propose-part)
   (tool "change_setting" 'programming "Offers another value for a setting." `((setting string "The setting's name.") (value any "Its new value.") ,why) propose-setting)
   (tool "run_command" 'programming "Offers to run a command of Rackmac's as if the person had chosen it." `((command string "The command's name.") ,why) propose-command)))
