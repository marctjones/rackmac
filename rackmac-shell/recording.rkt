#lang racket/base
;; Record, Stop and Play (rackmac #839): what a person types and does in a text, kept as steps that act where the caret is, so that the same edit can be made
;; again further down. A step is an invocation as docs/KERNEL.md §7.9 writes it: `bold`, `(run type-at-caret "- ")`, `(run move-caret down)`.
;;
;; Keys that type and move do not go through commands of their own (at-caret.rkt), so the text pane says what they did; every other command is heard when
;; it ran. A recording that is played is one command, so Undo takes all of it back, and Stop, or a step that fails, leaves nothing half done.
;;
;; It is the shell's own and not a part, since it hears all that is typed. A command that is made from a recording is a part, with a grant for
;; each command that it runs, and is Racket like any other of the person's.
(require racket/contract/base racket/list racket/match racket/pretty racket/string
         (only-in "../rally/rally/editor.rkt" sel-range-empty? sel-range-from sel-range-to selection? selection-main selection-ranges)
         "../rackmac-kernel/main.rkt" "../rackmac-kernel/part/documents.rkt"
         "at-caret.rkt" "commands.rkt" "menus.rkt" "workspace.rkt")
(provide start-recording stop-recording play-recording play-recording-times
         (contract-out
          [note-typed! (-> (listof list?) (or/c #f selection?) void?)]           ; the edits, and what was selected before them
          [note-key! (-> symbol? boolean? void?)]
          [note-selected! (-> (or/c #f selection?) exact-nonnegative-integer? void?)]
          [recorded-steps (-> list?)]                                      ; the last recording
          [recording? (-> boolean?)]
          ;; The source of a command that does the steps, and the requests that its part needs. An error when a step cannot be written so.
          [steps->source (-> symbol? string? list? (values string? list?))]))

;; ---- what is recorded -------------------------------------------------------------------------------

;; steps: newest first, or #f while nothing is recorded. deleting?: a key deleted something, and the edit that comes next is its.
(struct tape (steps deleting? left-out? last) #:transparent)
(define now (box (tape #f #f #f '())))
(define (update! f)
  (define old (unbox now))
  (unless (box-cas! now old (f old)) (update! f)))
(define (recording?) (and (tape-steps (unbox now)) #t))
(define (recorded-steps) (tape-last (unbox now)))

;; f: from the tape while one is recorded.
(define (note! f) (when (recording?) (update! (lambda (t) (if (tape-steps t) (f t) t)))))
(define (with-step t step) (struct-copy tape t [steps (cons step (tape-steps t))] [deleting? #f]))
(define (leave-out! what)
  (when (recording?)
    (update! (lambda (t) (struct-copy tape t [left-out? #t])))
    (arrange! (message-change (make-message (format "~a is not in the recording." what) #:level 'warning)))))

(define (note-key! name extend?)
  (define deletes (hash-ref deletions name #f))
  (cond
    [deletes (note! (lambda (t) (struct-copy tape (with-step t `(run delete-at-caret ,deletes)) [deleting? #t])))]
    [(memq name caret-moves) (note! (lambda (t) (with-step t (if extend? `(run move-caret ,name #t) `(run move-caret ,name)))))]
    [else (void)]))

;; Select All is a menu's and no key of the text's, so it is known by what is selected. Shift and a key can have selected everything too.
(define (note-selected! selection size)
  (when (and selection (recording?) (positive? size) (null? (cdr (selection-ranges selection))))
    (define main (selection-main selection))
    (when (and (zero? (sel-range-from main)) (= size (sel-range-to main)))
      (note! (lambda (t) (match (tape-steps t) [(cons `(run move-caret ,_ . ,_) _) t] [_ (with-step t '(run move-caret select-all))]))))))

(define (note-typed! edits selection)
  (cond
    [(not (recording?)) (void)]
    [(and (tape-deleting? (unbox now)) (andmap (lambda (e) (string=? (third e) "")) edits))
     (note! (lambda (t) (struct-copy tape t [deleting? #f])))]
    [(and selection (typing-step edits selection)) => (lambda (step) (note! (lambda (t) (joined t step (sel-range-empty? (selection-main selection))))))]
    [else (leave-out! "A change away from the caret")]))
;; The edits as text typed at each caret, or beside the only one; #f when they are elsewhere.
(define (typing-step edits selection)
  (define places (sort (map (lambda (r) (list (sel-range-from r) (sel-range-to r))) (selection-ranges selection)) < #:key first))
  (define ordered (sort edits < #:key first))
  (define texts (remove-duplicates (map third ordered)))
  (cond
    [(and (equal? places (map (lambda (e) (take e 2)) ordered)) (= 1 (length texts))) `(run type-at-caret ,(first texts))]
    [(and (= 1 (length places) (length ordered)))
     (match-define (list (list from to)) places)
     (match-define (list (list start end text)) ordered)
     (and (<= start from) (>= end to) `(run type-at-caret ,text ,(- from start) ,(- end to)))]
    [else #f]))
;; What is typed in a row is one step.
(define (joined t step at-caret?)
  (match* ((tape-steps t) step)
    [((cons `(run type-at-caret ,before) more) `(run type-at-caret ,text)) #:when at-caret?
     (struct-copy tape t [steps (cons `(run type-at-caret ,(string-append before text)) more)] [deleting? #f])]
    [(_ _) (with-step t step)]))

;; Every other command that a person ran. Undo is not: playing it would take back what the steps before it did.
(define not-recorded '(take-turn edit-text undo redo start-recording stop-recording play-recording play-recording-times save-recording))
(add-hook! 'after-command
           (lambda (r)
             (define inv (run-invocation r))
             (define name (invocation-command inv))
             (when (and (recording?) (run-repeatable? r) (memq (context-source (invocation-context inv)) '(key menu palette toolbar context-menu)))
               (cond
                 [(memq name not-recorded) (void)]
                 [(eq? name 'replace-text) (leave-out! "Replacing what was found")]
                 [else
                  (define step (with-handlers ([exn:fail? (lambda (_) #f)]) (invocation->step inv)))
                  (if step (note! (lambda (t) (with-step t step))) (leave-out! (format "\u201c~a\u201d" (title-of name))))]))))
(define (title-of name)
  (define e (registry-lookup 'command name))
  (if e (string-trim (regexp-replace* #rx"&(.)" (command-title (entry-value e)) "\\1") "\u2026" #:left? #f) (symbol->string name)))

;; ---- the commands -----------------------------------------------------------------------------------

(define (say! words) (arrange! (message-change (make-message words #:level 'info))))

(define-command (start-recording)
  #:title "&Record Actions" #:help "Records what you type and do, until you choose Stop Recording." #:repeatable? #f
  #:applies (lambda (_ctx) (not (recording?)))
  (update! (lambda (t) (struct-copy tape t [steps '()] [deleting? #f] [left-out? #f])))
  (say! "Recording what you type and do. The mouse is not recorded: move with the keys."))

(define-command (stop-recording)
  #:title "Stop &Recording" #:help "Ends the recording, which you can then play." #:repeatable? #f
  #:applies (lambda (_ctx) (recording?))
  (update! (lambda (t) (tape #f #f #f (if (pair? (tape-steps t)) (reverse (tape-steps t)) (tape-last t)))))
  (say! "Recorded. Tools > Play Recording does it again where the caret is."))

(define (can-play? _ctx) (and (not (recording?)) (pair? (recorded-steps))))
(define-command (play-recording)
  #:title "&Play Recording" #:help "Does again what you recorded, where the caret is now." #:applies can-play?
  (play! ctx (recorded-steps) 1))
(define-command (play-recording-times [times number-type #:prompt "How many times"])
  #:title "Play Recording Se&veral Times\u2026" #:help "Does what you recorded as many times as you say. One Undo takes all of it back." #:applies can-play?
  (begin
    (unless (and (exact-integer? times) (<= 1 times 10000)) (raise-user-error "Give a whole number from 1 to 10,000."))
    (play! ctx (recorded-steps) times)))

;; Gives what the commands returned, to follow this one. A step that puts another document in front has the next ones act there.
(define (play! ctx steps times)
  (define (in-front) (active-view (current-workspace)))
  (define-values (_view follow-ups)
    (for*/fold ([view (context-view ctx)] [follow-ups '()]) ([_ (in-range times)] [step (in-list steps)])
      (define before (in-front))
      (define more (call-invocation (step->invocation step (make-context (current-workspace) #:view view #:source 'replay))))
      (define after (in-front))
      (values (if (eq? before after) view after) (append follow-ups more))))
  follow-ups)

(for ([command (in-list '(start-recording stop-recording play-recording play-recording-times))] [order (in-naturals 1)])
  (void (register! 'menu-item command (menu-item command 'tools 15 (* 10 order)))))

;; ---- a recording as a command -----------------------------------------------------------------------

(define (steps->source id title steps)
  (define calls (map (lambda (step) (step->call step)) steps))
  (define names (remove-duplicates (map (lambda (step) (if (symbol? step) step (second step))) steps)))
  (values
   (string-append
    "#lang rackmac/part\n"
    ";; Recorded in Rackmac. Each line is a step: change them, then choose Tools > Load This Part.\n"
    "(require rackmac/documents rackmac/shell rackmac/text)\n"
    "(provide start)\n\n"
    "(define (start _grants)\n"
    (format "  (register! 'command '~a\n" id)
    (format "             (make-command '~a run #:title ~s #:help \"Does what you recorded.\"\n" id title)
    "                           #:applies (lambda (context) (document? (context-value context)))\n"
    "                           #:arguments (list (make-argument 'document document-handle-type))))\n"
    (format "  (register! 'menu-item '~a (menu-item '~a 'tools 80 10))\n" id id)
    "  ;; For a key or a button of the toolbar, take the ;; away. The key can be another one that is free.\n"
    (format "  ;; (register! 'key-binding (key-chord \"Mod+Alt+1\") (invocation-template '~a '()))\n" id)
    (format "  ;; (register! 'toolbar-item '~a (toolbar-item '~a 'play 90 10))\n" id id)
    "  (void))\n\n"
    "(define (run context document)\n"
    "  (define (do command . values) (apply run-named-command command context values))\n"
    (apply string-append (for/list ([call (in-list calls)]) (format "  ~a\n" call)))
    "  (void))\n")
   (for/list ([name (in-list names)]) `(call (command ,name)))))

;; What a step has besides plain data was found on the screen, and the command would not find it.
(define (step->call step)
  (define-values (name given)
    (match step [(? symbol? name) (values name '())] [(list 'run name given ...) (values name given)] [_ (cannot-write step)]))
  (define e (registry-lookup 'command name))
  (unless e (cannot-write step))
  (define declared (command-arguments (entry-value e)))
  (define all
    (for/list ([a (in-list declared)] [i (in-naturals)])
      (define v (if (< i (length given)) (list-ref given i) '#:none))
      (cond [(and (memq v '(#:none #:document)) (eq? (presentation-type-name (argument-type a)) 'document-handle)) 'document]
            [(eq? v '#:none) (if (argument-optional? a) #f (cannot-write step))]
            [(plain? v) (if (or (symbol? v) (list? v)) `',v v)]
            [else (cannot-write step)])))
  (define needed (reverse (or (memf values (reverse all)) '())))
  (string-append "(do '" (symbol->string name) (apply string-append (for/list ([v (in-list needed)]) (format " ~a" (written v)))) ")"))
(define (written v) (match v [(list 'quote d) (format "'~s" d)] ['document "document"] [_ (format "~s" v)]))
(define (plain? v) (cond [(pair? v) (and (list? v) (andmap plain? v))] [else (not (keyword? v))]))
(define (cannot-write step)
  (define name (match step [(? symbol? s) s] [(list 'run s _ ...) s] [_ #f]))
  (raise-user-error (format "~a was about something on the screen, and that cannot be written in a command. The recording can still be played."
                            (if name (format "\u201c~a\u201d" (title-of name)) "One of the steps"))))
