#lang racket/base
;; Spell check in the new engine's tabs (docs/TEXT-ENGINE-DESIGN.md §8 Phase 3, step 4): the GUI
;; thread's side. A tab is checked off the GUI thread:
;;
;;   an edit      the state's spell field (text-engine/spell-marks.rkt) maps the misspellings, drops
;;                the ones it touched and marks the edit dirty, inside the transaction: nothing here
;;                runs per keystroke but restarting a timer
;;   a pause      (idle-delay ms with no edit) a request: an effect takes the dirty lines out of the
;;                field and names a token; the state it gives is the snapshot, whose immutable text
;;                goes to the worker (text-engine/spell-worker.rkt) with the checker and the words
;;                ignored, captured here on the GUI thread
;;   the worker   checks the snapshot in chunks of whole lines and posts batches, which come back
;;                here through queue-callback, so they are applied on the GUI thread, between events
;;   a batch      an effect: the field maps it through every edit made since the snapshot and
;;                replaces the marks in the lines it checked; the view draws them (a wavy underline)
;;
;; So typing never waits on the checker: the GUI thread only dispatches small transactions; the
;; checker runs on the worker's thread, one chunk at a time. One check per document is in flight at
;; once; edits made meanwhile are dirty again, checked after the batch that ends it.
;;
;; Check Document Now runs the same check on the GUI thread, all at once (an explicit command,
;; which then selects the next misspelling and says how many there are).
(require racket/class racket/gui/base racket/list
         "spell-checker.rkt" "hook.rkt" "mode.rkt" "settings.rkt"
         (only-in "editor.rkt" all-buffers messages-buffer?)
         (only-in "buffer.rkt" large-file-threshold)
         (only-in "text-engine/document.rkt" engine-document-of)
         (only-in "text-engine/view.rkt" shared-doc-state doc-dispatch!)
         (only-in "text-engine/caret-stops.rkt" hidden-at)
         "text-engine/spell-marks.rkt" "text-engine/spell-worker.rkt" "text-engine/dirty-regions.rkt"
         "text-lib.rkt" "md-doc.rkt"
         (only-in "../rackmac-markdown/main.rkt" document-text))
(provide engine-spell-doc engine-spell-checkable? engine-misspellings engine-misspelling-at-selection
         engine-range-text engine-replace-misspelling! engine-drop-word! engine-ignore-word!
         engine-check-document! engine-spell-reset-all! engine-spell-request! engine-spell-idle?
         engine-spell-job engine-spell-schedule! engine-spell-held engine-note-learned!)

(define (typing-check?) (setting-ref 'check-spelling-while-typing))

;; The engine document of tab b, when b's Language is prose (a child of text-mode, as spell.rkt's
;; prose-doc?) and b is not the Activity log; or #f.
(define (engine-spell-doc b)
  (define d (engine-document-of b))
  (and d
       (memq 'text-mode (map mode-name (mode-chain (send b get-mode))))
       (not (messages-buffer? b))
       (state-has-spell-marks? (send d get-state))
       d))
;; Checked: prose in the engine, not larger than a large file (as spell.rkt's spell-checkable?,
;; counting the engine's text).
(define (engine-spell-checkable? b)
  (define d (engine-spell-doc b))
  (and d (<= (send d text-length) (large-file-threshold))))

(define (sd-of d) (send d get-shared-doc))
(define (state-of d) (shared-doc-state (sd-of d)))
;; Applies tr to the document's shared state (an effect only: no undo step, nothing modified).
(define (dispatch! d tr) (doc-dispatch! (sd-of d) tr))

;; ---- per document --------------------------------------------------------------------------------

(define jobs (make-weak-hasheq))           ; document -> the job in flight
(define ignored-words (make-weak-hasheq))  ; document -> immutable hash of words Ignore Spelling set aside
(define learned-words (hash))               ; words Learn Spelling added since launch (every document)
(define token-counter 0)

;; Test hooks: the job in flight for tab b, or #f; whether nothing is in flight or left to check.
(define (engine-spell-job b) (let ([d (engine-spell-doc b)]) (and d (hash-ref jobs d #f))))
(define (engine-spell-idle? b)
  (define d (engine-spell-doc b))
  (or (not d)
      (let ([s (state-of d)])
        (and (not (hash-ref jobs d #f)) (not (state-spell-in-flight s)) (null? (state-spell-dirty s))))))
(define (engine-spell-held b) (let ([d (engine-spell-doc b)]) (if d (state-spell-held (state-of d)) '())))

;; The note's Markdown document for snapshot text snap (so code, link targets and the like are masked,
;; as the old editor's check did), or #f for any other Language. Taken on the GUI thread,
;; from the structure field, which the transaction keeps in step with the text; a parse whose text is
;; not the snapshot's length is not used.
(define (markdown-doc-for b snap)
  (and (eq? (send b get-mode) (quote markdown-mode))
       (let ([doc (current-md-document b)])
         (and (= (string-length (document-text doc)) (text-length snap)) doc))))

(define (make-job d text regions post! [doc #f])
  (define checker (current-spell-checker))
  (define ignored (hash-ref ignored-words d (hash)))
  (make-spell-job text regions
                  #:misspellings (spell-checker-misspellings checker)
                  #:mask (lambda (s start) (check-text-mask s start doc))
                  #:ignored? (lambda (w) (hash-ref ignored w #f))
                  #:post! post!))

;; Starts a check of tab b's dirty lines on the worker, unless the setting is off, one is in flight, the document is
;; inside an edit group (its state is pending: the group's end dispatches from where it began), or
;; nothing is dirty. Returns the job, or #f.
(define (engine-spell-request! b)
  (define d (engine-spell-doc b))
  (define s (and d (state-of d)))
  (cond
    [(not (and s (typing-check?) (engine-spell-checkable? b) (not (hash-ref jobs d #f)) (not (state-spell-in-flight s))
               (pair? (state-spell-dirty s)) (not (send d in-edit-group?))))
     #f]
    [else
     (define regions (dirty->regions (editor-state-text s) (state-spell-dirty s)))
     (set! token-counter (add1 token-counter))
     (define token token-counter)
     (define s1 (dispatch! d (spell-request-transaction s token regions)))
     (cond
       [(not s1) #f]
       [else
        (define es (current-eventspace))
        (define snap (editor-state-text s1))
        (define job
          (make-job d snap regions
                    (lambda (rs found final?)   ; on the worker's thread
                      (parameterize ([current-eventspace es])
                        (queue-callback (lambda () (deliver! d token snap rs found final?)))))
                    (markdown-doc-for b snap)))
        (hash-set! jobs d job)
        (submit-spell-job! job)])]))

;; A batch from the worker, on the GUI thread. Inside an edit group it waits for the group's end.
;; A word Learned or Ignored after the job was made is dropped here (the worker had the words of
;; then); snap is the snapshot's text, which the ranges are offsets into.
(define (deliver! d token snap rs found final?)
  (cond
    [(send d in-edit-group?)
     (queue-callback (lambda () (deliver! d token snap rs found final?)) #f)]
    [else
     (define s (state-of d))
     (define ignored (hash-ref ignored-words d (hash)))
     ;; the words in markup Formatted hides (a link's address, a wiki link's target) are not prose
     (define same-text? (eq? (editor-state-text s) snap))
     (define (set-aside? r)
       (define w (text-ref-string snap (car r) (cdr r)))
       (or (hash-ref ignored w #f) (hash-ref learned-words w #f)
           (and same-text? (hidden-at s (car r)) #t)))
     (when (equal? (state-spell-in-flight s) token)
       (dispatch! d (spell-result-transaction s token rs (filter (lambda (r) (not (set-aside? r))) found)
                                              #:final? final?)))
     (when final?
       (hash-remove! jobs d)
       (unless (null? (state-spell-dirty (state-of d))) (engine-spell-schedule!)))]))

;; Forgets document d's marks and any check in flight; the whole text is checked again (check-all?)
;; or nothing is until the next edit.
(define (reset! d #:check-all? [check-all? #t])
  (define job (hash-ref jobs d #f))
  (when job (cancel-spell-job! job) (hash-remove! jobs d))
  (unless (send d in-edit-group?)
    (dispatch! d (spell-reset-transaction (state-of d) #:check-all? check-all?))))

(define (engine-spell-reset-all!)
  (for ([b (in-list (all-buffers))])
    (define d (engine-spell-doc b))
    (when d (reset! d)))
  (engine-spell-schedule!))

;; ---- the timer: one for every engine document, first after typing pauses -------------------------

(define idle-delay 300)
(define timer #f)
(define (engine-spell-schedule! [delay idle-delay])
  (when (typing-check?)
    (unless timer (set! timer (new timer% [notify-callback tick!])))
    (send timer start delay #t)))
(define (tick!)
  (when (typing-check?)
    (for ([b (in-list (all-buffers))]) (engine-spell-request! b))))

(define (maybe-schedule! b) (when (engine-spell-doc b) (engine-spell-schedule!)))
(add-hook! 'text-changed maybe-schedule!)
(add-hook! 'after-open-file maybe-schedule!)
(add-hook! 'after-reload maybe-schedule!)
(add-hook! 'current-buffer-changed maybe-schedule!)
;; Another Language: the misspellings are found again, as for a document opened in it. The document
;; is the same one (lang-plain-text.rkt's kind hook re-points it), so its marks were the old Language's:
;; a code Language checks none, and Markdown masks its code and link targets.
(add-hook! 'mode-changed
           (lambda (b)
             (define d (engine-document-of b))
             (when (and d (state-has-spell-marks? (state-of d)) (not (send b loading-file?)))
               (reset! d))
             (maybe-schedule! b)))
(add-hook! 'before-close-buffer
           (lambda (b)
             (define d (engine-document-of b))
             (define job (and d (hash-ref jobs d #f)))
             (when job (cancel-spell-job! job) (hash-remove! jobs d))))
(add-hook! 'setting-changed
           (lambda (name . _)
             (when (eq? name 'check-spelling-while-typing)
               (cond
                 [(typing-check?) (engine-spell-schedule! 1)]
                 [else
                  ;; nothing drawn while off; everything checked again once it is on
                  (for ([b (in-list (all-buffers))])
                    (define d (engine-spell-doc b))
                    (when d (reset! d)))]))))

;; ---- reading, suggestions, Learn and Ignore --------------------------------------------------------

(define (engine-misspellings b)
  (define d (engine-spell-doc b))
  (if d (state-spell-ranges (state-of d)) '()))

;; The misspelling the selection is on (the caret in or at the end of it, or the word selected), or #f.
(define (engine-misspelling-at-selection b)
  (define d (engine-spell-doc b))
  (and d (typing-check?)
       (let ([s (send d get-start-position)] [e (send d get-end-position)])
         (for/first ([r (in-list (state-spell-ranges (state-of d)))] #:when (and (<= (car r) s) (<= e (cdr r)))) r))))

(define (engine-range-text b r)
  (define d (engine-document-of b))
  (send d document-text (car r) (cdr r)))

;; Replaces misspelling r with word: one transaction (one undo step), the caret after it.
(define (engine-replace-misspelling! b r word)
  (define d (engine-document-of b))
  (send d insert word (car r) (cdr r))
  (define v (send d current-view))
  (when v (send v show-caret!) (send v refresh)))

;; Every mark whose text is word goes from tab b (Learn does this in every tab).
(define (engine-drop-word! b word)
  (define d (engine-spell-doc b))
  (when (and d (not (send d in-edit-group?)))
    (dispatch! d (spell-drop-word-transaction (state-of d) word))))

;; Learn Spelling: word is correct everywhere from now on (the checker keeps it; this keeps a check
;; already in flight from flagging it again).
(define (engine-note-learned! word) (set! learned-words (hash-set learned-words word #t)))

;; Ignore Spelling: word is correct in tab b for as long as it is open, checks included.
(define (engine-ignore-word! b word)
  (define d (engine-spell-doc b))
  (when d
    (hash-set! ignored-words d (hash-set (hash-ref ignored-words d (hash)) word #t))
    (engine-drop-word! b word)))

;; Check Document Now: the whole text, now, on the GUI thread; every word flagged, the caret's too.
;; Returns the misspellings. With Check Spelling While Typing off nothing stays drawn:
;; the command only selects the next one and counts them.
(define (engine-check-document! b)
  (define d (engine-spell-doc b))
  (cond
    [(not (and d (engine-spell-checkable? b) (not (send d in-edit-group?)))) '()]
    [else
     (reset! d #:check-all? #f)
     (define s (state-of d))
     (define regions (list (cons 0 (editor-state-length s))))
     (set! token-counter (add1 token-counter))
     (define token token-counter)
     (define s1 (dispatch! d (spell-request-transaction s token regions)))
     (define batches '())
     (run-spell-check (make-job d (editor-state-text s1) regions
                                (lambda (rs found final?) (set! batches (cons (list rs found final?) batches)))
                                (markdown-doc-for b (editor-state-text s1)))
                      #:yield? #f)
     ;; as while typing: a word in markup Formatted hides is not prose (the text is s1's: nothing
     ;; ran in between)
     (define (shown? r) (not (hidden-at s1 (car r))))
     (for ([bt (in-list (reverse batches))])
       (dispatch! d (spell-result-transaction (state-of d) token (first bt) (filter shown? (second bt))
                                              #:final? (third bt) #:hold? #f)))
     (define found (state-spell-ranges (state-of d)))
     (unless (typing-check?) (dispatch! d (spell-reset-transaction (state-of d))))
     found]))
