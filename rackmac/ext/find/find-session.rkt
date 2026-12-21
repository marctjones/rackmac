#lang racket/base
;; The find bar's state and what it does, with no window (docs/PRODUCT.md, "The window" and the old UI design §7.4 (git history)):
;; the query and the replacement, the options, the matches, the count the bar shows, and Find Next,
;; Find Previous, Replace and Replace All over the current document. find-bar-view.rkt draws it on
;; Rally; tests drive it here. Matching, stepping and Replace All are delegated to the pure
;; rackmac/search.rkt, so this module only maps them to document positions.
;;
;; State the view shows is in signals (rally/signal.rkt), read by the view and set only here: data
;; flows one way. The view reports what the person did with the find-session-set-...! procedures.
;;
;; It searches the current document (editor.rkt's current-document): a document of the text engine,
;; or one a model owns (a .docx). Both give their text with positions and select a match by
;; position. Where what shows is not the text (Formatted Markdown hides its markup: the document has
;; visible-text), the search runs over what shows and each match is mapped back. Highlight-all
;; (find-highlight.rkt): a document of the engine gets the matches as `mark` decorations, which its
;; view draws; a .docx has none.
(require racket/class racket/contract/base
         (only-in "../../../rally/signal.rkt" signal signal-ref signal-set! signal-update! with-transaction
                  writable-signal?)
         "../../search.rkt" "../../editor.rkt" "../../hook.rkt" "find-highlight.rkt"
         (only-in "../../document.rkt" document-supports? text-model<%>))

(struct find-session (query replacement case? word? regex? in-selection?
                      replace-shown? advanced-shown? count count-role focus-requests
                      ;; (cons start end) captured when shown, or #f: "In selection"'s range
                      [sel-range #:mutable]
                      ;; (listof (cons start end)) or a find-error, absolute positions
                      [matches #:mutable]
                      ;; the document whose matches are painted, so hide clears the right one
                      [highlighted #:mutable]))

(define option/c (or/c 'case? 'word? 'regex? 'in-selection?))
(define role/c (or/c 'text 'accent 'error))

(provide
 (contract-out
  [find-session? (-> any/c boolean?)]
  [make-find-session (-> find-session?)]
  ;; the signals the view reads
  [find-session-query (-> find-session? writable-signal?)]
  [find-session-replacement (-> find-session? writable-signal?)]
  [find-session-case? (-> find-session? writable-signal?)]
  [find-session-word? (-> find-session? writable-signal?)]
  [find-session-regex? (-> find-session? writable-signal?)]
  [find-session-in-selection? (-> find-session? writable-signal?)]
  [find-session-replace-shown? (-> find-session? writable-signal?)]
  [find-session-advanced-shown? (-> find-session? writable-signal?)]
  [find-session-count (-> find-session? writable-signal?)]
  [find-session-count-role (-> find-session? writable-signal?)]
  [find-session-focus-requests (-> find-session? writable-signal?)]
  ;; what the person did in the bar
  [find-session-set-query! (-> find-session? string? void?)]
  [find-session-set-replacement! (-> find-session? string? void?)]
  [find-session-set-option! (-> find-session? option/c any/c void?)]
  [find-session-toggle-advanced! (-> find-session? void?)]
  ;; the bar's actions
  [find-session-show! (-> find-session? any/c void?)]
  [find-session-show-again! (-> find-session? any/c void?)]
  [find-session-hide! (-> find-session? void?)]
  [find-session-find! (->* (find-session? (or/c 'forward 'backward)) (#:from-start? any/c) boolean?)]
  [find-session-replace-current! (-> find-session? void?)]
  [find-session-replace-all! (-> find-session? void?)]
  [find-session-set-options! (-> find-session? string? (or/c #f string?) any/c any/c any/c any/c void?)]
  [find-session-match-count (-> find-session? (or/c #f exact-nonnegative-integer?))]))

;; Every session, so one 'text-changed hook serves them all (weak: a closed window's goes).
(define sessions (make-weak-hasheq))

(define (make-find-session)
  (define fs (find-session (signal "") (signal "") (signal #f) (signal #f) (signal #f) (signal #f)
                           (signal #f) (signal #f) (signal "") (signal 'text) (signal 0)
                           #f '() #f))
  (hash-set! sessions fs #t)
  fs)

;; ---- what the person did ------------------------------------------------------------------------

(define (find-session-set-query! fs s)
  (unless (equal? s (signal-ref (find-session-query fs)))
    (signal-set! (find-session-query fs) s)
    (live-search! fs)))

(define (find-session-set-replacement! fs s) (signal-set! (find-session-replacement fs) s) (void))

(define (option-signal fs which)
  (case which
    [(case?) (find-session-case? fs)] [(word?) (find-session-word? fs)]
    [(regex?) (find-session-regex? fs)] [(in-selection?) (find-session-in-selection? fs)]))

(define (find-session-set-option! fs which on?)
  (signal-set! (option-signal fs which) (and on? #t))
  (live-search! fs))

(define (find-session-toggle-advanced! fs) (signal-update! (find-session-advanced-shown? fs) not) (void))

;; ---- options and search scope -------------------------------------------------------------------

(define (options fs)
  (values (signal-ref (find-session-case? fs)) (signal-ref (find-session-word? fs))
          (signal-ref (find-session-regex? fs))))
(define (query fs) (signal-ref (find-session-query fs)))
(define (scoped-range fs) (and (signal-ref (find-session-in-selection? fs)) (find-session-sel-range fs)))

;; The selection at the time the bar was opened restricts the search when "In selection" is checked;
;; an empty (or never captured) selection means no restriction. The range is clamped to the text's
;; current length: an edit (Replace All too) can shrink the text under a range captured earlier.
(define (search-scope fs)
  (define full (send (current-document) document-text #:keep-positions? #t))
  (define len (string-length full))
  (define r (scoped-range fs))
  (cond
    [r (define s (min (car r) len))
       (define e (min (cdr r) len))
       (if (> e s) (values (substring full s e) s) (values "" s))]
    [else (values full 0)]))

;; What shows, where it is not the text: (cons string index), the index mapping each shown
;; character to its position in the text; #f for a document that shows its text.
(define (visible-scope fs)
  (define b (current-document))
  (and (object-method-arity-includes? b 'visible-text 2)
       (let ([len (send b text-length)] [r (scoped-range fs)])
         (if r
             (send b visible-text (min (car r) len) (min (cdr r) len))
             (send b visible-text 0 len)))))
(define (map-match idx m)
  (define a (vector-ref idx (car m)))
  (cons a (if (> (cdr m) (car m)) (add1 (vector-ref idx (sub1 (cdr m)))) a)))

(define (recompute-matches! fs)
  (define vis (visible-scope fs))
  (define-values (text offset) (if vis (values (car vis) 0) (search-scope fs)))
  (define-values (case? word? regex?) (options fs))
  (define result (find-matches text (query fs) #:case? case? #:word? word? #:regex? regex?))
  (set-find-session-matches!
   fs
   (cond [(find-error? result) result]
         [vis (for/list ([m (in-list result)]) (map-match (cdr vis) m))]
         [else (for/list ([m (in-list result)]) (cons (+ (car m) offset) (+ (cdr m) offset)))]))
  ;; Highlight-all (#109): every match is painted; an empty query, no match or a bad pattern clears
  ;; it. Another document since the last recompute (a tab switch) drops its own wash first.
  (define b (current-document))
  (define hb (find-session-highlighted fs))
  (when (and hb (not (eq? hb b))) (clear-find-highlights! hb))
  (set-find-session-highlighted! fs (and (document-supports? b 'text) b))
  (when (find-session-highlighted fs)
    (define ms (find-session-matches fs))
    (set-find-highlights! b (if (find-error? ms) '() ms)))
  result)

;; ---- the count ----------------------------------------------------------------------------------

(define (show-count! fs text [role 'text])
  (with-transaction
    (signal-set! (find-session-count fs) text)
    (signal-set! (find-session-count-role fs) role))
  (void))

(define (count-phrase n) (if (= n 1) "1 match" (format "~a matches" (format-count n))))

;; After a query or option change: "N matches", never "K of N" (only a step says that).
(define (show-live-count! fs result)
  (cond [(find-error? result) (show-count! fs (find-error-message result) 'error)]
        [(null? result) (show-count! fs (if (string=? (query fs) "") "" "No matches") 'error)]
        [else (show-count! fs (count-phrase (length result)) 'accent)]))

;; ---- stepping -----------------------------------------------------------------------------------

;; stepped?: an explicit Next, Previous or Return ("3 of 12") rather than typing or an option
;; change ("12 matches"), per the old UI design §7.4 (git history).
(define (step! fs dir anchor stepped?)
  (recompute-matches! fs)
  (define ms (find-session-matches fs))
  (cond
    [(find-error? ms) (show-count! fs (find-error-message ms) 'error) #f]
    [(null? ms) (show-count! fs (if (string=? (query fs) "") "" "No matches") 'error) #f]
    [else
     (define-values (idx wrapped?) (step-match-index ms anchor dir))
     (define m (list-ref ms idx))
     (run-hook 'reveal-range (current-document) (car m) (cdr m))   ; #300: unfold a fold the match is in
     (send (current-document) set-position (car m) (cdr m))
     (if stepped?
         (show-count! fs (format "~a~a of ~a" (if wrapped? "Wrapped · " "") (add1 idx) (format-count (length ms))) 'accent)
         (show-count! fs (count-phrase (length ms)) 'accent))
     #t]))

(define (live-search! fs) (void (step! fs 'forward (send (current-document) get-start-position) #f)))

;; The ranges are positions in the text at the last recompute; an edit to the highlighted document
;; while the bar stays open makes them stale, so recompute (#109), which keeps the count right too.
;; The engine's document runs 'text-changed after each committed edit, an edit group's once.
(add-hook! 'text-changed
           (lambda (tab)
             (for ([fs (in-list (hash-keys sessions))])
               (define hb (find-session-highlighted fs))
               (when (and hb (is-a? hb text-model<%>) (eq? hb (current-document)) (eq? (send hb get-tab) tab))
                 (show-live-count! fs (recompute-matches! fs))))))

;; ---- the actions --------------------------------------------------------------------------------

(define (find-session-find! fs dir #:from-start? [from-start? #f])
  (define b (current-document))
  (define anchor (cond [from-start? (send b get-start-position)]
                       [(eq? dir 'forward) (send b get-end-position)]
                       [else (send b get-start-position)]))
  (step! fs dir anchor #t))

;; Replace: when the selection is exactly a match, it becomes the replacement; then the next match.
(define (find-session-replace-current! fs)
  (define b (current-document))
  (define q (query fs))
  (define replacement (signal-ref (find-session-replacement fs)))
  (define vis? (object-method-arity-includes? b 'visible-text 2))
  (define sel (if vis?
                  (let ([v (send b visible-text (send b get-start-position) (send b get-end-position))])
                    (if v (car v) (selection-string b)))
                  (selection-string b)))
  (define-values (case? word? regex?) (options fs))
  (when (> (string-length q) 0)
    (define pat (compile-find-pattern q #:case? case? #:regex? regex?))
    (when (and (not (find-error? pat)) (not (string=? sel "")))
      (define m (regexp-match-positions pat sel))
      (when (and m (= (caar m) 0) (= (cdar m) (string-length sel)))
        (define text (if regex? (regexp-replace pat sel replacement) replacement))
        (if vis?
            (send b replace-visible! (send b get-start-position) (send b get-end-position) text)
            (send b insert text (send b get-start-position) (send b get-end-position))))))
  (void (find-session-find! fs 'forward)))

(define (plural n) (if (= n 1) "" "s"))

(define (find-session-replace-all! fs)
  (define b (current-document))
  (define q (query fs))
  (define replacement (signal-ref (find-session-replacement fs)))
  (define-values (case? word? regex?) (options fs))
  (define vis (visible-scope fs))
  (define-values (text offset) (search-scope fs))
  (unless (string=? q "")
    (define result (replace-all-string (if vis (car vis) text) q replacement #:case? case? #:word? word? #:regex? regex?))
    (cond
      [(and vis (not (find-error? result)) (positive? (replace-result-count result)))
       ;; each match replaced as typing over it would (only what shows goes; spans keep their
       ;; markup), last first so the earlier positions stand; one undo step
       (define found (find-matches (car vis) q #:case? case? #:word? word? #:regex? regex?))
       (define pat (and regex? (compile-find-pattern q #:case? case? #:regex? #t)))
       (define len0 (send b text-length))
       (send b begin-edit-sequence)
       (for ([m (in-list (reverse found))])
         (define r (map-match (cdr vis) m))
         (define repl (if regex? (regexp-replace pat (substring (car vis) (car m) (cdr m)) replacement) replacement))
         (send b replace-visible! (car r) (cdr r) repl))
       (send b end-edit-sequence)
       (define r (scoped-range fs))   ; the scope grows or shrinks by the change
       (when r
         (set-find-session-sel-range! fs (cons (car r) (max (car r) (+ (cdr r) (- (send b text-length) len0))))))
       (message "Replaced ~a occurrence~a" (length found) (plural (length found)))]
      [(find-error? result) (show-count! fs (find-error-message result) 'error)]
      [(zero? (replace-result-count result)) (message "No matches")]
      [else
       (define before (send b document-text #:keep-positions? #t))
       (send b begin-edit-sequence)
       (send b insert (replace-result-text result) offset (+ offset (string-length text)))
       (send b end-edit-sequence)
       ;; the scoped region changed length: a later search covers exactly the replaced text
       (when (scoped-range fs)
         (set-find-session-sel-range! fs (cons offset (+ offset (string-length (replace-result-text result))))))
       ;; A document can refuse the edit (a Docling page takes no replacement across paragraphs):
       ;; say so, never "Replaced" over text that did not change.
       (define n (replace-result-count result))
       (if (string=? before (send b document-text #:keep-positions? #t))
           (message "Replace All is not available in this document")
           (message "Replaced ~a occurrence~a" n (plural n)))])
    (show-live-count! fs (recompute-matches! fs))))

;; What to search for, without the bar's controls (tests, recorded actions).
(define (find-session-set-options! fs q replacement case? word? regex? in-selection?)
  (with-transaction
    (signal-set! (find-session-query fs) q)
    (when replacement (signal-set! (find-session-replacement fs) replacement))
    (signal-set! (find-session-case? fs) (and case? #t))
    (signal-set! (find-session-word? fs) (and word? #t))
    (signal-set! (find-session-regex? fs) (and regex? #t))
    (signal-set! (find-session-in-selection? fs) (and in-selection? #t)))
  (show-live-count! fs (recompute-matches! fs)))

;; Opening the bar: the selection becomes the query (unless it spans lines) and the range "In
;; selection" searches; the view is asked to give the field the keyboard with its text selected.
(define (find-session-show! fs replace?)
  (define b (current-document))
  (define sel (selection-string b))
  (set-find-session-sel-range! fs (and (> (string-length sel) 0) (cons (send b get-start-position) (send b get-end-position))))
  (with-transaction
    (when (and (find-session-sel-range fs) (not (regexp-match? #rx"\n" sel)))
      (signal-set! (find-session-query fs) sel))
    (signal-set! (find-session-replace-shown? fs) (and replace? #t))
    (signal-update! (find-session-focus-requests fs) add1))
  (show-live-count! fs (recompute-matches! fs)))

;; Find again with the bar open and its field focused: the field's text is selected again and the
;; query kept (the document's selection is the match just stepped to); Find and Replace adds its row.
(define (find-session-show-again! fs replace?)
  (with-transaction
    (when replace? (signal-set! (find-session-replace-shown? fs) #t))
    (signal-update! (find-session-focus-requests fs) add1))
  (void))

;; Closing the bar clears the match-all highlights (#109).
(define (find-session-hide! fs)
  (define hb (find-session-highlighted fs))
  (when hb (clear-find-highlights! hb))
  (set-find-session-highlighted! fs #f)
  (void))

(define (find-session-match-count fs)
  (define ms (find-session-matches fs))
  (if (find-error? ms) #f (length ms)))
