#lang racket/base
;; Comments and suggestions, one model for every kind of document (DESIGN.md §1, Shared foundations
;; item 6; docs/TEXT-FIRST-SURFACES-DESIGN.md §7). The .docx and Docling modes show comments, and
;; the assistant offers suggestions; all of them use this model and the one native panel
;; (rackmac/annotation-panel.rkt), and none builds its own.
;;
;; Storage belongs to the document's owner (foundations item 1): each Language may register a
;; provider that supplies and stores its own annotations (.docx in comments.xml, Docling in its
;; notes layer). A document whose Language registers none uses the session store: memory only,
;; never the file, which is Markdown's case (Save Review as Note keeps a review on record).
;;
;; Anchors are Track 0's (rackmac/document.rkt): stale as soon as the document's edit-version
;; moves. A session store therefore re-makes each anchor after every edit ('text-edited from
;; buffer.rkt), carrying offset ranges with map-position, so a comment stays on its words. Two
;; rules decide `outdated`: a comment, only when its whole range is deleted; a suggestion, when any
;; edit touches its range, because its replacement was written against the old text.
;;
;; A tab in the new text engine (every tab the app makes, G2; plain text) holds its text in its
;; document, not in its text%: the offset-range defaults below read and edit `text-of` the tab, the
;; anchors are that document's, and the session store carries them through the document's own
;; change sets (add-changes-watcher!) once its edit is counted ('text-changed), as text%'s
;; 'text-edited carries them.
(require racket/class racket/list racket/string
         "document.rkt" "settings.rkt" "hook.rkt" "owner.rkt" "mode.rkt" "insert-date.rkt"
         "patch.rkt"
         (only-in "buffer-caret.rkt" text-model-document)
         (only-in "text-lib.rkt" changes-replacements))
(provide (struct-out annotation) (struct-out reply) make-annotation make-reply
         annotation-capabilities
         make-annotation-provider annotation-provider?
         annotation-provider-list annotation-provider-add! annotation-provider-update!
         annotation-provider-editable annotation-provider-reveal! annotation-provider-accept!
         annotation-provider-reject! annotation-provider-capabilities annotation-provider-ids-at-selection annotation-provider-quote
         annotation-provider-resolve-author! annotation-provider-delete!
         annotation-selection
         register-annotation-provider! annotation-provider-for
         make-session-store session-store? session-store-set! session-annotations
         offset-range? annotation-range annotation-quote
         document-annotations find-annotation annotations-editable annotation-at
         annotation-capable? annotation-ids-at-selection
         new-comment! new-suggestion! edit-annotation! delete-annotation! reply-to! resolve-annotation! reopen-annotation!
         can-accept? accept-suggestion! reject-suggestion! reveal-annotation!
         suggestion-authors resolve-by-author!
         review->markdown review-note-name)

;; id: any equal?-comparable value the store picks. anchor: document.rkt's anchor; its locator is
;; an offset range (start . end) in a document a text% owns, and anything its provider chooses in
;; one a model owns (a .docx: ((block-id . offset) . (block-id . offset))). time: seconds, or #f
;; when the file records none. kind: 'comment or 'suggestion. replacement: a suggestion's new text
;; ("" to delete), else #f. state: 'open, 'resolved or 'outdated. The two optional fields, beyond
;; the Shared foundations' model: detail, a line shown under the text (a formatting change's
;; "Bold, Heading 2", whose replacement equals its text); outcome, how a resolved suggestion ended:
;; 'accepted, 'rejected, or #f (a comment, or nobody said).
;;
;; Build them with make-annotation and make-reply: the positional constructors grow when a field
;; is added, the keyword ones do not.
(struct annotation (id anchor author time text kind replacement state replies detail outcome) #:transparent)
(struct reply (author time text id) #:transparent)   ; id: the store's, or #f (a .docx reply is its own w:comment)

(define (make-annotation #:id id #:anchor anchor #:text [text ""]
                         #:author [author (me)] #:time [time (now)]
                         #:kind [kind 'comment] #:replacement [replacement #f] #:state [state 'open]
                         #:replies [replies '()] #:detail [detail #f] #:outcome [outcome #f])
  (unless (anchor? anchor) (raise-argument-error 'make-annotation "anchor?" anchor))
  (unless (memq kind '(comment suggestion)) (raise-argument-error 'make-annotation "(or/c 'comment 'suggestion)" kind))
  (unless (memq state '(open resolved outdated))
    (raise-argument-error 'make-annotation "(or/c 'open 'resolved 'outdated)" state))
  (unless (memq outcome '(#f accepted rejected))
    (raise-argument-error 'make-annotation "(or/c #f 'accepted 'rejected)" outcome))
  (unless (or (not time) (real? time)) (raise-argument-error 'make-annotation "(or/c real? #f)" time))
  (unless (and (string? text) (string? author)) (raise-argument-error 'make-annotation "strings for #:text and #:author" (list text author)))
  (unless (or (not replacement) (string? replacement)) (raise-argument-error 'make-annotation "(or/c string? #f)" replacement))
  (unless (or (not detail) (string? detail)) (raise-argument-error 'make-annotation "(or/c string? #f)" detail))
  (unless (and (list? replies) (andmap reply? replies)) (raise-argument-error 'make-annotation "(listof reply?)" replies))
  (annotation id anchor author time text kind replacement state replies detail outcome))

(define (make-reply text #:author [author (me)] #:time [time (now)] #:id [id #f])
  (reply author time text id))

(define (offset-range? loc)
  (and (pair? loc) (exact-nonnegative-integer? (car loc)) (exact-nonnegative-integer? (cdr loc))
       (<= (car loc) (cdr loc))))

;; (values start end) for an offset-range anchor, else (values #f #f).
(define (annotation-range a)
  (define loc (anchor-locator (annotation-anchor a)))
  (if (offset-range? loc) (values (car loc) (cdr loc)) (values #f #f)))

;; The anchored text: what the provider's #:quote says, else an offset range's text; #f for a locator
;; only its provider understands, when it gives no #:quote.
(define (annotation-quote doc a)
  (define q (annotation-provider-quote (annotation-provider-for doc)))
  (or (and q (q doc a))
      (let-values ([(s e) (annotation-range a)])
        (and s (send (text-of doc) document-text s e)))))

;; Where an offset range is read and edited: a tab's engine document, else the tab (or document).
(define (text-of doc) (or (text-model-document doc) doc))

;; ---- providers ------------------------------------------------------------------------------

;; list: doc -> (listof annotation), anchors current for the document's edit-version.
;; add!: doc annotation -> the annotation as stored (the store may assign the id).
;; update!: doc annotation -> void, replacing the one with the same id.
;; editable: doc -> #t, or a string saying why annotations cannot be changed (shown in the panel).
;; reveal!, accept!, reject!: doc annotation -> void. The defaults handle offset ranges: reveal
;; selects the range, accept replaces it by the replacement as one undo step, reject changes
;; nothing in the document.
;; capabilities: doc -> the actions the format can store, from annotation-capabilities (a Docling
;; comment has no replies, resolved state or suggestions); the panel offers only those. Default:
;; all of them. editable stays the overall read-only reason.
;; ids-at-selection: doc -> the ids of the annotations under the selection, for the panel to
;; follow; the default reads an offset-range selection (get-start-position, get-end-position).
;; quote: doc annotation -> the text the annotation is on, or #f; for a document a model owns,
;; whose locators are not offset ranges (a .docx's (block-id . offset) pairs), so the panel can
;; say "Replace X with Y". #f, the default, quotes an offset range from the document's text.
;; delete!: doc annotation -> void, removing the one with that id; #f, the default, leaves deleting to
;; formats whose capabilities say 'delete (a session store removes it from its list).
;; resolve-author!: doc author mode -> void, accepting ('accept) or rejecting ('reject) every open
;; suggestion by author at once (a .docx does it as one operation, one undo step); #f, the default,
;; accepts or rejects them one by one.
;; selection: doc -> (start . end), the selected text in the same positions an offset-range anchor
;; uses; the default reads the document's get-start-position and get-end-position. A .docx tab's
;; selection lives in its native view, not in the tab's text, so its provider says where it is.
(struct annotation-provider (list add! update! editable reveal! accept! reject! capabilities ids-at-selection
                                  quote resolve-author! delete! selection))

(define annotation-capabilities '(add edit delete reply resolve suggest))

(define (make-annotation-provider #:list lister #:add! add! #:update! update!
                                  #:editable [editable (lambda (doc) #t)]
                                  #:reveal! [reveal! default-reveal!]
                                  #:accept! [accept! default-accept!]
                                  #:reject! [reject! (lambda (doc a) (void))]
                                  #:capabilities [capabilities (lambda (doc) annotation-capabilities)]
                                  #:ids-at-selection [ids-at-selection #f]
                                  #:quote [quote #f]
                                  #:resolve-author! [resolve-author! #f]
                                  #:delete! [delete! #f]
                                  #:selection [selection #f])
  (annotation-provider lister add! update! editable reveal! accept! reject! capabilities
                       (or ids-at-selection (lambda (doc) (default-ids-at-selection lister doc)))
                       quote resolve-author! delete!
                       (or selection (lambda (doc) (let ([t (text-of doc)]) (cons (send t get-start-position) (send t get-end-position)))))))

(define (default-reveal! doc a)
  (define-values (s e) (annotation-range a))
  (when s (send (text-of doc) set-position s e)))

(define (default-accept! doc a)
  (define-values (s e) (annotation-range a))
  (unless s
    (raise-argument-error 'accept-suggestion! "an offset-range anchor (a model's provider supplies #:accept!)"
                          (anchor-locator (annotation-anchor a))))
  (define t (text-of doc))
  (send t begin-edit-sequence)
  (send t insert (annotation-replacement a) s e)
  (send t end-edit-sequence))

(define providers (make-hasheq))   ; mode name -> provider

(define (register-annotation-provider! mode-name p)
  (unless (symbol? mode-name) (raise-argument-error 'register-annotation-provider! "symbol?" mode-name))
  (unless (annotation-provider? p) (raise-argument-error 'register-annotation-provider! "annotation-provider?" p))
  (define old (hash-ref providers mode-name #f))
  (hash-set! providers mode-name p)
  (register-undo! 'annotation-provider
                  (lambda () (if old (hash-set! providers mode-name old) (hash-remove! providers mode-name))))
  (void))

(define (document-mode doc)
  (and (object? doc) (object-method-arity-includes? doc 'get-mode 0) (send doc get-mode)))

;; The provider of doc's Language or the nearest ancestor that has one, else the session store.
(define (annotation-provider-for doc)
  (define m (document-mode doc))
  (or (and m (for/or ([md (in-list (mode-chain m))]) (hash-ref providers (mode-name md) #f)))
      session-annotations))

;; ---- the session store ----------------------------------------------------------------------

(define store-tables (make-ephemeron-hasheq))   ; provider -> (doc -> annotations)

;; A provider that keeps annotations in memory and carries offset-range anchors across edits.
;; Reusable: a Language whose text% owns its documents (Docling) can fill one at load with
;; session-store-set! and read it back at save.
(define (make-session-store)
  (define table (make-ephemeron-hasheq))
  (define (get doc) (hash-ref table doc '()))
  (define p
    (make-annotation-provider
     #:list get
     #:add! (lambda (doc a) (watch-engine! doc) (hash-set! table doc (append (get doc) (list a))) a)
     #:update! (lambda (doc a)
                 (hash-set! table doc (for/list ([x (in-list (get doc))])
                                        (if (equal? (annotation-id x) (annotation-id a)) a x))))
     #:delete! (lambda (doc a)
                 (hash-set! table doc (filter (lambda (x) (not (equal? (annotation-id x) (annotation-id a)))) (get doc))))))
  (hash-set! store-tables p table)
  (add-hook! 'text-edited (lambda (doc s old-end new-len) (carry-all! table doc s old-end new-len)))
  p)

;; An engine tab: its change sets, gathered as they apply, are carried through every session store
;; once the edit is counted (the document's edit-version moves after its watchers hear of it, so an
;; anchor made before would be stale at once); replacements last first, so each one's offsets are
;; still those of the text it applies to.
(add-hook! 'text-changed
           (lambda (tab)
             (define css (hash-ref engine-pending tab '()))
             (when (pair? css)
               (hash-remove! engine-pending tab)
               (for* ([table (in-list (hash-values store-tables))]
                      [cs (in-list (reverse css))]
                      [r (in-list (reverse (changes-replacements cs)))])
                 (carry-all! table tab (car r) (cadr r) (string-length (caddr r)))))))

;; Engine documents whose change sets are gathered for their tab: tab -> change sets, newest first.
(define engine-pending (make-weak-hasheq))
(define engine-watched (make-ephemeron-hasheq))   ; engine document -> #t
(define (watch-engine! doc)
  (define d (text-model-document doc))
  (when (and d (not (hash-ref engine-watched d #f)))
    (hash-set! engine-watched d #t)
    (send d add-changes-watcher! (lambda (cs) (hash-update! engine-pending doc (lambda (l) (cons cs l)) '())))))

(define (session-store? p) (and (hash-ref store-tables p #f) #t))

(define (session-store-set! p doc as)
  (define table (hash-ref store-tables p (lambda () (raise-argument-error 'session-store-set! "a session store" p))))
  (watch-engine! doc)
  (hash-set! table doc as)
  (run-hook 'annotations-changed doc))

;; After an edit of [s, old-end) into new-len characters: every annotation of doc re-anchored at
;; the new edit-version. 'annotations-changed runs only when a state changed, not on every key.
(define (carry-all! table doc s old-end new-len)
  (define as (hash-ref table doc '()))
  (when (pair? as)
    (define e (edit s old-end (make-string new-len #\space)))   ; map-position reads only the length
    (define carried (for/list ([a (in-list as)]) (carry a doc e)))
    (hash-set! table doc carried)
    (unless (equal? (map annotation-state as) (map annotation-state carried))
      (run-hook 'annotations-changed doc))))

(define (carry a doc e)
  (define loc (anchor-locator (annotation-anchor a)))
  (cond
    [(not (offset-range? loc)) a]           ; a model's locator: its provider keeps it current
    [else
     (define start (car loc))
     (define end (cdr loc))
     ;; text typed at either edge stays outside the range
     (define ns (map-position (list e) start 'after))
     (define ne (if (= start end) ns (max ns (map-position (list e) end 'before))))
     (define state
       (cond [(not (eq? (annotation-state a) 'open)) (annotation-state a)]
             [(and (eq? (annotation-kind a) 'suggestion) (edit-touches? e start end)) 'outdated]
             [(and (eq? (annotation-kind a) 'comment) (< start end) (= ns ne)) 'outdated]
             [else 'open]))
     (struct-copy annotation a [anchor (make-anchor (text-of doc) (cons ns ne))] [state state])]))

;; Does edit e remove characters of [start, end), or insert strictly inside it?
(define (edit-touches? e start end)
  (define s (edit-start e))
  (define en (edit-end e))
  (or (and (< s en) (< s end) (> en start))
      (< start s end)))

;; The store every document without a provider of its own uses.
(define session-annotations (make-session-store))

;; ---- reading --------------------------------------------------------------------------------

(define (document-annotations doc) ((annotation-provider-list (annotation-provider-for doc)) doc))

(define (find-annotation doc id)
  (findf (lambda (a) (equal? (annotation-id a) id)) (document-annotations doc)))

;; #t, or why annotations of doc cannot be changed now.
(define (annotations-editable doc) ((annotation-provider-editable (annotation-provider-for doc)) doc))

;; The open annotation whose range holds pos, the narrowest if several do; #f if none.
(define (annotation-at doc pos)
  (define hits
    (for/list ([a (in-list (document-annotations doc))]
               #:when (eq? (annotation-state a) 'open)
               #:when (let-values ([(s e) (annotation-range a)]) (and s (<= s pos e))))
      a))
  (and (pair? hits)
       (argmin (lambda (a) (let-values ([(s e) (annotation-range a)]) (- e s))) hits)))

;; The open annotations under an offset selection (or the caret), narrowest first.
(define (default-ids-at-selection lister doc)
  (define s (send (text-of doc) get-start-position))
  (define e (send (text-of doc) get-end-position))
  (define hits
    (for/list ([a (in-list (lister doc))]
               #:when (eq? (annotation-state a) 'open)
               #:when (let-values ([(as ae) (annotation-range a)]) (and as (<= as s) (<= e ae))))
      a))
  (map annotation-id (sort hits < #:key (lambda (a) (let-values ([(as ae) (annotation-range a)]) (- ae as))))))

;; The selected text of doc, (start . end), as its provider reads it.
(define (annotation-selection doc) ((annotation-provider-selection (annotation-provider-for doc)) doc))

(define (annotation-ids-at-selection doc)
  ((annotation-provider-ids-at-selection (annotation-provider-for doc)) doc))

;; Can doc's format store this action? (one of annotation-capabilities)
(define (annotation-capable? doc cap)
  (and (memq cap ((annotation-provider-capabilities (annotation-provider-for doc)) doc)) #t))

;; ---- changing -------------------------------------------------------------------------------

(define id-counter 0)
(define (next-id) (set! id-counter (add1 id-counter)) (format "rackmac-~a" id-counter))
(define (now) ((current-clock)))
(define (me) (setting-ref 'author-name))

(define (check-editable who doc [cap #f])
  (define e (annotations-editable doc))
  (unless (eq? e #t) (raise-user-error who "~a" e))
  (when (and cap (not (annotation-capable? doc cap)))
    (raise-user-error who "this document's format cannot store that")))

(define (add! doc a)
  (define stored ((annotation-provider-add! (annotation-provider-for doc)) doc a))
  (run-hook 'annotations-changed doc)
  stored)

(define (update! doc a)
  ((annotation-provider-update! (annotation-provider-for doc)) doc a)
  (run-hook 'annotations-changed doc)
  a)

;; The stored version of a (its anchor may have moved since the caller read it).
(define (current doc a)
  (or (find-annotation doc (annotation-id a))
      (raise-argument-error 'annotations "an annotation of this document" a)))

(define (new-comment! doc start end text)
  (check-editable 'new-comment! doc 'add)
  (add! doc (make-annotation #:id (next-id) #:anchor (make-anchor (text-of doc) (cons start end)) #:text text)))

(define (new-suggestion! doc start end replacement [text ""])
  (check-editable 'new-suggestion! doc 'suggest)
  (add! doc (make-annotation #:id (next-id) #:anchor (make-anchor (text-of doc) (cons start end)) #:text text
                             #:kind 'suggestion #:replacement replacement)))

;; Changes the words of a comment (not a suggestion's replacement), where the format can store that.
(define (edit-annotation! doc a text)
  (check-editable 'edit-annotation! doc 'edit)
  (update! doc (struct-copy annotation (current doc a) [text text])))

(define (delete-annotation! doc a)
  (check-editable 'delete-annotation! doc 'delete)
  (define c (current doc a))
  (define del (annotation-provider-delete! (annotation-provider-for doc)))
  (unless del (raise-user-error 'delete-annotation! "this document's format cannot delete that"))
  (del doc c)
  (run-hook 'annotations-changed doc))

(define (reply-to! doc a text)
  (check-editable 'reply-to! doc 'reply)
  (define c (current doc a))
  (update! doc (struct-copy annotation c [replies (append (annotation-replies c) (list (make-reply text)))])))

(define (resolve-annotation! doc a)
  (check-editable 'resolve-annotation! doc 'resolve)
  (update! doc (struct-copy annotation (current doc a) [state 'resolved])))

(define (reopen-annotation! doc a)
  (check-editable 'reopen-annotation! doc 'resolve)
  (define c (current doc a))
  (unless (eq? (annotation-state c) 'resolved)
    (raise-user-error 'reopen-annotation! "only a resolved comment or suggestion can be reopened"))
  (update! doc (struct-copy annotation c [state 'open] [outcome #f])))

;; An open suggestion whose anchor is current, in a document whose annotations can change.
(define (can-accept? doc a)
  (define c (find-annotation doc (annotation-id a)))
  (and c (eq? (annotation-kind c) 'suggestion) (eq? (annotation-state c) 'open)
       (not (anchor-stale? (annotation-anchor c)))
       (eq? (annotations-editable doc) #t)))

;; Applies the replacement through the document's owner, then marks the suggestion resolved over
;; the new text (in a session store the replacement's own edit has just marked it outdated).
(define (accept-suggestion! doc a)
  (unless (can-accept? doc a)
    (raise-user-error 'accept-suggestion! "this suggestion is outdated or cannot be changed now"))
  (define c (current doc a))
  (define-values (s e) (annotation-range c))
  ((annotation-provider-accept! (annotation-provider-for doc)) doc c)
  (define after (or (find-annotation doc (annotation-id c)) c))
  (update! doc (struct-copy annotation after
                            [state 'resolved]
                            [outcome 'accepted]
                            [anchor (if s
                                        (make-anchor (text-of doc) (cons s (+ s (string-length (annotation-replacement c)))))
                                        (annotation-anchor after))])))

(define (reject-suggestion! doc a)
  (check-editable 'reject-suggestion! doc)
  (define c (current doc a))
  ((annotation-provider-reject! (annotation-provider-for doc)) doc c)
  ;; a model's provider may have removed it (a .docx change, once rejected, is gone)
  (update! doc (struct-copy annotation (or (find-annotation doc (annotation-id c)) c) [state 'resolved] [outcome 'rejected])))


;; The authors of doc's open suggestions, in the order their first one appears.
(define (suggestion-authors doc)
  (remove-duplicates (for/list ([a (in-list (document-annotations doc))]
                                #:when (and (eq? (annotation-kind a) 'suggestion) (eq? (annotation-state a) 'open)))
                       (annotation-author a))))

;; Accepts or rejects (mode 'accept or 'reject) every open suggestion by author: through the provider's
;; resolve-author! when it has one, else one at a time.
(define (resolve-by-author! doc author mode)
  (check-editable 'resolve-by-author! doc)
  (define p (annotation-provider-for doc))
  (define (open-by-author)
    (filter (lambda (a) (and (eq? (annotation-kind a) 'suggestion) (eq? (annotation-state a) 'open)
                             (equal? (annotation-author a) author)))
            (document-annotations doc)))
  (cond
    [(annotation-provider-resolve-author! p)
     ((annotation-provider-resolve-author! p) doc author mode)
     (run-hook 'annotations-changed doc)]
    [else
     (let loop ([seen '()])
       (define next (findf (lambda (a) (not (member (annotation-id a) seen))) (open-by-author)))
       (when next
         (if (eq? mode 'accept) (accept-suggestion! doc next) (reject-suggestion! doc next))
         (loop (cons (annotation-id next) seen))))]))

(define (reveal-annotation! doc a)
  ((annotation-provider-reveal! (annotation-provider-for doc)) doc (current doc a)))

;; ---- Save Review as Note --------------------------------------------------------------------

(define (review-note-name title) (format "~a — Review.md" title))

(define (one-line s [limit 80])
  (define flat (string-normalize-spaces s))
  (if (> (string-length flat) limit) (string-append (substring flat 0 (sub1 limit)) "…") flat))

(define (author-label s) (if (string=? (string-trim s) "") "no name" s))
(define (when-label secs) (if secs (date-time-string secs) "no date"))

(define (indented text) ; continuation lines of a list item
  (string-join (for/list ([l (in-list (string-split text "\n" #:trim? #f))]) (string-append "  " l)) "\n"))

;; A review as a Markdown note (docs/ASSISTANT-DESIGN.md §1.3): each comment or suggestion a
;; list item, its quoted text and replies under it, linking back to the document with [[title]].
;; quote-of: annotation -> the anchored text, or #f.
(define (review->markdown title annotations quote-of #:date [secs (now)])
  (define (item a)
    (define q (quote-of a))
    (define head
      (string-append
       (if (eq? (annotation-kind a) 'suggestion) "- **Suggestion**" "- **Comment**")
       (format " by ~a, ~a" (author-label (annotation-author a)) (when-label (annotation-time a)))
       (cond [(annotation-outcome a) => (lambda (o) (format " (~a)" o))]
             [(eq? (annotation-state a) 'open) ""]
             [else (format " (~a)" (annotation-state a))])
       (cond
         [(annotation-detail a) => (lambda (d) (format ": ~a." (one-line d)))]
         ;; a resolved suggestion's anchor sits on whatever the text is now, so only the
         ;; suggested text is reported for it
         [(and (eq? (annotation-kind a) 'suggestion) (eq? (annotation-state a) 'resolved))
          (format ": suggested “~a”." (one-line (annotation-replacement a)))]
         [(eq? (annotation-kind a) 'suggestion)
          (format ": replace “~a” with “~a”." (one-line (or q "")) (one-line (annotation-replacement a)))]
         [q (format ", on “~a”:" (one-line q))]
         [else ":"])))
    (define body (if (string=? (string-trim (annotation-text a)) "") '() (list (indented (annotation-text a)))))
    (define replies
      (for/list ([r (in-list (annotation-replies a))])
        (format "  - Reply by ~a, ~a: ~a" (author-label (reply-author r)) (when-label (reply-time r))
                (one-line (reply-text r) 400))))
    (string-join (append (list head) body replies) "\n"))
  (string-append
   (string-join
    (append (list (format "# Review of ~a" title) ""
                  (format "From [[~a]], ~a." title (date-time-string secs)) "")
            (if (null? annotations) (list "No comments.") (map item annotations)))
    "\n")
   "\n"))
