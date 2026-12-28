#lang racket/base
;; Opening a link in a document (rackmac #977), by the command open-link, whoever asks for it: a click, the menu of a right click, Find a
;; Command, or a part. What a link opens is somebody else's choice when the document came from them, so (rackmac #862):
;;
;; - An address of the web or of mail goes to the system's browser or mail program. Where the words that show are another address, the
;;   person is told the real one first.
;; - A note opens here. One that is not there can be made. A text of a kind that a part of the person's brought opens here too.
;; - A file that can only be a document opens with the system. Any other is shown in its folder, and nothing starts it.
;; - A place on the network or on another disk is refused before anything asks the system about it: on Windows the asking alone sends
;;   the person's name and a proof of their password there.
;;
;; A kind of document has links when the registry says how to find one:
;;
;;   (register! 'text-links 'markdown (lambda (record position) (document-link 10 24 "other.md" "the other note")) #:scope (in-kind 'markdown))
(require racket/contract/base racket/list racket/path racket/string net/uri-codec net/url-string net/url-structs
         (only-in "../rally/rally/main.rkt" ask-choice call-soon computed signal-observe! signal-peek signal-ref)
         (only-in "../rally/rally/editor.rkt" sel-range-from selection-cursor selection-main)
         (only-in "../rally/rally/platform/files.rkt" open-file open-url reveal!)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-write!) (only-in "../rackmac-markdown/headings.rkt" slug)
         "entries.rkt" "file-names.rkt" "files.rkt" (only-in "folding.rkt" fold-link) "jumps.rkt" "menus.rkt" "outline.rkt" "registry-changes.rkt" "workspace.rkt")
(provide open-link (struct-out document-link)
         (contract-out
          [follow-click! (-> view-id? exact-nonnegative-integer? any)]       ; the link at this place was clicked
          [follow-target! (-> view-id? document-link? void?)]                ; for a view that finds its links itself; a click only
          [link-in-view (-> workspace? view-id? exact-nonnegative-integer? (or/c #f document-link?))]
          ;; Where a target leads, for a document in this file, or in none yet. Nothing on any disk is looked at.
          [link-place (->* (string? (or/c #f path?)) ((or/c 'windows 'unix 'macosx))
                           (or/c (list/c 'web string?) (list/c 'heading string?) (list/c 'path path? (or/c #f string?)) (list/c 'refused string?)))]
          [web-address? (-> string? boolean?)]               ; whether it is the whole address of a page or of mail, which such a link can open
          ;; Who knows where a note is that is not at the path of a link: proc is given the path, the link's target, and a procedure to call with where it is, or #f.
          [find-notes-with! (-> (-> path? string? (-> (or/c #f path?) any) any) void?)]
          ;; A file that Rackmac does not show itself, for the person's own click: a document opens with the system, any other is shown in its folder.
          [open-outside! (-> path? any)]
          [make-note! (-> path? any)]                        ; an empty one, and opens it; one that is there is only opened
          [slug (-> string? string?)]                        ; a heading as a link names it
          [says-another-address? (-> string? string? boolean?)]))      ; the words that show, and the target

(define-registry-kind text-links
  #:key symbol? #:value (-> document-record? exact-nonnegative-integer? (or/c #f document-link?))
  #:doc "Finds the link at a place in a document.")

;; Of entries with one name, the one in the nearest scope counts, so a mode can take a kind's away.
(define (link-in-view w view position)
  (define record (view-record w view))
  (or (fold-link w view position)
      (for/or ([e (in-list (if record (remove-duplicates (resolve-every 'text-links (chain-at w view)) eq? #:key entry-key) '()))]) (let ([link ((entry-value e) record position)]) (and link (own-command? link e w view) link)))))
;; A command that a link names is run as if the person had chosen it, so it can only be one of the part that found the link.
(define (own-command? link e w view)
  (or (not (command-link? link))
      (let ([c (resolve 'command (command-link-command link) (chain-at w view))]) (and c (eq? (entry-owner c) (entry-owner e))))))

;; ---- where a target leads -----------------------------------------------------------------------------

(define web #px"^(?i:https?://|mailto:)")
(define whole-address #px"^(?i:https?://|mailto:)[^\u0000-\u0020\u007f\"<>]+$")
(define (web-address? s) (regexp-match? whole-address s))
(define (link-place target document [system (system-type)])
  (define (no why) (list 'refused why))
  (define home (path->directory-path (find-system-path 'home-dir)))
  (define (at name heading)
    (cond
      [(regexp-match #px"^~(?:/+(.*))?$" name)            ; in the person's own folder, wherever the document is
       => (lambda (m) (within home (if (member (cadr m) '(#f "")) 'same (cadr m)) heading))]
      [(not (path-string? name)) (no "This link names no file.")]
      [(regexp-match? #rx"^[/\\\\][/\\\\]" name) (no "This link leads to another computer on the network. Rackmac does not open it.")]
      [(not (or document (complete-path? name))) (no "Save this document first: the link starts from its folder.")]
      [else (within (or (and document (path-only document)) home) name heading)]))
  (define (within folder name heading)
    (define path (simplify-path (path->complete-path name folder) #f))
    (if (equal? (disk-of path system) (disk-of folder system))
        (list 'path path heading)
        (no "This link leads to another disk or computer. Rackmac does not open it.")))
  (with-handlers ([exn:fail? (lambda (_) (no "This link cannot be read."))])
    (cond
      [(regexp-match? web target) (if (regexp-match? whole-address target) (list 'web target) (no "This is not an address that can be opened."))]
      [(regexp-match? #rx"^(?i:file):" target)
       (define url (string->url target))
       (if (member (url-host url) '(#f "" "localhost"))
           (at (path->string (url->path url)) (url-fragment url))
           (no "This link leads to another computer on the network. Rackmac does not open it."))]
      [(regexp-match #px"^([A-Za-z][A-Za-z0-9+.-]+):" target)       ; one letter is a disk of Windows
       => (lambda (m) (no (format "Rackmac does not open links that start with \u201C~a:\u201D." (cadr m))))]
      [else
       (define parts (regexp-match #rx"^([^#]*)(?:#(.*))?$" target))
       (define-values (name heading) (values (string-trim (uri-decode (cadr parts))) (and (caddr parts) (uri-decode (caddr parts)))))
       (if (string=? name "")
           (if heading (list 'heading heading) (no "This link leads nowhere."))
           (at name heading))])))

;; The disk that a complete path is on, by its name alone. On Windows its letter or its computer and share; elsewhere the folder where
;; the system shows another disk or a computer, or #f for this one's own.
(define (disk-of path system)
  (define steps (map (lambda (s) (string-foldcase (path->string s))) (explode-path path)))
  (if (eq? system 'windows)
      (first steps)
      (for/or ([folder (in-list '(("/" "volumes" 1) ("/" "system" "volumes" 1) ("/" "net" 1) ("/" "network" 1) ("/" "mnt" 1) ("/" "run" "media" 2)
                                  ("/" "media" 2)))])
        (define start (drop-right folder 1))
        (and (list-prefix? start steps) (take steps (min (length steps) (+ (length start) (last folder))))))))

;; Whether what shows for a link is itself an address, and another than it goes to.
(define (says-another-address? words target)
  (define said (string-trim words))
  (and (regexp-match? (if (regexp-match? web target)
                          #px"^(?i:https?://|mailto:)?[^\\s/]+[.]\\p{L}{2,}(?::\\d+)?(?:[/?#]\\S*)?$"
                          #px"^(?i:https?://|mailto:|www[.])\\S+$")
                      said)
       (not (string=? (bare said) (bare target)))))
(define (bare address)
  (string-foldcase (string-trim (regexp-replace #px"^(?i:www[.])" (regexp-replace web address "") "") "/" #:left? #f #:repeat? #t)))

;; ---- opening ------------------------------------------------------------------------------------------

(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))
(define (name-of path) (let ([name (file-name-from-path path)]) (if name (path->string name) (path->string path))))
(define (ask question detail yes on-yes)
  (ask-choice #f question (list yes "Cancel") (lambda (answer) (when (eqv? answer 0) (on-yes))) #:detail detail #:default 1))

;; On the window's thread, as all below.
(define (follow! view link)
  (if (command-link? link) (void (apply run-from-window! view (command-link-command link) (command-link-arguments link))) (follow-target! view link)))
(define (follow-target! view link)
  (define record (view-record (signal-peek workspace-signal) view))
  (define place (link-place (document-link-target link) (and record (document-record-source record))))
  (define (go!)
    (with-handlers ([exn:fail? (lambda (e) (tell! (format "The link was not opened: ~a" (exn-message e))))])
      (case (first place)
        [(web) (open-url (second place))]
        [(heading) (leaving!) (go-to! view (second place))]
        [(path) (open-place! (second place) (third place) (document-link-target link))]
        [(refused) (tell! (second place))])))
  (if (and (not (eq? (first place) 'refused)) (says-another-address? (document-link-words link) (document-link-target link)))
      (ask (format "This link says \u201C~a\u201D and goes somewhere else. Open it?" (string-trim (document-link-words link)))
           (format "It goes to ~a" (document-link-target link)) "Open" go!)
      (go!)))

(define notes #px"(?i:[.](?:md|markdown|txt))$")
;; Files that hold a document and nothing that runs: no web page or SVG drawing, which can have a program in it, and none of the older or marked kinds of
;; Word, Excel and PowerPoint that can have macros. Rally's open-file refuses besides what the system would run in spite of its name.
(define documents
  #px"(?i:[.](?:pdf|docx|xlsx|pptx|odt|ods|odp|rtf|csv|tsv|png|jpe?g|gif|webp|heic|tiff?|bmp|mp3|m4a|wav|mp4|m4v|mov))$")

(define (own-kind? path)
  (define kind (kind-for path))
  (define e (registry-lookup 'document-kind (document-kind-name kind)))
  (and e (memq (owner-from (entry-owner e)) '(person installed)) (kind-is-a? (document-kind-name kind) 'text (current-registry)) (not (regexp-match? documents (name-of path)))))

(define find-note (lambda (_path _target answer) (answer #f)))
(define (find-notes-with! proc) (set! find-note proc))

(define (open-place! path heading target)
  (define name (name-of path))
  (cond
    [(directory-exists? path) (reveal! path)]
    [(file-exists? path)
     (cond [(line-named heading path) => (lambda (line) (leaving!) (let ([view (open-file! path)]) (when view (void (run-from-window! view 'go-to-line line)))))]
           [(or (regexp-match? notes name) (own-kind? path)) (leaving!) (let ([view (open-file! path)]) (when (and view heading) (go-to! view heading)))]
           [else (open-outside! path)])]
    [(and (regexp-match? notes name) (not (problem-with-name name)) (directory-exists? (or (path-only path) path)))
     (find-note path target
                (lambda (found)
                  (if (and found (file-exists? found))
                      (open-place! found heading target)
                      (ask (format "There is no note \u201C~a\u201D. Make it?" name) (format "It goes in ~a" (path->string (path-only path))) "Make Note" (lambda () (make-note! path))))))]
    [else (tell! (format "\u201C~a\u201D is not there." name))]))

;; The line that a link to a program names, as notes.md writes it: tidy.py#L12. Such a file is shown as text, and nothing runs it. Without a line it is shown in
;; its folder, as any other. #f for anything else, and for what stands for another file.
(define (line-named heading path)
  (define said (and heading (regexp-match #px"^L([1-9][0-9]{0,8})$" heading)))
  (and said (not (link-exists? path)) (eq? (document-kind-name (kind-for path)) 'code) (string->number (cadr said))))

(define (open-outside! path)
  (define name (name-of path))
  (define (show-in-folder! _e)
    (reveal! path)
    (tell! (format "\u201C~a\u201D is shown in its folder. Rackmac does not open this kind of file, since it could be a program." name)))
  ;; what stands for another file has only a name of its own
  (if (and (regexp-match? documents name) (not (link-exists? path)))
      (with-handlers ([exn:fail? show-in-folder!]) (open-file path))
      (show-in-folder! #f)))

;; By the door, which refuses what is Rackmac's own.
(define (make-note! path)
  (with-handlers ([exn:fail? (lambda (e) (tell! (format "The note was not made: ~a" (exn-message e))))])
    (unless (or (file-exists? path) (link-exists? path))
      (define g (make-grant (list 'file (string->immutable-string (path->string path)) 'read-write)))
      (dynamic-wind void (lambda () (file-write! g #"")) (lambda () (revoke-grant! g))))
    (void (open-file! path))))

;; ---- headings -----------------------------------------------------------------------------------------

;; Puts the caret at the heading. Those of a document that was just opened are worked out in the background: they are waited for, until
;; there are some, or the person has gone on to change the text or close it.
(define (go-to! view name)
  (define (version w) (let ([r (view-record w view)]) (and r (document-record-version r))))
  (define at-first (version (signal-peek workspace-signal)))
  (define headings
    (computed (lambda ()
                (define w (signal-ref workspace-signal))
                (if (and at-first (eqv? (version w) at-first)) (headings-in w view) 'over))))
  (define stop void)
  (define (look! found)
    (unless (null? found)
      (stop)
      (when (pair? found)
        (define wanted (slug name))
        (define heading (findf (lambda (h) (string=? (slug (outline-entry-title h)) wanted)) found))
        (if heading
            (update-view! view #:selection (selection-cursor (outline-entry-position heading)))
            (tell! (format "There is no heading \u201C~a\u201D here." name))))))
  (define now (signal-peek headings))
  (if (null? now) (set! stop (signal-observe! headings look!)) (look! now)))

;; ---- the command --------------------------------------------------------------------------------------

;; position: where the link is; without one, at the caret, or right before it.
(define (link-of ctx position)
  (define-values (w view) (values (context-workspace ctx) (context-view ctx)))
  (define selection (and view (view-of w view) (view-state-selection (view-of w view))))
  (define place (or position (and selection (sel-range-from (selection-main selection)))))
  (define (at p) (let ([link (link-in-view w view p)]) (and link (not (pressed-link? link)) link)))     ; a box opens nothing
  (and place (or (at place) (and (> place 0) (at (sub1 place))))))
(define-command (open-link [position number-type #:optional])
  #:title "&Open Link" #:help "Opens what the link at the caret leads to." #:repeatable? #f
  #:applies (lambda (ctx) (and (link-of ctx #f) #t))
  (let ([link (link-of ctx position)] [view (context-view ctx)])
    (unless link (raise-user-error "There is no link here."))
    (call-soon (lambda () (follow! view link)))))
(define (follow-click! view position)
  (define link (link-in-view (signal-peek workspace-signal) view position))
  (if (pressed-link? link) (follow! view link) (run-from-window! view 'open-link position)))
(void (register! 'menu-item 'context-open-link (menu-item 'open-link 'context 5 10)))
