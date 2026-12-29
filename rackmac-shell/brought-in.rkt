#lang racket/base
;; Files, pictures and formatted words that come into a text from outside. What the window does is here: it keeps a file beside the text, asks for files and reads the clipboard.
;; What stands for them in the text its kind says, so a part does this without a grant for any file (rackmac #963, #1036):
;;
;;   (register! 'text-arrivals 'markdown (lambda (form came chosen) (and (eq? form 'files) (links-to came))) #:scope (in-kind 'markdown))
;;
;; - A picture is kept beside the text, in the folder `<its name> assets`. One that is in the text's folder already stays where it is, and so does any other file.
;; - Files that another program only promised are all kept there.
;;
;; The targets are relative, so a folder of notes can be moved. Each is one step of Undo, which leaves the file that was kept.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon choose-file signal-peek)
         (only-in "../rally/rally/documents.rkt" document-path document-save! document-set-ref)
         (only-in "../rally/rally/transfer.rkt" as-html request-clipboard)
         (only-in "../rally/rally/text.rkt" html->styled-text rtf->styled-text styled-text-string) "../rackmac-notes/from-copied.rkt" "../rackmac-notes/to-copied.rkt"
         (only-in "../rally/rally/draw.rkt" picture? write-picture)
         (only-in "../rally/rally/editor.rkt" rope->string rope-ref-string sel-range-from sel-range-to selection-cursor selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         (only-in "commands.rkt" edit-document! read-only-document? text-edits-type) "elsewhere.rkt" "entries.rkt" "file-names.rkt" "files.rkt" "links.rkt" "workspace.rkt")
(provide text-arrivals-kind insert-in-text bring-files paste-as-markdown copied-as-html
         (contract-out
          ;; For a view whose kind takes what comes, else #f: a procedure of the form, what came, and the place it is for, from and to. It gives whether it takes it.
          [taker-in (-> view-id? (or/c #f procedure?))]
          [nearest (-> symbol? view-id? any/c)]            ; the value of the nearest entry of that kind, or #f
          [assets-folder (-> path? path?)]                 ; where the pictures of a note are, by its own path
          [as-target (-> string? string?)]                 ; a name of a file as a link says it
          [path->target (-> path? path? string?)]))        ; what a link to the first says in a note that is in the second, a folder

(define-registry-kind text-arrivals
  #:key symbol?
  ;; form: 'text, for words that were pasted, or 'files, for a list of arrived-file. chosen: the words that are selected there. It gives what goes in their place, or #f for what it does
  ;; not take, and then words are pasted as always. On the window's thread.
  #:value (-> (or/c 'text 'files) any/c string? (or/c #f string?))
  #:access '(documents change)
  #:doc "What a kind of document puts in its text for files, pictures and words that are pasted or dropped into it.")

(define (nearest kind view)
  (define w (signal-peek workspace-signal))
  (define all (if (view-record w view) (resolve-every kind (scope-chain w (current-registry) view)) '()))
  (and (pair? all) (entry-value (first all))))

(define (taker-in view)
  (define version (and (nearest 'text-arrivals view) (document-record-version (view-record (signal-peek workspace-signal) view))))
  (and version (lambda (form value from to) (arrive! view form value from to version))))
;; 'promised: files too, which another program, such as Mail or Photos, had only promised and wrote for this into a new folder. That folder goes once they are kept.
(define (arrive! view form value from to version)
  (case form
    [(text) (define words (said-of view 'text value from to))
            (and words (insert! view (list (list from to words)) version) #t)]
    [(files) (bring! view (map string->path value) from to version) #t]
    [(promised) (bring! view (map string->path value) from to version #:promised? #t) #t]
    [(picture) (bring! view (list value) from to version) #t]))

;; What the kind says, or #f. One that fails was reported by the kernel.
(define (said-of view form came from to)
  (define say (nearest 'text-arrivals view))
  (define words (and say (< from to) (rope-ref-string (text-of view) from to)))
  (and say (with-handlers ([exn:fail? (lambda (_) #f)]) (say form came (or words "")))))
(define (text-of view) (document-text (document-record-value (view-record (signal-peek workspace-signal) view))))

;; The edits are of that version of the text; the documents service moves them past what was typed since.
(define (insert! view edits version) (when (still-open? view) (void (run-from-window! view 'insert-in-text edits version))))
(define (still-open? view) (and (view-record (signal-peek workspace-signal) view) #t))
(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))

(define (in-a-text? ctx) (and (context-view ctx) (text? (context-value ctx))))
(define-command (insert-in-text [edits text-edits-type] [version number-type])
  #:title "Insert" #:help "Puts what came from outside in the text."
  #:applies in-a-text?
  (let ([now (document-record-version (context-record ctx))] [view (context-view ctx)])
    (edit-document! ctx edits #:base version #:label "Insert")
    (when (= version now)
      (define end (for/sum ([e (in-list edits)]) (+ (string-length (third e)) (- (first e) (second e)))))
      (arrange! (lambda (w)
                  (define its (view-of w view))
                  (if its ((view-change view (with-view its #:selection (selection-cursor (+ (second (last edits)) end)))) w) w))))))

;; ---- files and pictures -----------------------------------------------------------------------------

;; things: paths, and pictures without a file.
(define (bring! view things from to version #:promised? [promised? #f] #:paragraph? [paragraph? #f])
  (with-folder view #:else (lambda () (when promised? (forget! things)))
    (lambda (note)
      (void (thread (lambda ()
                      (define made (elsewhere 'keep-files #:parallel? #f (lambda () (for/list ([t (in-list things)]) (arrived (if promised? (kept-beside t note) t) note)))))
                      (when promised? (forget! things))
                      (call-soon (lambda ()
                                   (when (still-open? view)
                                     (define words (and (list? made) (said-of view 'files made from to)))
                                     (cond [words (insert! view (list (list from to (if paragraph? (apart view words from) words))) version)]
                                           [else (tell! (if (string? made) made "It could not be put in this text."))]))))))))))
;; With an empty line before it, and after it where there is none.
(define (apart view words at)
  (define text (rope->string (text-of view)))
  (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  (define rest (substring text (min at (string-length text))))
  (string-append break break words (if (regexp-match? #px"^[ \t]*(?:\r?\n[ \t]*(?:\r?\n|$)|$)" rest) "" (if (regexp-match? #px"^\r?\n" rest) break (string-append break break)))))
(define (forget! promised) (delete-directory/files (path-only (first promised)) #:must-exist? #f))

;; Links start from the text's folder, so one without a file is saved first.
(define (with-folder view go #:else [not-saved void])
  (define d (document-set-ref files view))
  (define (go-if-saved) (let ([path (signal-peek (document-path d))]) (when path (go (if (path? path) path (string->path path))))))
  (if (signal-peek (document-path d))
      (go-if-saved)
      (ask-choice #f "Save the note first?" (list "Save\u2026" "Cancel")
                  (lambda (answer) (if (eqv? answer 0) (document-save! d go-if-saved) (not-saved)))
                  #:detail "Pictures are kept in a folder beside the note, and links start from it." #:default 0)))

(define (assets-folder note) (build-path (path-only note) (string-append (path->string (path-replace-extension (file-name-from-path note) #"")) " assets")))
;; Gives what write! does, which makes a file in the folder it is given.
(define (kept-in-assets note write!)
  (define assets (assets-folder note))
  (with-handlers ([exn:fail:filesystem? (lambda (e) (log-warning "rackmac: ~a" (exn-message e)) (raise-user-error "It could not be kept beside the note."))])
    (make-directory* assets)
    (write! assets)))
(define (kept-beside path note)
  (kept-in-assets note (lambda (assets) (free-name assets (or (good-name (path->string (file-name-from-path path))) "File 1") (lambda (new) (copy-file path new))))))

;; On a thread of its own. A failure is told in the words it gives.
(define picture-name #px"(?i:[.](?:png|jpe?g|jpe|gif|bmp|svg))$")
(define (arrived thing note)
  (define folder (path-only note))
  (cond
    [(picture? thing)
     (define bytes (write-picture thing 'png))
     (arrival-of (kept-in-assets note (lambda (assets)
                                        (free-name assets "Picture 1.png" (lambda (path) (call-with-output-file path #:exists 'error (lambda (out) (void (write-bytes bytes out))))))))
                 folder #t)]
    [(and (file-exists? thing) (regexp-match? picture-name (path->string thing)))
     (define inside? (let ([way (find-relative-path folder (simple-form-path thing))]) (and (relative-path? way) (not (eq? (first (explode-path way)) 'up)))))
     (arrival-of (if inside? thing (kept-beside thing note)) folder #t)]
    [else
     (define place (link-place (path->target thing folder) note))
     (when (eq? (first place) 'refused) (raise-user-error (second place)))
     (arrival-of thing folder #f)]))
(define (arrival-of path folder picture?)
  (arrived-file (path->string (or (file-name-from-path path) path)) (path->target path folder)
                (equal? (path-only (simple-form-path path)) (path-only (simple-form-path (build-path folder "x")))) picture?))

;; Makes a file of that name, or of the first one after it that is free: "Plan.png", "Plan 2.png". write!: makes it, and fails where there is one.
(define (free-name folder name write!)
  (define-values (stem number ending) (apply values (cdr (regexp-match #px"^(.*?)(?: ([0-9]{1,6}))?([.][^.]*)?$" name))))
  (let next ([n (if number (string->number number) 1)] [tried name])
    (define path (build-path folder tried))
    (cond [(with-handlers ([exn:fail:filesystem:exists? (lambda (_) #f)]) (write! path) #t) path]
          [else (next (add1 n) (format "~a ~a~a" stem (add1 n) (or ending "")))])))

;; Relative, with what would end a link or mean something else in one written as a percent sign and a number.
(define (path->target path folder)
  (define way (path->string (find-relative-path (simple-form-path folder) (simple-form-path path))))
  (as-target (if (eq? (system-type) 'windows) (string-replace way "\\" "/") way)))
(define (as-target name)
  (regexp-replace* #px"[ %#?()<>\"\\\\]" name
                   (lambda (c) (string-append "%" (string-upcase (number->string (char->integer (string-ref c 0)) 16))))))

(define (place-in ctx) (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0))))
(define (may-insert? ctx) (and (in-a-text? ctx) (not (read-only-document? (context-record ctx)))))
;; For a part: its kind says under `text-arrivals` what stands for the files.
;; title: of the window that asks. below: where they go as a paragraph of their own, after what ends there; without it they go where the caret is.
(define-command (bring-files [title value-type] [below number-type #:optional])
  #:title "Choose Files to Put in a Text" #:help "Asks for pictures and other files, and puts what stands for them in the text." #:repeatable? #f
  #:applies (lambda (ctx) (and (may-insert? ctx) (nearest 'text-arrivals (context-view ctx)) #t))
  (let* ([view (context-view ctx)] [at (if below (selection-main (selection-cursor below)) (place-in ctx))] [version (document-record-version (context-record ctx))])
    (unless (string? title) (raise-argument-error 'bring-files "string?" title))
    (call-soon (lambda ()
                 (choose-file #f 'open #:multiple? #t #:title title
                              (lambda (paths) (when (pair? paths) (bring! view (map (lambda (p) (if (path? p) p (string->path p))) paths) (sel-range-from at) (sel-range-to at) version #:paragraph? (and below #t)))))))))

;; ---- words with their formatting ----------------------------------------------------------------------

;; For what a kind gives under `text-copies`: that stretch of a note, as other programs read it. It is made when one asks for it.
(define (copied-as-html tree from to) (as-html (lambda () (copied-html tree from to))))

(define readers (list (cons 'html (lambda (s) (html->styled-text s #:rich? #t))) (cons 'rtf (lambda (s) (rtf->styled-text s #:rich? #t)))))
(for ([r (in-list '(html rtf))]) (void ((cdr (assq r readers)) "")))       ; loaded before a thread needs them (rackmac #923)
;; Nothing is fetched for it.
(define (paste-formatted! view selection version wanted)
  (define-values (from to) (values (sel-range-from selection) (sel-range-to selection)))
  (define (words! s) (insert! view (list (list from to s)) version))
  (let ask ([forms wanted])
    (request-clipboard forms
      (lambda (form value)
        (case form
          [(#f) (tell! "There is no text to paste.")]
          [(text) (words! value)]
          [else
           (void (thread (lambda ()
                           (define made (elsewhere 'read-copied #:parallel? #f
                                                   (lambda ()
                                                     (define styled ((cdr (assq form readers)) value))
                                                     (and styled (not (string=? (string-trim (styled-text-string styled)) "")) (call-with-values (lambda () (copied->markdown styled)) cons)))))
                           (call-soon (lambda ()
                                        (if (pair? made)
                                            (when (still-open? view) (words! (if (cdr made) (car made) (with-room (car made) (rope->string (text-of view)) from to))))
                                            ;; it says nothing that can be read, or more than is read: the next form
                                            (ask (rest (memq form forms)))))))))])))))

;; forms: those that are taken, the best first.
(define (forms? v) (and (pair? v) (list? v) (andmap (lambda (f) (memq f '(html rtf text))) v)))
(define-command (paste-as-markdown [forms value-type])
  #:title "Paste as Markdown" #:help "Puts what was copied in another program in the text, with its formatting written as Markdown." #:repeatable? #f
  #:applies may-insert?
  (let ([view (context-view ctx)] [place (place-in ctx)] [version (document-record-version (context-record ctx))])
    (unless (forms? forms) (raise-argument-error 'paste-as-markdown "a list of 'html, 'rtf and 'text" forms))
    (call-soon (lambda () (paste-formatted! view place version forms)))))
