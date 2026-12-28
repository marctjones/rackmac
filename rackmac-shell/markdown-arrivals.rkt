#lang racket/base
;; What a note does with what is pasted or dropped into it (rackmac #963):
;;
;; - A picture is kept beside the note, in the folder `<note's name> assets`, and shows where it was put. One that is in the note's folder already
;;   stays where it is.
;; - Any other file becomes a link to it, and a note in the same folder one by its name, [[Other]].
;; - A web address that is pasted over chosen words makes them a link.
;; - Paste with Formatting puts what another program copied there as Markdown, with its headings, lists, tables and links (#613). Paste puts its words alone, as the owner
;;   decided (docs/DECISIONS.md, 2026-12-18). Nothing is fetched for either.
;;
;; Copy and Cut give other programs the place as HTML too, so that Word and Outlook show it with its headings, lists and tables. Where the note shows its marks, and in the words
;; that go with it always, it is Markdown.
;;
;; The file keeps ordinary Markdown with relative targets, so a folder of notes can be moved. Each is one step of Undo, which leaves the picture's file.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" as-html ask-choice call-soon choose-file document-path document-save! document-set-ref request-clipboard signal-peek)
         (only-in "../rally/rally/text.rkt" html->styled-text rtf->styled-text styled-text-string) "../rackmac-notes/from-copied.rkt" "../rackmac-notes/to-copied.rkt"
         (only-in "../rally/rally/draw.rkt" picture? write-picture)
         (only-in "../rally/rally/editor.rkt" rope->string rope-ref-string sel-range-from sel-range-to selection-cursor selection-main)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         "arrivals.rkt" (only-in "commands.rkt" edit-document! read-only-document? text-edits-type) "elsewhere.rkt" "file-names.rkt" "files.rkt" "links.rkt"
         "markdown-parse.rkt" "menus.rkt" "workspace.rkt")
(provide add-markdown-arrivals!
         (contract-out
          ;; What stands for a file in a note that is in the folder. picture?: whether it shows.
          [markdown-for-file (-> path? path? boolean? string?)]
          [assets-folder (-> path? path?)]                 ; where the pictures of a note are, by its own path
          [path->target (-> path? path? string?)]          ; what a link to the first says in a note that is in the second, a folder
          [in-parentheses (-> string? string?)]))          ; an address as it stands in a link

(define here (in-kind 'markdown))
(define picture-name #px"(?i:[.](?:png|jpe?g|jpe|gif|bmp|svg))$")

;; The edits are of that version of the text; the documents service moves them past what was typed since.
(define (insert! view edits version) (when (view-record (signal-peek workspace-signal) view) (void (run-from-window! view 'insert-in-note edits version))))       ; it may be closed by now

;; ---- an address over chosen words -------------------------------------------------------------------

(define (link-over! view pasted from to version)
  (define address (string-trim pasted))
  (define record (view-record (signal-peek workspace-signal) view))
  (define words (if (< from to) (rope-ref-string (document-text (document-record-value record)) from to) ""))
  (and (eq? (first (link-place address #f)) 'web)
       (not (regexp-match? #px"^\\s*$|[][\r\n`]" words))
       (not (eq? (first (link-place (string-trim words) #f)) 'web))      ; an address over another takes its place
       (begin (insert! view (list (list from from "[") (list to to (format "](~a)" (in-parentheses address)))) version) #t)))
;; An address may have parentheses, which would end the link.
(define (in-parentheses address) (string-replace (string-replace address "(" "%28") ")" "%29"))

;; ---- files and pictures -----------------------------------------------------------------------------

;; things: paths, and pictures without a file. promised?: the files are in a folder made for them, so all are kept beside the note, and the folder goes.
(define (bring! view things from to version #:promised? [promised? #f])
  (with-folder view #:else (lambda () (when promised? (forget! things)))
    (lambda (note)
      (void (thread (lambda ()
                      (define made (elsewhere 'keep-files #:parallel? #f (lambda () (cons 'made (for/list ([t (in-list things)]) (markdown-for (if promised? (kept-beside t note) t) note))))))
                      (when promised? (forget! things))
                      (call-soon (lambda ()
                                   (if (pair? made)
                                       (insert! view (list (list from to (string-join (cdr made) "\n"))) version)
                                       (tell! made))))))))))
(define (forget! promised) (delete-directory/files (path-only (first promised)) #:must-exist? #f))
(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))

;; Links start from the note's folder, so a note without one is saved first.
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
(define (markdown-for thing note)
  (define folder (path-only note))
  (cond
    [(picture? thing)
     (define bytes (write-picture thing 'png))
     (markdown-for-file (kept-in-assets note (lambda (assets)
                                (free-name assets "Picture 1.png" (lambda (path) (call-with-output-file path #:exists 'error (lambda (out) (void (write-bytes bytes out))))))))
                        folder #t)]
    [(and (file-exists? thing) (regexp-match? picture-name (path->string thing)))
     (define inside? (let ([way (find-relative-path folder (simple-form-path thing))]) (and (relative-path? way) (not (eq? (first (explode-path way)) 'up)))))
     (markdown-for-file (if inside?
                            thing
                            (kept-beside thing note))
                        folder #t)]
    [else
     (define made (markdown-for-file thing folder #f))
     (define place (link-place (path->target thing folder) note))
     (when (eq? (first place) 'refused) (raise-user-error (second place)))
     made]))

;; Makes a file of that name, or of the first one after it that is free: "Plan.png", "Plan 2.png". write!: makes it, and fails where there is one.
(define (free-name folder name write!)
  (define-values (stem number ending) (apply values (cdr (regexp-match #px"^(.*?)(?: ([0-9]{1,6}))?([.][^.]*)?$" name))))
  (let next ([n (if number (string->number number) 1)] [tried name])
    (define path (build-path folder tried))
    (cond [(with-handlers ([exn:fail:filesystem:exists? (lambda (_) #f)]) (write! path) #t) path]
          [else (next (add1 n) (format "~a ~a~a" stem (add1 n) (or ending "")))])))

(define (markdown-for-file path folder picture?)
  (define name (path->string (or (file-name-from-path path) path)))
  (define stem (path->string (path-replace-extension (string->path name) #"")))
  (define target (path->target path folder))
  (cond
    [picture? (format "![~a](~a)" (escaped stem) target)]
    [(and (equal? (path-only (simple-form-path path)) (path-only (simple-form-path (build-path folder "x")))) (regexp-match? #rx"(?i:[.]md)$" name) (not (regexp-match? #rx"[][#|]" stem)))
     (format "[[~a]]" stem)]
    [else (format "[~a](~a)" (escaped name) target)]))
(define (escaped words) (regexp-replace* #px"[][\\\\`*_<]" words "\\\\&"))
;; Relative, with what would end a link or mean something else in one written as a percent sign and a number.
(define (path->target path folder)
  (define way (path->string (find-relative-path (simple-form-path folder) (simple-form-path path))))
  (regexp-replace* #px"[ %#?()<>\"\\\\]" (if (eq? (system-type) 'windows) (string-replace way "\\" "/") way)
                   (lambda (c) (string-append "%" (string-upcase (number->string (char->integer (string-ref c 0)) 16))))))

(define (arrive! view form value from to version)
  (case form
    [(text) (link-over! view value from to version)]
    [(files) (bring! view (map string->path value) from to version) #t]
    [(promised) (bring! view (map string->path value) from to version #:promised? #t) #t]
    [(picture) (bring! view (list value) from to version) #t]))

;; ---- the commands -----------------------------------------------------------------------------------

(define (add-markdown-arrivals!)
(void (register! 'text-arrivals 'markdown arrive! #:scope here))
(void (register! 'text-copies 'markdown
                 (lambda (view from to)
                   (define value (document-record-value (view-record (signal-peek workspace-signal) view)))
                   (list (as-html (lambda () (copied-html (parsed value) from to)))))
                 #:scope here))
(void (register! 'text-copies 'markdown (lambda (_view _from _to) '()) #:scope (in-mode 'markdown-source #:kind 'markdown)))
(define-command (insert-in-note [edits text-edits-type] [version number-type])
  #:title "Insert" #:help "Puts a link or a picture in the note."
  #:applies (lambda (ctx) (and (context-view ctx) (context-record ctx) #t)) #:scope here
  (let ([now (document-record-version (context-record ctx))] [view (context-view ctx)])
    (edit-document! ctx edits #:base version #:label "Insert")
    (when (= version now)
      (define end (for/sum ([e (in-list edits)]) (+ (string-length (third e)) (- (first e) (second e)))))
      (arrange! (lambda (w)
                  (define its (view-of w view))
                  (if its ((view-change view (with-view its #:selection (selection-cursor (+ (second (last edits)) end)))) w) w))))))
;; ---- what was copied with its formatting

(define readers (list (cons 'html (lambda (s) (html->styled-text s #:rich? #t))) (cons 'rtf (lambda (s) (rtf->styled-text s #:rich? #t)))))
(for ([r (in-list '(html rtf))]) (void ((cdr (assq r readers)) "")))       ; loaded before a thread needs them (rackmac #923)
(define (paste-formatted! view selection version)
  (define-values (from to) (values (sel-range-from selection) (sel-range-to selection)))
  (define (words! s) (insert! view (list (list from to s)) version))
  (let ask ([forms '(html rtf text)])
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
                                            (let ([record (view-record (signal-peek workspace-signal) view)])
                                              (when record (words! (if (cdr made) (car made) (with-room (car made) (rope->string (document-text (document-record-value record))) from to)))))
                                            ;; it says nothing that can be read, or more than is read: the next form
                                            (ask (rest (memq form forms)))))))))])))))
;; Paragraphs stand on lines of their own, with an empty one before and after them.
(define (with-room markdown text from to)
  (define-values (before after) (values (substring text 0 (min from (string-length text))) (substring text (min to (string-length text)))))
  (define room-before (cond [(regexp-match? #px"(?:^|\n\r?\n)$" before) ""] [(regexp-match? #rx"\n$" before) "\n"] [else "\n\n"]))
  (define room-after (cond [(regexp-match? #px"^\r?\n(?:\r?\n|$)" after) ""] [(string=? after "") "\n"] [(regexp-match? #px"^\r?\n" after) "\n"] [else "\n\n"]))
  (define all (string-append room-before markdown room-after))
  (if (regexp-match? #rx"\r\n" text) (string-replace all "\n" "\r\n") all))
(define (may-insert? ctx) (and (context-view ctx) (context-record ctx) (not (read-only-document? (context-record ctx)))))
(define (place-in ctx) (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0))))
(define-command (paste-formatted)
  #:title "Paste with &Formatting" #:repeatable? #f #:applies may-insert? #:scope here
  #:help "Pastes what was copied in another program with its headings, lists, tables, links, bold and italic. Paste puts only the words there."
  (let ([view (context-view ctx)] [place (place-in ctx)] [version (document-record-version (context-record ctx))])
    (call-soon (lambda () (paste-formatted! view place version)))))
(void (register! 'menu-item 'paste-formatted (menu-item 'paste-formatted 'edit 20 15) #:scope here))
(define-command (insert-file)
  #:title "Insert Pictures or &Files\u2026" #:help "Shows pictures in the note, which are kept beside it, and links to other files." #:repeatable? #f
  #:applies may-insert? #:scope here
  (let* ([view (context-view ctx)] [at (place-in ctx)] [version (document-record-version (context-record ctx))])
    (call-soon (lambda ()
                 (choose-file #f 'open #:multiple? #t #:title "Insert Pictures or Files"
                              (lambda (paths) (when (pair? paths) (bring! view (map (lambda (p) (if (path? p) p (string->path p))) paths) (sel-range-from at) (sel-range-to at) version))))))))
(void (register! 'menu-item 'insert-file (menu-item 'insert-file 'format 50 20) #:scope here)))
