#lang racket/base
;; Passages (rackmac #1018): text that is used again, such as a clause, a signature or a reply, each a small note in one folder, which a team can share. The name of the
;; file is the name of the passage, and a line `short: ;sig` in its front matter a short name, which offers it while a person types. Its text is what comes after the
;; front matter, and may have blanks (blank-form.rkt). In a note and a plain text it goes in as it is written, and in a document with formatting, with that. Nothing in one is run.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon choose-file column row scroll-area setting signal signal-peek signal-set! text text-field)
         (only-in "../rally/rally/editor.rkt" html->styled-text make-editor-state rope->string sel-range-from sel-range-to selection-main state-styled-text styled-text->html)
         (only-in "../rally/rally/platform/files.rkt" cloud-only?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-read file-write! folder-file folder-list folder-make! folder-subfolder)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text [document? text?])
         (only-in "../rackmac-markdown/edits.rkt" front-matter-field) (only-in "../rackmac-markdown/main.rkt" parse-document) "../rackmac-notes/blanks.rkt"
         "../rackmac-notes/from-copied.rkt" "../rackmac-notes/to-copied.rkt" (only-in "../rackmac-sheets/encoding.rkt" utf-8->text)
         "arrivals.rkt" "blank-form.rkt" (only-in "commands.rkt" read-only-document?) "completing.rkt" "date-words.rkt" (only-in "day-note.rkt" usual-blanks) "entries.rkt" "file-names.rkt" "folders.rkt" "menus.rkt" "picked.rkt" "picker.rkt" "workspace.rkt")
(provide insert-passage save-as-passage choose-passages-folder
         (contract-out
          [passage-text (-> string? string?)]                   ; of a file: without its front matter and the empty lines round it
          [passage-short-name (-> string? (or/c #f string?))]   ; as it is typed, with the ; before it
          [passages-folder (-> (or/c #f path?))]))              ; it need not be there yet

;; ---- the files --------------------------------------------------------------------------------------

(define chosen (setting 'passages-folder #f #:contract (or/c #f string?)))
(define usual-folder "Passages")
;; The one that the person chose, or else Passages in the first folder of notes.
(define (passages-folder)
  (cond [(signal-peek chosen) => string->path]
        [(first-notes-folder) => (lambda (folder) (build-path folder usual-folder))]
        [else #f]))

;; name: what stands for it, with the folder inside the passages' that it is in. content: of the file, or #f for one that is only in the cloud: it is read once it is chosen.
(struct passage (path name content))

(define front-matter #px"^---[ \t]*\r?\n(?s:.*?\n)??(?:---|[.]{3})[ \t]*(?:\r?\n|$)")
(define (passage-text content) (regexp-replaces content (list (list front-matter "") '(#px"^(?:[ \t]*\r?\n)+" "") '(#px"\\s+$" ""))))
(define (passage-short-name content)
  (define its (front-matter-field content "short"))
  (define name (and its (string-trim its)))
  (and name (regexp-match? #px"^;*[^\\s;]+$" name) (string-append ";" (string-trim name ";" #:right? #f #:repeat? #t))))

(define most 2000)                 ; passages
(define most-bytes 200000)         ; of one
(define deepest 5)

(define (call-with-folder path mode proc)
  (define g (make-grant (list 'folder (string->immutable-string (path->string path)) mode)))
  (dynamic-wind void (lambda () (proc g)) (lambda () (revoke-grant! g))))

;; What each file had when it was read: path -> (cons facts content). Read again only when it changed since. An immutable hash, as whoever asks while a person types can be stopped at any moment.
(define kept (hash))
(define (facts-of path) (cons (file-size path) (file-or-directory-modify-seconds path)))
(define (content-of file path)
  (define facts (facts-of path))
  (define had (hash-ref kept path #f))
  (cond [(and had (equal? (car had) facts)) (cdr had)]
        [(> (car facts) most-bytes) #f]
        [else
         (define content (utf-8->text (file-read file)))
         ;; the time of a change is in whole seconds: one that was changed just now can change again and look the same
         (when (> (- (current-seconds) (cdr facts)) 2) (set! kept (hash-set kept path (cons facts content))))
         content]))

;; All of them by name, those of a folder before those of the folders in it. For any thread. None where the folder is not there.
(define (read-passages)
  (define folder (passages-folder))
  (if (and folder (directory-exists? folder) (may-be-granted? folder))
      (call-with-folder folder 'read
        (lambda (g)
          (define found
            (let look ([g g] [path folder] [before ""] [depth deepest])
              (define entries (sort (filter (lambda (e) (not (string-prefix? (car e) "."))) (tried '() (lambda () (folder-list g)))) string<? #:key (lambda (e) (string-foldcase (car e)))))
              (define-values (folders files) (partition (lambda (e) (eq? (cdr e) 'folder)) entries))
              (append
               (for*/list ([e (in-list files)] #:when (note-name? (car e)) [p (in-value (one g path (car e) before))] #:when p) p)
               (if (zero? depth)
                   '()
                   (append* (for/list ([e (in-list folders)])
                              (define inner (tried #f (lambda () (folder-subfolder g (car e) 'read))))
                              (if inner (look inner (build-path path (car e)) (string-append before (car e) " / ") (sub1 depth)) '())))))))
          (take found (min most (length found)))))
      '()))
(define (tried otherwise thunk) (with-handlers ([exn:fail? (lambda (e) (log-info "rackmac: a passage was passed over: ~a" (exn-message e)) otherwise)]) (thunk)))
(define (one g folder file before)
  (define path (build-path folder file))
  (define name (string-append before (path->string (path-replace-extension (string->path file) #""))))
  (tried #f (lambda ()
              (define away? (cloud-only? path))
              (define content (and (not away?) (content-of (folder-file g file 'read) path)))
              (and (or away? content) (passage path name content)))))

;; ---- putting one in ---------------------------------------------------------------------------------

(define (can-take? ctx) (and (context-view ctx) (text? (context-value ctx)) (not (read-only-document? (context-record ctx)))))
(define-command (insert-passage)
  #:title "&Insert Passage\u2026" #:repeatable? #f
  #:help "Puts in a text that you use again, such as a clause or a signature, and asks for the blanks in it. Passages are the notes in your folder Passages."
  #:applies can-take?
  (let ([view (context-view ctx)]) (in-background read-passages (lambda (all) (offer! view all)))))

;; work: on a thread of its own. done: is given what it gives, on the window's.
(define (in-background work done)
  (void (spawn-task #:name 'passages (lambda (_w) (let ([made (work)]) (call-soon (lambda () (done made))))))))

(define (offer! view all)
  (cond
    [(null? all) (tell! "There are no passages yet. Select a text that you use again, and choose Edit > Save as Passage.")]
    [else
     (pick! (pick-request "Insert Passage" "Name of the passage, or words in it" #f
                          (for/list ([p (in-list all)] [i (in-naturals)])
                            (define content (passage-content p))
                            (candidate i (passage-name p) (and content (passage-short-name content)) (if content (beginning (passage-text content)) "It is in the cloud only, and is fetched when you choose it.")))
                          #f "")
            (lambda (answer) (when answer (insert! view (list-ref all (candidate-key answer))))))]))
(define (beginning words) (let ([one-line (string-normalize-spaces words)]) (if (> (string-length one-line) 300) (string-append (substring one-line 0 300) "\u2026") one-line)))

(define (insert! view p)
  (define (go! content)
    (define words (passage-text content))
    (ask-blanks! (passage-name p) words "Insert"
                 (lambda (value-of) (when value-of (put! view (fill-blanks words value-of) (regexp-match? #rx"(?i:[.]txt)$" (path->string (passage-path p))))))))
  (if (passage-content p)
      (go! (passage-content p))
      (in-background (lambda () (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a" (exn-message e)) #f)]) (read-one (passage-path p))))
                     (lambda (content) (if content (go! content) (tell! (format "\u201C~a\u201D could not be read." (passage-name p))))))))
(define (read-one path) (call-with-folder (path-only path) 'read (lambda (g) (utf-8->text (file-read (folder-file g (path->string (file-name-from-path path)) 'read))))))

(define (put! view words plain?)
  (when (view-record (signal-peek workspace-signal) view)       ; it may be closed by now
    (define document
      (and (takes-styled? view)
           (if plain? (words->document words) (html->document (copied-html (parse-document words) 0 (string-length words))))))
    (unless (and document (apply paste-styled! view (whole document))) (void (run-from-window! view 'paste-words words)))))

;; ---- while a person types ---------------------------------------------------------------------------

;; What is put in then is only words, so a document with formatting has no part in it (rally: a completion cannot do anything else). Its blanks stay, for Fill In Blanks.
(define (offered _view before _text _position)
  (define m (regexp-match-positions #px"(?:^|[\\s(\\[\"\u201C])(;[^\\s;]{1,40})$" before))
  (define typed (and m (string-foldcase (substring before (car (second m)) (cdr (second m))))))
  (define found
    (if typed
        (for*/list ([p (in-list (read-passages))] [content (in-value (passage-content p))] #:when content
                    [short (in-value (passage-short-name content))] #:when (and short (string-prefix? (string-foldcase short) typed)))
          (cons (format "~a  \u2013 ~a" short (passage-name p)) (fill-blanks (passage-text content) (usual-blanks (today)))))
        '()))
  (and (pair? found) (cons (car (second m)) found)))
(for ([kind (in-list '(markdown text))]) (void (register! 'text-completions (string->symbol (format "passages-~a" kind)) offered #:scope (in-kind kind))))

;; ---- making one -------------------------------------------------------------------------------------

(define (selected ctx)
  (define its (and (context-view ctx) (view-of (context-workspace ctx) (context-view ctx))))
  (define selection (and its (view-state-selection its)))
  (define main (and selection (selection-main selection)))
  (and main (text? (context-value ctx)) (< (sel-range-from main) (sel-range-to main)) main))
;; What is selected as a passage has it: formatting becomes Markdown.
(define (selected-words ctx main)
  (define value (context-value ctx))
  (define plain (substring (rope->string (document-text value)) (sel-range-from main) (sel-range-to main)))
  (define styled
    (and (takes-styled? (context-view ctx))
         (html->styled-text #:rich? #t (styled-text->html (state-styled-text (make-editor-state (document-text value) #:properties (document-properties value)) (sel-range-from main) (sel-range-to main))))))
  (if styled (let-values ([(markdown _inline?) (copied->markdown styled)]) markdown) plain))

(define-command (save-as-passage)
  #:title "Save as &Passage\u2026" #:repeatable? #f
  #:help "Keeps the selected text as a passage that you can put in anywhere, under a name and, if you like, a short name to type. Write {{client}} where something is to be asked for."
  #:applies (lambda (ctx) (and (selected ctx) #t))
  (let ([words (string-trim (selected-words ctx (selected ctx)))])
    (when (string=? words "") (raise-user-error "Only empty space is selected."))
    (call-soon (lambda () (if (passages-folder) (ask-name! words) (choose-folder! (lambda () (ask-name! words))))))))

(define (ask-name! words)
  (define give! (show-over! "Save as Passage" (lambda () (naming words (lambda (answer) (give! answer)))) void))
  (void))
(define (naming words give!)
  (define-values (name short problem) (values (signal "") (signal "") (signal "")))
  (define (field its label placeholder)
    (text-field its #:name label #:placeholder placeholder #:on-edit (lambda (s) (signal-set! its s) (signal-set! problem "")) #:on-enter save!))
  (define (save! . _)
    (define wrong (with-handlers ([exn:fail? exn-message]) (save-passage! (string-trim (signal-peek name)) (string-trim (signal-peek short)) words) #f))
    (if wrong (signal-set! problem wrong) (give! #t)))
  (column #:grow 1 #:gap 8 #:align 'stretch
          (scroll-area #:grow 1
                       (column #:gap 6 #:align 'stretch
                               (text "Name") (field name "Name" "Confidentiality, short")
                               (text "Short name, if you like") (field short "Short name" ";conf")
                               (text "Type the short name in a note, and the passage is offered." #:font 'caption #:foreground 'text-2 #:wrap? #t)
                               (text (beginning words) #:wrap? #t #:foreground 'text-2)))
          (text problem #:wrap? #t #:foreground 'error #:live 'polite)
          (row #:gap 8 (column #:grow 1) (button "Cancel" #:action (lambda () (give! #f))) (button "Save Passage" #:style-class 'accent #:action save!))))

;; Raises what is for the person.
(define (save-passage! name typed-short words)
  (check-name name)
  (define file (string-append name ".md"))
  (check-name file)
  (define short (and (not (string=? typed-short "")) (string-append ";" (string-trim typed-short ";" #:right? #f #:repeat? #t))))
  (when (and short (not (regexp-match? #px"^;(?:\\p{L}|\\p{N}|[_-]){1,30}$" short))) (raise-user-error "A short name has letters, digits, - and _ only, such as ;conf."))
  (define same (and short (findf (lambda (p) (and (passage-content p) (equal? (string-foldcase short) (let ([its (passage-short-name (passage-content p))]) (and its (string-foldcase its)))))) (read-passages))))
  (when same (raise-user-error (format "~a is the short name of \u201C~a\u201D." short (passage-name same))))
  (define folder (passages-folder))
  (define path (build-path folder file))
  (check-free path)
  ;; a template has no tasks of its own in Today (docs/OUTLINE-FORMAT.md, 2)
  (define content (string-append "---\ntemplate: true\n" (if short (format "short: ~a\n" short) "") "---\n\n" words "\n"))
  (define (write! g) (file-write! (folder-file g file) (string->bytes/utf-8 content)))
  (if (signal-peek chosen)
      (begin (unless (directory-exists? folder) (raise-user-error (format "The folder \u201C~a\u201D is not there. Choose File > Passages Folder." (name-of folder))))
             (call-with-folder folder 'read-write write!))
      (call-with-folder (path-only folder) 'read-write (lambda (g) (let ([inner (folder-subfolder g usual-folder)]) (folder-make! inner) (write! inner)))))
  (run-from-window! #f 'refresh-notes)
  (change-workspace! (message-change (make-message (format "\u201C~a\u201D is a passage now.~a" name (if short (format " Type ~a in a note, or choose Edit > Insert Passage." short) " Edit > Insert Passage puts it in.")) #:level 'info))))

(define (choose-folder! then)
  (choose-file #f 'folder #:title "Choose the Folder with Your Passages"
               (lambda (paths)
                 (when (pair? paths)
                   (define path (written-path (first paths)))
                   (cond [(may-be-granted? (string->path path)) (signal-set! chosen path) (then)]
                         [else (tell! (format "\u201C~a\u201D cannot be a folder of passages." (name-of (string->path path))))])))))
(define-command (choose-passages-folder)
  #:title "Passa&ges Folder\u2026" #:repeatable? #f
  #:help "Chooses the folder that your passages are in, such as one that you share with others. Until then it is the folder Passages in your first folder of notes."
  (call-soon (lambda () (choose-folder! (lambda () (change-workspace! (message-change (make-message (format "Passages are in \u201C~a\u201D now." (path->string (passages-folder))) #:level 'info))))))))

(void (register! 'menu-item 'insert-passage (menu-item 'insert-passage 'edit 33 10))
      (register! 'menu-item 'save-as-passage (menu-item 'save-as-passage 'edit 33 15))
      (register! 'menu-item 'choose-passages-folder (menu-item 'choose-passages-folder 'file 50 45)))
