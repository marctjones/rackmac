#lang racket/base
;; The files behind the open views, as Rally's document set: it asks, says when to save, keeps copies of unsaved work and notices
;; when another program changes a file. The documents service has the content, and the workspace the tabs. A view's id is its
;; document's in the set.
;;
;; The person's files are read and written by the service `files`, whose provider is a part and may be another one (docs/REDESIGN.md
;; §3.2). It is handed a grant for the one file. Whatever it does, no work is lost by it: what a save left in the file is looked
;; at here, and written here when it is not what was to be saved, before Rally drops the copy of the unsaved work. Those copies
;; never go through the service.
(require racket/contract/base racket/file racket/list racket/path file/glob
         (only-in "../rally/rally/main.rkt" ask-choice call-soon computed signal signal-map
                  signal-observe! signal-peek signal-ref signal-set! signal?)
         (only-in "../rally/rally/dock.rkt" dock-apply dock-close-edit dock-find dock-first-group dock-insert dock-node-at dock-panes dock-tabs-panes dock-tabs? dock-select-edit dock-selected?)
         (only-in "../rally/rally/documents.rkt" document document? document-moved! document-path document-open! document-recover! document-save! document-set document-set-ids document-set-new! document-set-close! document-set-open! document-set-recover! document-set-ref document-set-tab-title document-set? document-stamp document-unsaved recovery-path recovery?)
         (only-in "../rally/rally/platform/paths.rkt" app-dirs-config app-dirs-data app-paths)
         (only-in "../rally/rally/platform/recovery.rkt" slot-delete! slot-write! slot? take-slot)
         (only-in "../rally/rally/editor.rkt" selection-cursor selection-length-ok?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text rope->bytes rope->string rope-length [document? text?])
         (only-in "../rackmac-sheets/encoding.rkt" bytes->text text->bytes) "application.rkt" "commands.rkt" "before-saving.rkt" (only-in "entries.rkt" kind-words kind-words? kind-words-name kind-words-several kind-words-new kind-words-order) "file-names.rkt" "held.rkt" "kinds/text.rkt" "part-name.rkt" "registry-changes.rkt" "versions.rkt" (only-in "waiting.rkt" waiting-content-version?) "workspace.rkt")
(provide
 application-name
 (contract-out
  [files document-set?]
  ;; Each shows the document, in a tab of its own when it has none; #f when there was nothing to show.
  [new-file! (->* () (symbol?) view-id?)]                     ; of the kind that is named
  [open-file! (-> path-string? (or/c #f view-id?))]
  [kind-shown-as (-> symbol? (listof symbol?) string?)]       ; what the status line calls a kind, in a view with these modes
  [kinds-in-settings (-> (listof (cons/c symbol? string?)))]  ; those that settings can be for alone, and what such documents are called
  [kinds-to-make (-> (listof (cons/c symbol? string?)))]      ; those that New makes an empty one of, and the menu entry's title
  [kind-for (-> path? document-kind?)]                      ; by the file's name; text when no kind has it
  [named-kind? (-> path? boolean?)]                         ; whether a file with this name is of a kind that Rackmac shows, other than plain text
  ;; What is in no file of the person's, such as an attachment, in a tab with this name. It is in no file until they save it. #f when it cannot be shown,
  ;; which they are told.
  ;; to-read?: it can be read and copied from, and not changed.
  [open-copy! (->* (string? bytes?) (#:to-read? boolean?) (or/c #f view-id?))]
  ;; What the document would be if its file had these bytes; and the file that it would be now, a text in UTF-8. Both raise what is for the person.
  [content-from-bytes (-> document-record? bytes? any/c)]
  [bytes-to-save (-> document-record? bytes?)]
  [file-title (-> view-id? signal?)]                          ; for the menu Window
  [file-name (-> view-id? signal?)]                           ; the same, without the mark of what is not saved
  [file-unsaved (-> view-id? signal?)]
  ;; Reads the view's file again, by the way of showing it that the view has now. Whether it was read; the person is told when it was not.
  [read-again! (-> view-id? boolean?)]
  ;; Whether the view shows its file by another kind than the one of its source (text-source below): #f, or 'page, or 'source.
  [source-or-page (-> workspace? view-id? (or/c #f 'page 'source))]
  [recover-file! (-> recovery? (or/c #f view-id?))]
  ;; Closes it, and asks first when there is something to save. What is still being typed counts; when that could not be put in the document, the view stays.
  [close-file! (-> view-id? void?)]
  [show-view! (-> view-id? any)]                              ; brings its tab to the front, with the focus
  ;; Opens the file whose tab was closed last and that is still there, where the tab was, with the caret and the scroll it had. #f when there is none.
  [reopen-closed! (-> (or/c #f view-id?))]
  [closed-any? (-> boolean?)]
  [refusal? (-> string? boolean?)]                            ; whether this is why some content could not be written, and not why the disk took none
  ;; The part, by its id, that is off and without which the view's document cannot be saved, or #f. A computed signal that asks follows it.
  [part-missing (-> view-id? (or/c #f symbol?))]
  [part-of-kind (-> symbol? (or/c #f symbol?))]               ; the part that had this kind of document, when it is off
  ;; The words alone of what the view shows, or #f when it is no text; and writes them to a file, as plain text. The document stays as it is, unsaved.
  [words-in (-> view-id? (or/c #f string?))]
  [save-words! (-> view-id? path? void?)]
  [view-of-file (-> path? (or/c #f view-id?))]                ; the view whose document has this file
  ;; The view's file has another name now. The tab, the text, what is unsaved in it and Undo stay as they are.
  [file-renamed! (-> view-id? path? void?)]
  ;; Closes the view without asking, whatever is unsaved: the person has said so.
  [give-up-file! (-> view-id? void?)]
  ;; A recovery copy of the view's content as it is now, beside the one that Rally keeps, which follows what is typed. It is on the disk
  ;; when this returns, and stays until it is deleted, or another run recovers it.
  [copy-aside! (-> view-id? slot?)]))

(define files-doc "Opens and saves your files.")

;; ---- reading and writing ------------------------------------------------------------------------------

;; (open file) gives the bytes of the file, which is a grant; (save file bytes) returns when it has exactly those.
;; Saving waits for the disk, so there is no useful deadline for the whole; the part's own code has a callback's time.
(register! 'service-slot 'files
           (make-service-slot 'files
                              (flat-named-contract "the operations open and save"
                                (lambda (v)
                                  (and (hash? v) (immutable? v)
                                       (for/and ([o (in-list '((open . 1) (save . 2)))])
                                         (define f (hash-ref v (car o) #f))
                                         (and (procedure? f) (procedure-arity-includes? f (cdr o)))))))
                              #f #:deadline 60000 #:doc files-doc)
           #:doc files-doc)
(register! 'setting 'services.files
           (make-setting-spec 'services.files symbol? 'default #:doc "Which provider the service files uses."))

;; Rackmac's own folders, with the copies of unsaved work. What is there is read and written here, and so is what the kernel
;; gives to no part, such as the parts that the person writes.
(define own-folders
  (let ([folders (app-paths application-name)])
    (for/list ([folder (in-list (list (app-dirs-config folders) (app-dirs-data folders)))]) (explode-path (simple-form-path folder)))))
(define (own? path)
  (define steps (explode-path (simple-form-path path)))
  (or (for/or ([folder (in-list own-folders)])
        (and (<= (length folder) (length steps)) (equal? folder (take steps (length folder)))))
      (not (may-be-granted? path))
      (not (equal? (string->path (path->string path)) path))))   ; a grant names it in a string

;; What the service answers, in a list, or #f when it failed, which the kernel has reported. The grant ends with the call.
(define (ask-service operation path mode . more)
  (define file (make-grant (list 'file (string->immutable-string (path->string path)) mode)))
  (dynamic-wind
   void
   (lambda ()
     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a: ~a: ~a" operation path (exn-message e)) #f)])
       (list (apply call-service 'files operation file more))))
   (lambda () (revoke-grant! file))))
(define (tell! words path)
  (change-workspace! (message-change (make-message (format words (path->string (file-name-from-path path))) #:level 'warning))))

(define (read-file path)
  (define here (file->bytes path))
  (define given (and (not (own? path)) (ask-service 'open path 'read)))
  (cond [(not (and given (bytes? (first given)))) here]
        [(equal? (first given) here) here]
        [else
         (tell! "\u201C~a\u201D was changed by the part that opens files. Saving it writes it as it is shown." path)
         (first given)]))

;; The provider gets bytes that it cannot change: they are what the file is compared with.
(define (save-file! path encoded)
  (define content (bytes->immutable-bytes encoded))
  (cond
    [(own? path) (write-whole-file! path content)]
    [(and (ask-service 'save path 'read-write content) (has-content? path content)) (void)]
    [else
     (write-whole-file! path content)
     (tell! "The part that saves files did not save \u201C~a\u201D, so Rackmac did." path)]))
;; The person saved a file of a part of theirs here, so the part stays their own (docs/TRUST.md §17).
(define parts-folder (simple-form-path (build-path (app-dirs-config (app-paths application-name)) "parts")))
(define (note-own-code! path made)
  (define folder (path-only (simple-form-path path)))
  (define-values (above name _dir?) (split-path folder))
  (when (and (path? above) (equal? (path->directory-path above) (path->directory-path parts-folder)))
    (own-file-written! (build-path above name) path made)))
(define (has-content? path content)
  (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
    (and (= (file-size path) (bytes-length content)) (equal? (file->bytes path) content))))

;; What reading a file gives, before it is a document in the workspace. origin: see document-record.
(struct content (kind value origin held restriction) #:transparent)      ; held: why it is only to be read, or #f; restriction: what its author restricted, when it can be changed all the same, or #f (held.rkt)
;; By the file's name, large letters or small: cameras and Windows write IMG_1.JPG.
(define (kind-for path) (or (kind-that-names path) text-kind))
(define (named-kind? path) (and (kind-that-names path) #t))
(define (kind-that-names path)
  (define found (kinds-found-now))
  (hash-ref! found path (lambda () (let ([e (findf (lambda (e) (names? (document-kind-files (entry-value e)) path)) (registry-entries 'document-kind))]) (and e (entry-value e))))))
;; Every pattern of every kind is held against a name, and the menus ask after each key: so it is kept, for as long as the registry is the same.
(define kinds-found (cons #f #f))        ; (cons generation (path -> kind or #f))
(define (kinds-found-now)
  (define generation (registry-generation (current-registry)))
  (define kept kinds-found)
  (cond [(eqv? (car kept) generation) (cdr kept)]
        [else (define new (make-weak-hash))
              (set! kinds-found (cons generation new))
              new]))
(define (names? files path)
  (define-values (_directory file _dir?) (split-path path))
  (define name (string-foldcase (path->string file)))
  (ormap (lambda (pattern) (glob-match? (string-foldcase pattern) name)) files))
;; The newest entry that each kind had, by its name. When the part it came with is gone its files are not shown as text instead, and what is
;; open and not saved is still of that kind (#942).
(define kinds-there-were (make-hasheq))
(void (signal-observe! (registry-signal)
                       (lambda (_) (for ([e (in-list (reverse (registry-entries 'document-kind)))]) (hash-set! kinds-there-were (entry-key e) e)))))
(define (check-part-is-there path)
  (define part (and (not (kind-that-names path)) (for/first ([e (in-hash-values kinds-there-were)] #:when (names? (document-kind-files (entry-value e)) path)) (owner-id (entry-owner e)))))
  (when part
    (raise-user-error (format "The part \u201C~a\u201D, which shows such files, is off. Tools > Parts turns on one of yours, and one of Rackmac\u2019s own is back when you start it again." (part-name part)))))
(define (kind-named name)
  (entry-value (or (registry-lookup 'document-kind name) (hash-ref kinds-there-were name #f)
                   (raise-user-error (format "No part that is on knows the kind of document \u201C~a\u201D." name)))))
;; The part, by its id, that is off and without which the record cannot be written, or #f. Of a kind that is all data the kernel writes the files
;; (make-text-kind), so those are saved as before.
(define (gone-kind name) (and (not (registry-lookup 'document-kind name)) (hash-ref kinds-there-were name #f)))
(define (part-of-kind name) (let ([e (gone-kind name)]) (and e (owner-id (entry-owner e)))))
(define (part-missing-for record)
  (define e (gone-kind (document-record-kind record)))
  (and e
       (or (document-kind-keeps-file? (entry-value e)) (document-kind-methods (entry-value e)))
       (owner-id (entry-owner e))))
(define (part-missing view)
  (signal-ref (registry-signal))
  (define record (view-record (signal-ref shown-signal) view))
  (and record (part-missing-for record)))
;; For when that part cannot come back. A picture or another thing among the words is one character of its own, and so is the end of a page.
(define (words-in view)
  (define value (document-record-value (view-record (current-workspace) view)))
  (and (text? value) (regexp-replace* #rx"\f" (regexp-replace* #rx"\uFFFC" (rope->string (document-text value)) "") "\n")))
(define (save-words! view path)
  (when (view-of-file path) (raise-user-error (format "\u201C~a\u201D is open in Rackmac. Give the text another name." (path->string (file-name-from-path path)))))
  (save-file! path (string->bytes/utf-8 (words-in view))))
(define (check-its-part-is-there record)
  (define part (part-missing-for record))
  (when part
    (raise-user-error (format "The part \u201C~a\u201D, which writes such files, is off. Your changes stay in this window. Turn the part on, and then save." (part-name part)))))

;; A file can be written in a language, such as a web page, and be shown as what it says. Show as Text shows what is written, to be edited
;; (document-pane.rkt), which is the mode as-text of the view.
(define-registry-kind text-source
  #:key symbol? #:value symbol?
  #:doc "For a kind of document whose files are text: the kind that shows and edits what is written in them, such as text.")
(define (source-of kind)
  (for/first ([e (in-list (registry-entries 'text-source))] #:when (eq? (entry-key e) (document-kind-name kind))) (kind-named (entry-value e))))
(define (source-chosen? w view) (let ([v (view-of w view)]) (and v (memq 'as-text (view-state-modes v)) #t)))
(define (kind-in view path)
  (check-part-is-there path)
  (define kind (kind-for path))
  (or (and (source-chosen? (current-workspace) view) (source-of kind)) kind))
(define (source-or-page w view)
  (define record (view-record w view))
  (define path (and record (document-record-source record)))
  (define kind (and path (kind-for path)))
  (cond [(not kind) #f]
        [(source-of kind) (if (eq? (document-kind-name kind) (document-record-kind record)) 'page 'source)]
        ;; one that is known by what is in it
        [(source-of (kind-named (document-record-kind record))) 'page]
        [(and (source-chosen? w view) (pair? (could-be-in path))) 'source]
        [else #f]))

;; An ending can belong to files of quite another sort: .key is Keynote's, and that of private keys, which are text.
(define-registry-kind text-instead
  #:key symbol? #:value symbol?
  #:doc "For a kind of document whose files' ending is also that of text files: the kind that shows and edits a file with that ending when it is text, such as text.")
(define (kind-of-content kind bytes)
  (or (and (words? bytes) (for/first ([e (in-list (registry-entries 'text-instead))] #:when (eq? (entry-key e) (document-kind-name kind))) (kind-named (entry-value e)))) kind))

;; And an ending such as .json says only how a file is written. What it is, some words in it say.
(define-registry-kind kind-by-words
  #:key symbol? #:value (lambda (v) (and (pair? v) (pair? (cdr v)) (null? (cddr v)) (string? (car v)) (or (byte-regexp? (cadr v)) (byte-pregexp? (cadr v)))))
  #:doc "For a kind of document whose files have the ending of any text file: a pattern of their names and a regular expression for bytes, which finds what only they have in them. What cannot be read as that kind opens as text.")
(define (could-be-in path) (filter (lambda (e) (names? (list (car (entry-value e))) path)) (registry-entries 'kind-by-words)))
;; named: the kind by the file's name, which is text, or the one that shows what is written in such a file
(define (kind-by-its-words named path bytes)
  (for/or ([e (in-list (could-be-in path))] #:when (regexp-match? (cadr (entry-value e)) bytes))
    (define kind (kind-named (entry-key e)))
    (and (or (eq? named text-kind) (eq? named (source-of kind))) kind)))

(define (read-content view path) (content-of (kind-in view path) (read-file path) path #:as-text? (source-chosen? (current-workspace) view)))
(define (content-of named bytes path #:as-text? [as-text? #f])
  (define by-words (and (not as-text?) (kind-by-its-words named path bytes)))
  (or (and by-words
           (with-handlers ([exn:fail? (lambda (e) (tell! (string-append "\u201C~a\u201D is shown as text. " (regexp-replace* #rx"~" (exn-message e) "~~")) path) #f)]) (content-as by-words bytes path)))
      (content-as named bytes path)))
;; A file that the kind cannot give back as it was, such as a picture opened as text, is not opened: saving it would destroy it.
(define (content-as named bytes path)
  (define kind (kind-of-content named bytes))
  (define recoded
    (and (utf-8-files? kind)
         (cond [(not (bytes-utf-8-length bytes)) (and (not (says-other-encoding? bytes path)) (old-text->utf-8 bytes))]
               [(marked? bytes) (subbytes bytes 3)]
               [else #f])))
  (define-values (value its-origin) (read-document kind (or recoded bytes) path))
  (unless (or (not (eq? (document-kind-round-trip kind) 'exact)) (equal? (document->bytes kind value its-origin) (or recoded bytes)))
    (raise-user-error "Saving it from here would damage it. It is not text, or it has something in it that would be lost."))
  (define-values (held restriction) (why-held (document-kind-name kind) value (and (absolute-path? path) path)))
  (content (document-kind-name kind) value (if recoded (origin (bytes->immutable-bytes bytes) value) its-origin) held restriction))

;; ---- text that is not in UTF-8 (#434)

;; Programs on Windows also write text in Windows-1252 and in UTF-16, and UTF-8 with a mark before it (Excel's "CSV UTF-8"), by which Excel knows it again. The mark is
;; no letter of the text: what is typed at the start comes after it. The kinds whose files are UTF-8 read such a file as UTF-8, and the bytes that
;; were read are the document's origin, by which it is written in its own encoding again.
(define (utf-8-files? kind)
  (and (eq? (document-kind-round-trip kind) 'exact) (not (document-kind-keeps-file? kind)) (text? ((document-kind-empty kind)))))
;; Bytes that are not UTF-8, as UTF-8; #f when they are no text, which is when they would not come back the same, or have characters that no text has.
(define (old-text->utf-8 bytes)
  (define text (bytes->text bytes))
  (and (not (regexp-match? #px"[\u0080-\u009F]" text))
       (equal? (text->bytes text bytes) bytes)
       (let ([made (string->bytes/utf-8 text)]) (and (no-controls? made) made))))
(define (marked? bytes) (regexp-match? #rx#"^\357\273\277" bytes))
(define (no-controls? bytes) (not (regexp-match? #rx#"[\0-\b\16-\32\34-\37]" bytes)))
;; A web page that names an encoding which Rackmac cannot write shows as a page only.
(define (says-other-encoding? bytes path)
  (define said (and path (source-of (kind-for path)) (regexp-match #rx#"(?i:(?:charset|encoding) *= *[\"']?([a-z0-9_.:-]+))" bytes)))
  (and said (not (member (string-downcase (bytes->string/latin-1 (cadr said))) '("windows-1252" "cp1252" "iso-8859-1" "latin1" "us-ascii" "utf-8" "utf8" "utf-16")))))
;; made: what the kind wrote, in UTF-8. With a character that Windows-1252 does not have it stays that, with the mark that says so.
(define (in-its-encoding made from path)
  (define written (text->bytes (bytes->string/utf-8 made) (origin-bytes from)))
  (define told? (or (own? path) (marked? (origin-bytes from)) (and (file-exists? path) (bytes-utf-8-length (file->bytes path)))))   ; at an earlier Save
  (when (and (marked? written) (not told?))
    (tell! "\u201C~a\u201D has characters now that its old Windows encoding does not have, so it was saved as UTF-8." path))
  written)
(define refusals (make-hash))            ; the sentences of the kinds that refused, as Rally hands them on (document-not-kept)
(define (refusal? why) (hash-ref refusals why #f))
(define (write-record! record path)
  (check-its-part-is-there record)
  (define from (document-record-origin record))
  (define kind (kind-named (document-record-kind record)))
  (define value (document-record-value record))
  (define made
    (with-handlers ([exn:fail:user? (lambda (e) (hash-set! refusals (exn-message e) #t) (raise e))])
      (if (and from (utf-8-files? kind)) (in-its-encoding (document->bytes kind value #f) from path) (document->bytes kind value from))))
  (unless (or (own? path) (equal? path (document-record-source record))) (check-new-name record kind made path))
  (define keeps? (and (not (own? path)) (keeps-versions? path)))
  ;; What is written over, which may be another program's. Not what was opened: that may have been cleared from the versions since.
  (define before (and keeps? (file-now path (document-kind-keeps-file? kind))))
  ;; Such a file as it was before Rackmac first wrote it stays among its versions for good: for pictures by Marc's decision (#747), and for .docx documents
  ;; until saving them is tested (#900). When it cannot be kept, nothing is saved.
  (when (and before (document-kind-keeps-file? kind) (not (equal? made (car before)))) (keep-original! path (car before)))
  (save-file! path made)
  (note-own-code! path made)
  (when keeps? (saved! path before made)))
;; A file is read by its name, here and in other programs. So a document that gets another file gets one whose name says what will be in it: a .docx document
;; saved as Report or Report.pdf would be opened by nothing, and a table of a .csv file saved as Prices.xlsx is damaged to Excel. Nor is it written over
;; another document that is open.
(define (check-new-name record kind made path)
  (define name (path->string (file-name-from-path path)))
  (define other (view-of-file path))
  (define its (and other (view-record (current-workspace) other)))
  (when (and its (not (eqv? (document-record-ref its) (document-record-ref record))))
    (raise-user-error (format "\u201C~a\u201D is open in another tab. Close that one first, or give this document another name." name)))
  (define source (document-record-source record))
  (define ending (let ([its (and source (path-get-extension source))]) (if its (bytes->string/utf-8 its #\?) (extension-of kind))))
  (define ended? (path-get-extension path))
  (define fits?
    (if ended?
        (with-handlers ([exn:fail? (lambda (_) #f)]) (content-as (kind-for path) made path) #t)
        (or (string=? ending "") (memq (document-kind-name kind) '(text code)))))
  (unless fits?
    (raise-user-error (format "\u201C~a\u201D would not open again, because this document is a ~a file. Give it a name that ends in ~a.~a" name ending ending
                              (if (and ended? (regexp-match? #rx#"(?i:^[.](?:pdf|docx|xlsx)$)" ended?)) " The menus have commands that make files of other kinds, where there are any for this document." "")))))
;; What the file has, with its time; #f when there is none, or it is too large to be a version and does not have to be kept.
(define (file-now path has-to-be-kept?)
  (and (file-exists? path)
       (or has-to-be-kept? (<= (file-size path) (too-large)))
       (with-handlers ([(lambda (e) (and (exn:fail:filesystem? e) (not has-to-be-kept?))) (lambda (_) #f)])
         (cons (file->bytes path) (file-or-directory-modify-seconds path)))))
(define (bytes-to-save record)
  (check-its-part-is-there record)
  (define kind (kind-named (document-record-kind record)))
  (document->bytes kind (document-record-value record) (and (not (utf-8-files? kind)) (document-record-origin record))))
(define (content-from-bytes record bytes)
  (check-its-part-is-there record)
  (content-value (content-of (kind-named (document-record-kind record)) bytes (or (document-record-source record) (string->path "copy")))))

;; What was saved while it waited for its turn (waiting.rkt) had another number then, so that is compared by what is in it.
(define (same-content? a b)
  (define (waited? c) (and (document-record? c) (waiting-content-version? (document-record-content-version c))))
  (or (eq? a b)
      (and a b (equal? (state-of a) (state-of b)))
      (and (document-record? a) (document-record? b) (not (eq? (waited? a) (waited? b))) (= (document-record-ref a) (document-record-ref b))
           (same-value? (document-record-value a) (document-record-value b)))))
;; Which content it is, of a record or of what stands in for one: the document's number and its version.
(define (state-of c) (if (document-record? c) (list (document-record-ref c) (document-record-content-version c)) c))

;; Where the caret is in what a view is about to show: where it was, when the content has that place, or else at the start.
(define (selection-for value old)
  (define selection (and old (view-state-selection old)))
  (if (and selection (text? value) (selection-length-ok? selection (rope-length (document-text value)))) selection (selection-cursor 0)))

;; What the window says of a kind of document. A part says it of its own, so none of it is there while the part is off.
;;
;;   (register! 'kind-words 'xlsx (kind-words ".xlsx" #f "New .&xlsx File" 30))
(define-registry-kind kind-words
  #:key symbol? #:value kind-words?
  #:doc "For a kind of document: its name in the status line, what several are called in Settings, and the title of the File menu's entry for a new one.")
(define (kind-shown-as kind modes)
  (define e (registry-lookup 'kind-words kind))
  (define name (if e (kind-words-name (entry-value e)) (symbol->string kind)))
  (if (procedure? name) (name modes) name))
(define (kinds-in-settings)
  (for/list ([e (in-list (kinds-with kind-words-several))]) (cons (entry-key e) (kind-words-several (entry-value e)))))
(define (kinds-to-make)
  (for/list ([e (in-list (kinds-with kind-words-new))]) (cons (entry-key e) (kind-words-new (entry-value e)))))
(define (kinds-with what)
  (sort (filter (lambda (e) (what (entry-value e))) (registry-entries 'kind-words)) < #:key (lambda (e) (kind-words-order (entry-value e)))))
(void (register! 'kind-words 'text (kind-words "Plain Text" #f #f 0)))

;; Of a kind of text whose first lines are not for typing in, such as the front matter of a note: where the caret begins.
;;
;;   (register! 'text-start 'markdown (lambda (value) place) #:scope (in-kind 'markdown))
(define-registry-kind text-start
  #:key symbol? #:value (-> any/c exact-nonnegative-integer?)
  #:doc "Where the caret is in a document that has just been opened, when that is not at its start.")
(define (caret-to-start! view value)
  (define w (current-workspace))
  (define its (and (text? value) (equal? (view-state-selection (view-of w view)) (selection-cursor 0)) (resolve-every 'text-start (scope-chain w (current-registry) view))))
  (when (pair? its)
    (define place (with-handlers ([exn:fail? (lambda (_) 0)]) ((entry-value (first its)) value)))
    (when (<= 1 place (rope-length (document-text value))) (update-view! view #:selection (selection-cursor place)))))

;; Puts the content in the view as a document of its own, with nothing to undo, in place of the one there.
(define (show-content! view c)
  (define w (current-workspace))
  (define old (view-record w view))
  (define number (call-service 'documents 'open (content-kind c) (content-value c)))
  (when (or (new-to-read?) (content-held c)) (only-to-read! number (and (not (new-to-read?)) (content-held c))))
  (tell-restriction! number (and (not (new-to-read?)) (content-restriction c)))
  (apply change-workspace!
         (open-change number (and old (document-record-source old)) #:origin (content-origin c))
         (view-change view (make-view-state number #:selection (selection-for (content-value c) (view-of w view))
                                            #:modes (let ([v (view-of w view)]) (if v (view-state-modes v) '()))))
         (if old (list (close-change (document-record-ref old))) '()))
  (caret-to-start! view (content-value c))
  (when old (call-service 'documents 'close (document-record-ref old))))

;; ---- the tabs ---------------------------------------------------------------------------------------

;; Brings the view's tab to the front, or gives it one, and the focus with it.
(define (show-view! view)
  (define layout (shown-layout (current-workspace)))
  (define was (tab-place))             ; of one that is opened again. Its tabs may be gone since, or fewer
  (define there (and was (dock-node-at layout (car was))))
  (change-workspace!
   (layout-change
    (cond [(and (dock-tabs? there) (not (memv view (dock-panes layout))))
           (dock-insert layout view (car was) #:index (min (cdr was) (length (dock-tabs-panes there))))]
          [(not (memv view (dock-panes layout))) (dock-insert layout view (or (dock-first-group layout 'center) '(center)))]
          [(dock-selected? layout view) layout]
          [else (dock-apply layout (dock-select-edit view))]))
   (focus-change view)))

;; Takes away a view whose document is over.
(define (remove-view! view)
  (define w (current-workspace))
  (define layout (dock-apply (shown-layout w) (dock-close-edit view)))
  (define next
    (if (eqv? (workspace-focus w) view)
        (findf (lambda (v) (and (view-of w v) (dock-selected? layout v))) (dock-panes layout))
        (workspace-focus w)))
  (define number (document-record-ref (view-record w view)))
  (remember-closed! w view)
  (hash-remove! copy-names view)
  (change-workspace! (layout-change layout) (close-change number) (focus-change next))
  (no-longer-only-to-read! number)
  (tell-restriction! number #f)
  (call-service 'documents 'close number))

;; path: the file. state: the view's, with its caret and scroll. tab: (cons path index) in the layout, or #f.
(struct closed (path state tab))
(define closed-tabs '())             ; the newest first; only the window's thread changes it
(define most-closed 25)
(define tab-place (make-parameter #f))
(define (closed-any?) (pair? closed-tabs))
(define (remember-closed! w view)
  (define path (document-record-source (view-record w view)))
  (define layout (shown-layout w))
  (define group (dock-find layout view))
  (when path
    (define others (filter (lambda (c) (not (equal? (closed-path c) path))) closed-tabs))
    (define tab (and group (cons group (index-of (dock-tabs-panes (dock-node-at layout group)) view))))
    (set! closed-tabs (cons (closed path (view-of w view) tab) (take others (min (sub1 most-closed) (length others)))))))
(define (reopen-closed!)
  (cond
    [(null? closed-tabs) #f]
    [else
     (define c (first closed-tabs))
     (set! closed-tabs (rest closed-tabs))
     (define path (closed-path c))
     (cond
       [(or (not (file-exists? path)) (view-of-file path)) (reopen-closed!)]
       [else
        (define view (parameterize ([tab-place (closed-tab c)]) (open-file! path)))
        (when view
          (define value (document-record-value (view-record (current-workspace) view)))
          (update-view! view #:selection (selection-for value (closed-state c)) #:scroll (view-state-scroll (closed-state c))))
        view])]))

;; ---- the documents ----------------------------------------------------------------------------------

;; The kind of the document that is being made: the set's New does not say one.
(define new-kind (make-parameter text-kind))
;; The name and the content of one that is a copy of something, instead of an empty one.
(define new-copy (make-parameter #f))
(define new-to-read? (make-parameter #f))
(define (make-file view)
  (define kind (new-kind))
  (document (computed (lambda () (view-record (signal-ref shown-signal) view)) #:equal? eq?)      ; the copy of unsaved work has what waits too
            #:read (lambda (path) (read-content view path))
            #:write write-record! #:same? same-content?
            #:ready? (lambda () (ready-to-save! view) #t)
            #:new (lambda () (cond [(new-copy) => cdr] [else (content (document-kind-name kind) ((document-kind-empty kind)) #f #f #f)]))
            #:show! (lambda (c) (show-content! view c))
            #:add-ending? (lambda (typed) (not (and (eq? (document-record-kind (view-record (current-workspace) view)) 'text) (whole-name? typed))))
            #:file-name (cond [(new-copy) => car] [else (string-append "Untitled" (extension-of kind))]) #:recovery application-name))
;; What is saved is what the window has: a command on another thread may just have changed it, and what parts change right before belongs to it too.
(define (ready-to-save! view)
  (finish-typing! view)
  (show-latest!)
  (define record (view-record (current-workspace) view))
  (when (and record (utf-8-files? (kind-named (document-record-kind record))) (not (read-only-document? record)))
    (change-before-saving! view)
    (show-latest!)))
;; A name that a plain text has without an ending: Makefile, .gitignore, LICENSE and others in capitals. Any other gets the document's, so "Report" becomes Report.txt.
(define (whole-name? typed)
  (or (regexp-match? #px"^([.].+|[A-Z][A-Z_-]+)$" typed)
      (and (member (string-downcase typed) '("makefile" "gnumakefile" "dockerfile" "containerfile" "jenkinsfile" "vagrantfile" "gemfile" "rakefile" "procfile" "brewfile" "justfile" "pipfile")) #t)))
;; What a new document's name ends in: the first of the kind's patterns that is one ending, as *.md is.
(define (extension-of kind)
  (or (for/first ([pattern (in-list (document-kind-files kind))] #:when (regexp-match? #rx"^[*][.][^*?]+$" pattern)) (substring pattern 1)) ""))

(define files
  (document-set make-file #:front (signal-map active-view workspace-signal) #:show! show-view! #:remove! remove-view!))

(define (new-file! [kind 'text])
  (parameterize ([new-kind (kind-named kind)]) (document-set-new! files)))
(define (open-file! path) (document-set-open! files path))
(define (read-again! view)
  (define d (document-set-ref files view))
  (and (document-open! d (signal-peek (document-path d))) #t))

(define (close-file! view)
  (when (ready-to-close? view)
    (show-latest!)
    (document-set-close! files view)))

(define copy-names (make-hasheqv))      ; view -> the name of what it is a copy of
(define (open-copy! name bytes #:to-read? [to-read? #f])
  (with-handlers ([exn:fail? (lambda (e)
                               (change-workspace! (message-change (make-message (format "\u201C~a\u201D was not opened. ~a" name (exn-message e)) #:level 'warning)))
                               #f)])
    (check-part-is-there name)
    (define kind (or (kind-that-names name) (and (words? bytes) text-kind)
                     (raise-user-error "Rackmac cannot show this kind of file. Save it, and open it in the program that it is for.")))
    (define its (content-of kind bytes (string->path name)))
    (define view (parameterize ([new-kind kind] [new-copy (cons name its)] [new-to-read? to-read?]) (document-set-new! files)))
    (hash-set! copy-names view name)
    (signal-set! copies-named (add1 (signal-peek copies-named)))
    view))
(define (words? bytes) (if (bytes-utf-8-length bytes) (no-controls? bytes) (and (old-text->utf-8 bytes) #t)))
;; Rally calls every document without a file Untitled.
(define copies-named (signal 0))
(define (file-title view)
  (define d (document-set-ref files view))
  (define title (document-set-tab-title files view))
  (if d
      (computed (lambda ()
                  (signal-ref copies-named)
                  (define name (hash-ref copy-names view #f))
                  (define its (signal-ref title))
                  (if (and name (not (signal-ref (document-path d)))) (string-append name (if (signal-ref (document-unsaved d)) " \u2022" "")) its)))
      title))
;; For who hears it: a name that changes is said, and that a text has unsaved changes is no news to who types it.
(define (file-name view) (signal-map (lambda (title) (regexp-replace #rx" \u2022$" title "")) (file-title view)))
(define (file-unsaved view) (let ([d (document-set-ref files view)]) (if d (signal-map (lambda (its) (and its #t)) (document-unsaved d)) (signal #f))))
(define-presentation-type file-content
  #:contract bytes? #:noun "content of a file" #:parent #f #:examples (list #"a") #:doc "The bytes of a file.")
;; For a part that has a file inside another one. The kind of file decides what shows it, and one that Rackmac has nothing for is not opened by anything else.
;; Save is a command, so a part can wrap it (#1049). The write itself stays Rally's document save, which asks the files service.
(define-command (save)
  #:title "&Save" #:help "Saves the document in front." #:repeatable? #f
  #:applies (lambda (ctx) (and (context-view ctx) #t))
  (define view (context-view ctx))
  (define d (and view (document-set-ref files view)))
  (unless d (raise-user-error "There is no document to save."))
  ;; Rally's save sets the document's signals, which only the interface thread may do.
  (ask-window! (lambda () (document-save! d))))

(define-command (open-copy [name string-type] [content file-content-type] [to-read? boolean-type #:optional] [words string-type #:optional])
  #:title "Open a Copy" #:help "Shows a file that is inside another one." #:repeatable? #f
  (define its-name (or (good-name name) (raise-user-error "This file has no name that can be used.")))
  ;; what is to be said of the copy stands in the status line and in the Activity Log, with the name of the part when it is not one of Rackmac's own
  (define by (context-caller ctx))
  (define said (if (or (memq by '(person kernel)) (memq by (map entry-key (registry-entries 'shipped-part)))) words (format "The part \u201C~a\u201D says: ~a" by words)))
  (define (open!)
    (when (and (open-copy! its-name content #:to-read? (and to-read? #t)) (string? words))
      (change-workspace! (message-change (make-message said)))))
  (call-soon (lambda ()
               (define kind (kind-that-names its-name))
               ;; a program that somebody sent is worth a question, though it is only shown here
               (define code? (and kind (eq? (document-kind-name kind) 'code)))
               (if (or (and kind (not code?)) (not (words? content)))
                   (open!)
                   (ask-choice #f (format (if code? "\u201C~a\u201D is a program, or data for one. Open it as text?" "Rackmac does not know this kind of file. Open \u201C~a\u201D as text?") its-name) '("Open as Text" "Cancel")
                               (lambda (answer) (when (eqv? answer 0) (open!))) #:detail "It is only shown. Nothing in it runs." #:default 1)))))

;; Found by the file itself where there is one, since a path can be spelled in several ways.
(define (view-of-file path)
  (define identity (and (file-exists? path) (file-or-directory-identity path)))
  (for/first ([view (in-list (signal-peek (document-set-ids files)))]
              #:when (let ([its (signal-peek (document-path (document-set-ref files view)))])
                       (and its (or (equal? its path) (and identity (file-exists? its) (= identity (file-or-directory-identity its)))))))
    view))

(define (file-renamed! view path)
  (document-moved! (document-set-ref files view) path)
  (tell-workspace! (signal-peek standings)))
;; Closes one whose file is gone, or that the person has given up: nothing is asked.
(define (give-up-file! view)
  (document-set-close! files view #:ask? #f))
;; A copy of unsaved work goes in the view its file has, unless there is unsaved work there too.
(define (recover-file! recovery)
  (define path (recovery-path recovery))
  (define view (and path (view-of-file path)))
  (define d (and view (document-set-ref files view)))
  (cond [(or (not d) (signal-peek (document-unsaved d))) (document-set-recover! files recovery)]
        [(document-recover! d recovery) (show-view! view) view]
        [else #f]))

(define (copy-aside! view)
  (define record (view-record (current-workspace) view))
  (define d (document-set-ref files view))
  (define path (signal-peek (document-path d)))
  (define extension (or (and path (path-get-extension path)) (string->bytes/utf-8 (extension-of (kind-named (document-record-kind record))))))
  (define aside (take-slot application-name))
  (with-handlers ([exn:fail? (lambda (e) (slot-delete! aside) (raise e))])
    (slot-write! aside #:extension extension #:path path #:stamp (signal-peek (document-stamp d)) (lambda (at) (write-record! record at))))
  aside)

;; ---- what the workspace knows of them ------------------------------------------------------------------

;; Of each open document: its view, its file, and whether there is something to save.
(define standings
  (computed (lambda ()
              (for*/list ([view (in-list (signal-ref (document-set-ids files)))]
                          [d (in-value (document-set-ref files view))] #:when d)
                (list view (signal-ref (document-path d)) (signal-ref (document-unsaved d)))))
            #:equal? equal?))
;; The workspace's records say the same, for commands to read. Recovered work is a record nobody has edited, so it has to be
;; said that no disk has it.
(define (tell-workspace! now)
  (define renamed
    (for*/list ([standing (in-list now)]
                [record (in-value (view-record (signal-peek shown-signal) (first standing)))] #:when (and record (not (equal? (second standing) (document-record-source record)))))
      (first standing)))
  (define changes
    (append*
     (for*/list ([standing (in-list now)]
                 [record (in-value (view-record (signal-peek shown-signal) (first standing)))] #:when record)
       (define-values (ref path unsaved?) (values (document-record-ref record) (second standing) (third standing)))
       (append (if (equal? path (document-record-source record)) '() (list (source-change ref path)))
               (if (eq? unsaved? (document-modified? record))
                   '()
                   (list (saved-change ref (and (not unsaved?) (document-record-content-version record)))))))))
  (unless (null? changes) (apply change-workspace! changes))
  (for-each follow-name! renamed))
;; A text that was given a file with another ending is what that ending says, as it would be if the file was opened: a new text that is saved as tidy.py is a program.
;; It stays the same document, with its Undo. Only between kinds whose files are plainly the text that is shown: a page is not what is written in its file.
(define (follow-name! view)
  (define record (view-record (signal-peek shown-signal) view))
  (define path (and record (document-record-source record)))
  (define now (and path (kind-named (document-record-kind record))))
  (define (plain? kind) (and kind (utf-8-files? kind) (not (source-of kind))))
  (define said (and path (plain? now) (with-handlers ([exn:fail? (lambda (_) #f)]) (kind-in view path))))
  (when (and (plain? said) (not (eq? (document-kind-name said) (document-kind-name now))))
    (define as-opened (with-handlers ([exn:fail? (lambda (_) #f)]) (content-of said (rope->bytes (document-text (document-record-value record))) path)))
    (define kind (and as-opened (content-kind as-opened)))
    (when (and kind (not (eq? kind (document-kind-name now))) (plain? (kind-named kind)) (same-value? (content-value as-opened) (document-record-value record)))
      (call-service 'documents 'change-kind (document-record-ref record) kind)
      (change-workspace! (kind-change (document-record-ref record) kind)))))
(void (signal-observe! standings tell-workspace!))
