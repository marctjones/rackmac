#lang racket/base
;; Change This Definition (rackmac #1060): one definition of a part of Rackmac's own, changed in a file of the person's. The rest of the part stays Rackmac's, so what an update
;; brings to it is there too. The kernel's loader puts the two together (docs/KERNEL.md §9.6).
;;
;; The changes of a part are a folder in the person's parts folder: part.rktd names each definition with the hash of Rackmac's, and a file with the name of Rackmac's own has the new ones.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" call-soon document-save! document-set-ref) (only-in "../rally/rally/editor.rkt" rope->string sel-range-from selection-main selection-single)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text document?)
         "approvals.rkt" "entries.rkt" "files.rkt" "menus.rkt" "part-name.rkt" "parts.rkt" "start.rkt" "window.rkt" "workspace.rkt")
(provide change-this-definition use-the-original
         (contract-out
          ;; Puts the definition into the person's file, or finds it there; gives that file. id: of a shipped part. file: the name of a module of it.
          [change-definition! (-> symbol? string? symbol? path?)]
          ;; Takes it out again. Gives whether others are left.
          [drop-change! (-> path? string? symbol? boolean?)]))

(define (tell! words [level 'info]) (change-workspace! (message-change (make-message words #:level level))))

;; ---- the files -----------------------------------------------------------------------------------------

(define (original-file id file) (build-path shipped-folder (symbol->string id) file))
(define (defined-in path name) (findf (lambda (d) (eq? name (module-definition-name d))) (module-definitions (file->bytes path))))

(define (manifest-of folder) (file->value (build-path folder "part.rktd")))
(define (changes-in folder)
  (define all (assq 'changes (cddr (manifest-of folder))))
  (and all (cdr all)))
(define (write-changes! folder id changes)
  (write-to-file `(part 1 (id ,id) (changes ,@changes)) (build-path folder "part.rktd") #:exists 'truncate/replace))
(define (change-of? file name) (lambda (c) (and (equal? file (first c)) (eq? name (second c)))))

(define first-line "#lang rackmac/part\n;; Your definitions, in place of those of Rackmac's own with the same names. What else you write here is added to the file.\n")

(define (change-definition! id file name)
  (define folder (or (changes-folder id) (free-folder (format "changed-~a" id))))
  (define original (or (defined-in (original-file id file) name) (raise-arguments-error 'change-definition! "it is not defined there" "name" name "file" file)))
  (define mine (build-path folder file))
  (define entry (list file name (module-definition-hash original)))
  (define before (if (file-exists? (build-path folder "part.rktd")) (changes-in folder) '()))
  (define there (findf (change-of? file name) before))
  (make-directory* folder)
  (define (add! . pieces)
    (define now (if (file-exists? mine) (file->bytes mine) (string->bytes/utf-8 first-line)))
    (call-with-output-file mine #:exists 'truncate/replace (lambda (out) (for ([b (in-list (cons now pieces))]) (write-bytes b out)))))
  (cond
    [(not there) (add! #"\n" (module-definition-text original) #"\n")]
    ;; an update brought another: both are there to compare, and the person's counts from now on
    [(not (equal? there entry))
     (add! (string->bytes/utf-8 (format "\n;; Rackmac's own ~a, as it is since an update:\n" name))
           (regexp-replace* #rx#"(?m:^)" (module-definition-text original) #";; ") #"\n")]
    [else (void)])
  (unless (equal? there entry) (write-changes! folder id (append (remove there before) (list entry))))
  mine)

(define (drop-change! folder file name)
  (define mine (build-path folder file))
  (define its (defined-in mine name))
  (when its
    (define content (file->bytes mine))
    (define rest (regexp-replace #rx#"^\r?\n" (subbytes content (module-definition-to its)) #""))
    (call-with-output-file mine #:exists 'truncate/replace (lambda (out) (write-bytes (subbytes content 0 (module-definition-from its)) out) (write-bytes rest out))))
  (define left (filter (lambda (c) (not ((change-of? file name) c))) (changes-in folder)))
  (write-changes! folder (second (assq 'id (cddr (manifest-of folder)))) left)
  (pair? left))

;; The person's folder with changes of that part, or #f.
(define (changes-folder id)
  (for/first ([folder (in-list (parts-in (parts-folder)))]
              #:when (directory-exists? folder)
              #:when (with-handlers ([exn:fail? (lambda (_) #f)]) (and (changes-in folder) (eq? id (second (assq 'id (cddr (manifest-of folder))))))))
    folder))
(define (whole-copy id) (findf (lambda (p) (and (eq? id (own-part-id p)) (not (changes-folder id)))) (own-parts)))

;; ---- what is in front ----------------------------------------------------------------------------------

;; The part of Rackmac's own that the file is in, and the file's name there; or #f and #f.
(define (its-original path)
  (define steps (explode-path (find-relative-path (simple-form-path shipped-folder) (simple-form-path path))))
  (if (and (= 2 (length steps)) (andmap path-for-some-system? steps) (path-has-extension? (second steps) #".rkt") (memq (string->symbol (path->string (first steps))) (shipped-parts)))
      (values (string->symbol (path->string (first steps))) (path->string (second steps)))
      (values #f #f)))
(define (source-of ctx) (let ([record (context-record ctx)]) (and record (document? (document-record-value record)) (document-record-source record))))

;; The name of the definition with the caret in it, in the text as it is on the screen, or #f.
(define (name-at-caret ctx)
  (define text (rope->string (document-text (document-record-value (context-record ctx)))))
  (define caret (sel-range-from (selection-main (view-state-selection (hash-ref (workspace-views (context-workspace ctx)) (context-view ctx))))))
  (define at (bytes-length (string->bytes/utf-8 (substring text 0 (min caret (string-length text))))))
  (define d (with-handlers ([exn:fail? (lambda (_) #f)])
              (findf (lambda (d) (<= (module-definition-from d) at (module-definition-to d))) (module-definitions (string->bytes/utf-8 text)))))
  (and d (module-definition-name d)))

(define (show-definition! path name)
  (define view (open-file! path))
  (define record (and view (view-record (current-workspace) view)))
  (define its (and record (defined-in path name)))
  (when its
    (define at (string-length (bytes->string/utf-8 (subbytes (file->bytes path) 0 (module-definition-from its)))))
    (when (<= at (string-length (rope->string (document-text (document-record-value record))))) (update-view! view #:selection (selection-single at at)))))

;; ---- the commands --------------------------------------------------------------------------------------

(define-command (change-this-definition)
  #:title "Change This &Definition" #:help "Makes a change of your own to the definition with the caret, in a part of Rackmac's. The rest of the part stays as it is." #:repeatable? #f
  #:applies (lambda (ctx) (let ([path (source-of ctx)]) (and path (not (safe-mode?)) (let-values ([(id _file) (its-original path)]) id) #t)))
  (let-values ([(id file) (its-original (source-of ctx))] [(name) (name-at-caret ctx)])
    (call-soon
     (lambda ()
       (define copy (whole-copy id))
       (cond
         [(not name) (tell! "Put the caret into a definition first." 'warning)]
         [copy (tell! (format "You have a copy of the whole part \u201C~a\u201D. Change the definition there, in ~a." (part-name id) (path->string (build-path (own-part-path copy) file))) 'warning)]
         [else
          (show-definition! (change-definition! id file name) name)
          (tell! (format "Change \u201C~a\u201D here, then choose Tools > Load This Part to use it in place of Rackmac\u2019s own." name))])))))

(define (its-changes ctx)
  (define path (source-of ctx))
  (define folder (and path (part-of-file path)))
  (and folder (with-handlers ([exn:fail? (lambda (_) #f)]) (changes-in folder)) folder))
(define-command (use-the-original)
  #:title "Use Rackmac\u2019s &Own Definition" #:help "Takes your change of the definition with the caret away, so that Rackmac's own is used again." #:repeatable? #f
  #:applies (lambda (ctx) (and (its-changes ctx) #t))
  (let ([folder (its-changes ctx)] [name (name-at-caret ctx)] [file (path->string (file-name-from-path (source-of ctx)))] [view (context-view ctx)])
    (call-soon
     (lambda ()
       (cond
         [(not (findf (change-of? file name) (changes-in folder))) (tell! "Put the caret into a definition that is in place of one of Rackmac\u2019s own." 'warning)]
         [else
          (define d (document-set-ref files view))
          (when d
            (document-save! d
              (lambda ()
                (define id (second (assq 'id (cddr (manifest-of folder)))))
                (cond [(drop-change! folder file name) (load-with-approval! folder #:owner (open-shell!) #:on-allowed void)]
                      [else (void (turn-off-part! id))])
                (tell! (format "Rackmac\u2019s own \u201C~a\u201D is used again." name)))))])))))

(void (register! 'menu-item 'change-this-definition (menu-item 'change-this-definition 'tools 20 16))
      (register! 'menu-item 'use-the-original (menu-item 'use-the-original 'tools 20 17)))
