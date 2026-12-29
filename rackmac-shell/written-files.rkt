#lang racket/base
;; Files that a part makes of a document, all at once, in a folder that the person chooses: such as the code of an Org file, each block in the file that it names. The names come from the
;; document, which can be anybody's, so nothing is written outside that folder, and the person is asked before a file that Rackmac did not write itself is replaced, or one that is hidden
;; or that can be started as a program is made. Either all are written or none.
(require racket/contract/base racket/file racket/list racket/match racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon choose-file)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/files.rkt" below? may-be-granted? real-place write-whole-file!)
         "application.rkt" "entries.rkt" "file-names.rkt" (only-in "files.rkt" view-of-file) "workspace.rkt")
(provide write-files (contract-out [struct file-to-make ([name string?] [text string?] [program? boolean?])]))

;; name: as the document says it, from the folder on; one that starts with ~/ or / must be in that folder too. program?: whether it can be started.
(struct file-to-make (name text program?) #:transparent)

(define (tell! words #:level [level 'warning]) (change-workspace! (message-change (make-message words #:level level))))
(define last-folders (make-hash))      ; the document's file -> the folder that was chosen for it last

;; said: what is not in the files, such as "the values of :var", or "".
(define-command (write-files [files value-type] [said string-type])
  #:title "Write Files in a Folder" #:help "Asks for a folder and writes the files that were made in it." #:repeatable? #f
  (let ([source (document-record-source (context-record ctx))] [files (map (lambda (f) (file-to-make (string->immutable-string (file-to-make-name f)) (string->immutable-string (file-to-make-text f)) (file-to-make-program? f))) files)])
    (call-soon
     (lambda ()
       (choose-file #f 'folder #:title "Write the Files In" #:directory (or (hash-ref last-folders source #f) (and (path? source) (path-only source)))
         (lambda (paths)
           (when (pair? paths)
             (define folder (simple-form-path (car paths)))
             (hash-set! last-folders source folder)
             (with-handlers ([exn:fail? (lambda (e) (tell! (format "Nothing was written. ~a" (exn-message e))))]) (write-in! folder files said)))))))
    (void)))

;; path: where it goes, with no link in it. as: from the folder on. how: 'new, 'same, 'ours, for one that is as Rackmac wrote it, or 'other.
(struct planned (path as text program? how))

(define (write-in! folder files said)
  (define top (real-place folder))
  (define plans (for/list ([f (in-list files)]) (planned-in top f)))
  (define twice (check-duplicates plans #:key planned-path))
  (define to-write (filter (lambda (p) (not (eq? (planned-how p) 'same))) plans))
  (define replaced (filter (lambda (p) (eq? (planned-how p) 'other)) to-write))
  (define (new-and what?) (filter (lambda (p) (and (not (eq? (planned-how p) 'ours)) (what? p))) to-write))
  (define-values (hidden programs) (values (new-and (lambda (p) (hidden? (planned-as p)))) (new-and planned-program?)))
  (define (go!)
    (with-handlers ([exn:fail? (lambda (e) (tell! (format "Not all files were written. ~a" (exn-message e))))])
      (for ([p (in-list to-write)]) (write-one! p))
      (tell! #:level 'info (string-append (cond [(null? to-write) (if (null? (cdr plans)) (format "~a is as it was" (named plans)) "All files are as they were")]
                                                [else (format "~a ~a written in \u201C~a\u201D" (named to-write) (if (null? (cdr to-write)) "is" "are") (last-of folder))])
                                          (if (string=? said "") "." (format ", without ~a." said))))))
  (cond
    [(null? plans) (tell! "There is nothing to write.")]
    [twice (tell! (format "Nothing was written: two names lead to \u201C~a\u201D." (planned-as twice)))]
    [(and (null? replaced) (null? hidden) (null? programs)) (go!)]
    [else
     (ask-choice #f (if (null? replaced) (if (null? (cdr to-write)) "Write this file?" (format "Write these ~a files?" (length to-write)))
                        (if (null? (cdr replaced)) (format "Replace \u201C~a\u201D?" (planned-as (car replaced))) (format "Replace ~a files?" (length replaced))))
                 (list (if (null? replaced) "Write" "Replace") "Cancel")
                 (lambda (answer) (when (eqv? answer 0) (go!)))
                 #:default 1
                 #:detail (string-append "In " (path->string folder) ".\n\n"
                                         (listed "Rackmac did not write these, or they were changed since, and what is in them now is lost:" replaced)
                                         (listed "These are hidden, and may be settings that other programs go by:" hidden)
                                         (listed "These can be started as programs:" programs)
                                         (listed "All files that are written:" to-write)))]))
(define (listed words plans)
  (define most 12)
  (cond [(null? plans) ""]
        [else (string-append words "\n" (string-join (map planned-as (take plans (min most (length plans)))) "\n") (if (> (length plans) most) (format "\n\u2026 and ~a more" (- (length plans) most)) "") "\n\n")]))
(define (named plans)
  (define names (map (lambda (p) (format "\u201C~a\u201D" (planned-as p))) plans))
  (cond [(null? (cdr names)) (car names)] [(<= (length names) 4) (format "~a and ~a" (string-join (drop-right names 1) ", ") (last names))] [else (format "~a files" (length names))]))
(define (last-of folder) (let ([name (file-name-from-path folder)]) (if name (path->string name) (path->string folder))))
(define (hidden? as) (ormap (lambda (step) (string-prefix? step ".")) (string-split as "/")))

(define (planned-in top f)
  (define name (file-to-make-name f))
  (define (no why) (raise-user-error (format "\u201C~a\u201D ~a" name why)))
  (define at-home (regexp-match #px"^~/+(.*)$" name))
  (define steps (filter (lambda (s) (not (member s '("" ".")))) (string-split (if at-home (cadr at-home) name) "/")))
  (for ([s (in-list steps)] #:unless (string=? s ".."))
    (define why (problem-with-name (if (string-prefix? s ".") (string-append "x" s) s)))
    (when (and why (not (and (eq? (system-type) 'windows) (regexp-match? #px"^[A-Za-z]:$" s)))) (raise-user-error (if (string-prefix? s ".") (format "\u201C~a\u201D cannot be the name of a file." s) why))))
  (when (null? steps) (no "names no file."))
  (define written (cond [at-home (apply build-path (find-system-path 'home-dir) (map as-step steps))] [(absolute-path? name) (string->path name)] [else (apply build-path top (map as-step steps))]))
  (define path (real-place (simplify-path (path->complete-path written top) #f)))
  (unless (and (below? path top) (not (equal? path top))) (no "is outside the folder that you chose. Choose one that has all of the files in it."))
  (when (directory-exists? path) (no "is a folder."))
  (unless (may-be-granted? path) (no "cannot be written there."))
  (when (view-of-file path) (no "is open in Rackmac. Close it first."))
  (define bytes (string->bytes/utf-8 (file-to-make-text f)))
  (define now (and (file-exists? path) (file->bytes path)))
  (define fit? (or (not (file-to-make-program? f)) (eq? (system-type) 'windows) (and now (memq 'execute (file-or-directory-permissions path)) #t)))
  (planned path (string-join (map path->string (explode-path (find-relative-path top path))) "/") bytes (file-to-make-program? f)
           (cond [(not now) 'new] [(and (equal? now bytes) fit?) 'same] [(equal? (hash-ref written-before (path->string path) #f) (sum-of now)) 'ours] [else 'other])))
(define (as-step s) (if (string=? s "..") 'up s))

(define (write-one! p)
  (define path (planned-path p))
  (make-parent-directory* path)
  (write-whole-file! path (planned-text p))
  (when (and (planned-program? p) (not (eq? (system-type) 'windows)))
    (define now (file-or-directory-permissions path 'bits))
    (file-or-directory-permissions path (bitwise-ior now (arithmetic-shift (bitwise-and now #o444) -2))))
  (note-written! (path->string path) (sum-of (planned-text p))))

;; ---- what Rackmac wrote ----------------------------------------------------------------------------------

;; path -> a sum of what was written there last, on this computer. What cannot be read counts as nothing, so that the person is asked.
(define record-file (build-path (data-folder) "files-written.rktd"))
(define (sum-of bytes) (bytes->hex (sha256-bytes bytes)))
(define (bytes->hex bs) (string-append* (for/list ([b (in-bytes bs)]) (string-append (if (< b 16) "0" "") (number->string b 16)))))
(define written-before
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a was not read: ~a" record-file (exn-message e)) (hash))])
    (if (file-exists? record-file)
        (match (call-with-input-file record-file read) [(list 'rackmac-files-written 1 (list (? string? paths) (? string? sums)) ...) (for/hash ([p (in-list paths)] [s (in-list sums)]) (values p s))])
        (hash))))
(define (note-written! path sum)
  (set! written-before (hash-set written-before path sum))
  (define out (open-output-bytes))
  (write (list* 'rackmac-files-written 1 (for/list ([(p s) (in-hash written-before)]) (list p s))) out)
  (make-parent-directory* record-file)
  (write-whole-file! record-file (get-output-bytes out)))
