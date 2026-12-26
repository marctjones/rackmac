#lang racket/base
;; What people do with the earlier versions of their files (rackmac #847): the service `versions`, by which a part lists the versions of an open document and
;; reads them, the commands that delete them or turn them off, and the lines in Settings. A part is given a document's number and never a path, and what
;; deletes or turns off is the person's alone, with a question.
(require racket/contract/base racket/list racket/path
         (only-in "../rally/rally/main.rkt" ask-choice call-soon choose-file signal-peek)
         "../rackmac-kernel/main.rkt" "entries.rkt" "files.rkt" "folders.rkt" "menus.rkt" "note-changes.rkt" "old-originals.rkt" "settings.rkt" "version-store.rkt" "versions.rkt" "workspace.rkt")
(provide clear-versions clear-versions-in-folder stop-keeping-versions keep-versions-again)

;; ---- the service ------------------------------------------------------------------------------------------

;; list: of the document of this number, the newest first. file: the bytes of one, or #f when it is gone. document: the same as a value of the document's kind.
;; file-name: that of the document's file, without its folder.
;; now: the file that the document would be if it were saved. name: gives one a name, or none.
(define number/c exact-positive-integer?)
(define slot-doc "The earlier versions of an open document, by its number.")
(define (record-of number) (or (workspace-document (current-workspace) number) (raise-user-error "This document is not open any more.")))
(define (file-behind number) (document-record-source (record-of number)))
(define (file-of number id)
  (define path (file-behind number))
  (or (and path (version-bytes kept-versions path id)) (raise-user-error "This version is not there any more.")))
(define operations
  (hasheq 'list (lambda (number)
                  (define path (let ([r (workspace-document (current-workspace) number)]) (and r (document-record-source r))))
                  (for/list ([v (in-list (if path (versions-of kept-versions path) '()))])
                    (kept-version (version-id v) (version-time v) (version-size v) (and (version-name v) (string->immutable-string (version-name v))) (version-original? v))))
          'file-name (lambda (number)
                       (define path (file-behind number))
                       (string->immutable-string (if path (name-of path) (raise-user-error "This document is in no file."))))
          'file (lambda (number id) (bytes->immutable-bytes (file-of number id)))
          'document (lambda (number id) (content-from-bytes (record-of number) (file-of number id)))
          'now (lambda (number) (bytes->immutable-bytes (bytes-to-save (record-of number))))
          'name (lambda (number id name)
                  (define path (file-behind number))
                  (unless (and path (name-version! kept-versions path id name)) (raise-user-error "This version is not there any more."))
                  (versions-changed! path))))
(void
 (register! 'service-slot 'versions
            (make-service-slot 'versions
                               (hash/dc [operation (or/c 'list 'file-name 'file 'document 'now 'name)]
                                        [_ (operation)
                                           (case operation
                                             [(list) (-> number/c (listof kept-version?))]
                                             [(file-name) (-> number/c string?)]
                                             [(file) (-> number/c number/c bytes?)]
                                             [(document) (-> number/c number/c any/c)]
                                             [(now) (-> number/c bytes?)]
                                             [else (-> number/c number/c (or/c #f string?) any)])]
                                        #:immutable #t #:kind 'impersonator)
                               operations #:deadline 10000 #:doc slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.versions
            (make-setting-spec 'services.versions symbol? 'default #:doc "Which provider the service versions uses.")))

;; What shows a document's versions is asked again when its workspace is another one.
(define stamp 0)
(on-versions-changed!
 (lambda (path)
   (call-soon
    (lambda ()
      (set! stamp (add1 stamp))
      (for ([r (in-hash-values (workspace-documents (signal-peek workspace-signal)))])
        (define its (document-record-source r))
        (when (and its (or (not path) (equal? its path)))
          (change-workspace! (derived-change (document-record-ref r) (document-record-version r) 'versions stamp))))))))

;; ---- deleting them, and keeping none ----------------------------------------------------------------------

(define (front-file ctx) (let ([r (context-record ctx)]) (and r (document-record-source r))))
(define (versions-in-words n) (if (= n 1) "1 earlier version" (format "~a earlier versions" n)))
(define (how-many paths) (for/sum ([p (in-list paths)]) (length (versions-of kept-versions p))))
(define cannot-be-undone "They cannot be brought back. The files themselves stay as they are.")

;; Everything of these files that Rackmac keeps besides the files: their versions, what the last rename could put back, and copies of an earlier Rackmac, which
;; have only the name of a file.
(define (forget-files! paths [of? (lambda (p) (and (member p paths) #t))])
  (finish-keeping!)
  (for ([p (in-list paths)]) (forget-versions! kept-versions p))
  (forget-last-change! of?)
  (for-each delete-old-originals! paths)
  (versions-changed! #f))
(define (try-to-delete! thunk)
  (with-handlers ([exn:fail? (lambda (e) (tell! (format "Not all earlier versions were deleted: ~a" (exn-message e))))]) (thunk)))

;; For a file, or a folder. Its versions can be turned off in the same breath, or else the next Save begins anew.
(define (ask-to-clear! path paths where)
  (finish-keeping!)
  (define n (how-many paths))
  (ask-choice #f (format "Delete ~a of ~a?" (if (zero? n) "all earlier versions" (versions-in-words n)) where) '("Delete" "Delete and Keep No More" "Cancel")
              (lambda (answer)
                (when (memv answer '(0 1))
                  (when (eqv? answer 1) (turn-versions-off! path))
                  (try-to-delete! (lambda () (forget-files! paths (lambda (p) (in-folder? p path)))))
                  (unless (or (equal? paths (list path)) (zero? (damaged-count kept-versions)))
                    (tell! "Some earlier versions are damaged and do not say of which file they are. Settings > All earlier versions deletes them too."))))
              #:detail cannot-be-undone #:default 2))
(define (quoted path) (format "\u201C~a\u201D" (name-of path)))

(define (has-file? ctx) (and (front-file ctx) #t))
(define-command (clear-versions)
  #:title "Clear Version History\u2026" #:help "Deletes the earlier versions of this document that Rackmac keeps, after asking." #:applies has-file? #:repeatable? #f
  (let ([path (front-file ctx)]) (call-soon (lambda () (ask-to-clear! path (list path) (quoted path))))))
(define-command (clear-versions-in-folder)
  #:title "Clear Version History of a Folder\u2026" #:help "Deletes the earlier versions of all files in a folder that you pick, after asking." #:repeatable? #f
  (call-soon (lambda ()
               (choose-file #f 'folder #:title "Clear the Version History of a Folder"
                            (lambda (picked)
                              (when (pair? picked)
                                (define folder (simple-form-path (first picked)))
                                (ask-to-clear! folder (documents-kept kept-versions folder) (format "the files in ~a" (quoted folder)))))))))

(define-command (stop-keeping-versions)
  #:title "Stop Keeping Versions" #:help "Keeps no more versions of this document when you save it. Those there are stay until you clear them." #:repeatable? #f
  #:applies (lambda (ctx) (and (has-file? ctx) (not (off-because-of (front-file ctx)))))
  (turn-versions-off! (front-file ctx)))
(define-command (keep-versions-again)
  #:title "Keep Versions Again" #:help "Keeps versions of this document again, or of all files in the folder for which that was turned off." #:repeatable? #f
  #:applies (lambda (ctx) (and (has-file? ctx) (off-because-of (front-file ctx)) #t))
  (let ([off (off-because-of (front-file ctx))])
    (define (again!) (turn-versions-on! off))
    (if (equal? off (front-file ctx))
        (again!)
        (call-soon (lambda ()
                     (ask-choice #f (format "Keep versions of all files in ~a again?" (quoted off)) '("Keep Versions" "Cancel") (lambda (answer) (when (eqv? answer 0) (again!)))
                                 #:detail "They were turned off for the whole folder." #:default 0))))))

(define (clear-all! window)
  (finish-keeping!)
  (define paths (documents-kept kept-versions))
  (define gone (count (lambda (p) (not (file-exists? p))) paths))
  (ask-choice window (format "Delete the version history of all documents?") '("Delete" "Cancel")
              (lambda (answer)
                (when (eqv? answer 0)
                  (try-to-delete! (lambda ()
                                    (finish-keeping!)
                                    (forget-everything! kept-versions)
                                    (forget-last-change! (lambda (_) #t))
                                    (delete-all-old-originals!)
                                    (versions-changed! #f)))))
              #:detail (format "~a of ~a are kept.~a ~a" (let ([n (how-many paths)]) (if (= n 1) "1 earlier version" (format "~a earlier versions" n)))
                               (if (= (length paths) 1) "1 document" (format "~a documents" (length paths)))
                               (cond [(zero? gone) ""] [(= gone 1) " The file of 1 of them is not there any more."] [else (format " The files of ~a of them are not there any more." gone)])
                               cannot-be-undone)
              #:default 1))

;; ---- where they are offered -------------------------------------------------------------------------------

(void
 (register! 'menu-item 'clear-versions (menu-item 'clear-versions 'file 30 20))
 (register! 'menu-item 'clear-versions-in-folder (menu-item 'clear-versions-in-folder 'file 30 30))
 (register! 'menu-item 'stop-keeping-versions (menu-item 'stop-keeping-versions 'file 30 40))
 (register! 'menu-item 'keep-versions-again (menu-item 'keep-versions-again 'file 30 50))
 (register! 'settings-item 'versions.keep
            (settings-item "Keep earlier versions"
                           (format "When you save a document, what it was stays on this computer, in ~a. Turning this off keeps no more, and deletes none." (store-folder kept-versions))
                           "Version History" 45 'switch))
 (register! 'settings-item 'versions.days
            (settings-item "Keep versions for" "In days. The older a version, the fewer are left near it. Versions with a name and the first original stay." "Version History" 46 '(number 1 3650)))
 (register! 'settings-item 'versions.megabytes
            (settings-item "Room for versions" "In megabytes, for all documents together. The oldest go first." "Version History" 47 '(number 10 100000)))
 (register! 'settings-item 'versions.clear
            (settings-item "All earlier versions" "Deletes the version history of every document. File > Clear Version History does it for one." "Version History" 48
                           (list 'button "Clear\u2026" clear-all!))))
