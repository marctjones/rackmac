#lang racket/base
;; Opening and saving the person's files (files.rkt, rackmac #944): what is on the disk afterwards, what the person was asked and
;; told, and that a part which opens or saves badly loses nothing.
(require "isolated.rkt" "support.rkt" racket/match rackcheck rackunit racket/file (only-in racket/list count)
         (only-in "../../rally/rally/main.rkt" signal-peek)
         (only-in "../../rally/rally/documents.rkt" document-check! document-kept document-path document-save! document-save-as! document-set-close! document-set-leave!)
         (only-in "../../rally/rally/test.rkt" current-file-choice)
         "../../rackmac-kernel/main.rkt" "../files.rkt" (only-in "../workspace.rkt" run!))

(start-shell!)

(define (save! view) (document-save! (file-of view)))
(define (path-of view) (signal-peek (document-path (file-of view))))
(define (opened name content) (open-file! (put! name content)))
(define (told? rx) (ormap (lambda (m) (regexp-match? rx m)) (messages)))
(define (cannot-open name) (list (format "\u201C~a\u201D cannot be opened." name)))
(define (changed-outside name) (list (format "\u201C~a\u201D was changed by another program." name)))

;; ---- the bytes --------------------------------------------------------------------------------------

(define gen:bytes
  (gen:map (gen:list (gen:one-of (list #"a line" #" " #"\n" #"\r\n" #"\r" #"\357\273\277" #"\t" #"\0" #"**b**"
                                       (string->bytes/utf-8 "é") (string->bytes/utf-8 "😀") #"\377\376" #"\303" #"\351t\351"))
                     #:max-length 12)
           (lambda (pieces) (apply bytes-append pieces))))

(test-case "a file is refused, or is saved without an edit byte for byte as it was"
  (check-property
   (property ([content gen:bytes] [name (gen:one-of '("any.txt" "any.md"))])
     (define path (put! name content))
     (define view (answering "OK" (open-file! path)))
     (when view
       (save! view)
       (document-set-close! files view))
     (check-equal? (file->bytes path) content)
     (check-equal? (open-views) '()))))

(test-case "ordinary text is not refused, whatever its line ends"
  (for ([content '(#"" #"one line" #"a\nb\n" #"a\r\nb\r\n" #"a\rb" #"a\r\nb\nc\r" #"\357\273\277with a mark\r\n")])
    (define view (opened "ordinary.txt" content))
    (check-true (and view #t) (format "~s" content))
    (close-all!)))

(test-case "a file that is no text is refused, opens no tab and stays as it is"
  (for ([(name content) (in-hash (hash "japanese.txt" #"\202\240\201\100\n" "odd.txt" #"\377\376h\0i" "half.txt" #"\377\376\0\330" "photo.data" #"\211PNG\r\n\32\n\0\0\0\rIHDR\377"))])
    (define path (put! name content))
    (check-false (answering "OK" (open-file! path)) name)
    (check-equal? asked (cannot-open name))
    (check-equal? (open-views) '())
    (check-equal? (file->bytes path) content)))

(test-case "a text in Windows-1252 or UTF-16 is read, and saved in the encoding it had (#434)"
  (for ([(name content+after) (in-hash (hash "latin.txt" '(#"caf\351 \200 5\r\n" "caf\u00E9 \u20AC 5\r\n" #"\374caf\351 \200 5\r\n")
                                             "note.md" '(#"\223quoted\224" "\u201Cquoted\u201D" #"\374\223quoted\224")
                                             "little.txt" '(#"\377\376h\0\351\0" "h\u00E9" #"\377\376\374\0h\0\351\0")
                                             "big.txt" '(#"\376\377\0h\0\351" "h\u00E9" #"\376\377\0\374\0h\0\351")))])
    (match-define (list before shown after) content+after)
    (define view (opened name before))
    (check-equal? (and view (text-in view)) shown name)
    (check-false (unsaved? view))
    (type! view "\u00FC")
    (save! view)
    (check-equal? (file->bytes (file name)) after name)
    (check-false (unsaved? view))
    (check-equal? (run! view 'undo) 'done)
    (save! view)
    (check-equal? (file->bytes (file name)) before name)
    (close-all!)))

(test-case "a character that Windows-1252 does not have makes the file UTF-8, and the person is told once"
  (define (times-told) (count (lambda (m) (regexp-match? #rx"wide.txt.*saved as UTF-8" m)) (messages)))
  (define view (opened "wide.txt" #"caf\351"))
  (type! view "\u2192 ")
  (save! view)
  (check-equal? (file->bytes (file "wide.txt")) (bytes-append #"\357\273\277" (string->bytes/utf-8 "\u2192 caf\u00E9")))
  (check-equal? (times-told) 1)
  (type! view "\u2192")
  (save! view)
  (check-equal? (times-told) 1)
  (close-all!))

(test-case "Save is a command, and it writes what was typed (#1049)"
  (define view (opened "command-save.txt" "world\n"))
  (type! view "hello ")
  (check-equal? (run! view 'save) 'done)
  (until "the command to save" (lambda () (not (unsaved? view))))
  (check-equal? (file->bytes (file "command-save.txt")) #"hello world\n")
  (close-all!))

(test-case "what was typed is in the file after Save, and nothing is left to save"
  (define view (opened "typed.txt" "world\r\n"))
  (type! view "hello ")
  (check-true (unsaved? view))
  (save! view)
  (check-equal? (file->bytes (file "typed.txt")) #"hello world\r\n")
  (check-false (unsaved? view))
  (type! view "and more")
  (check-true (unsaved? view))
  (check-equal? (run! view 'undo) 'done)
  (check-false (unsaved? view) "Undo came back to what was saved")
  (close-all!))

;; ---- new documents and other names ------------------------------------------------------------------

(test-case "a new document asks for its file once"
  (define view (new-file!))
  (type! view "first")
  (choosing (file "new.txt") (save! view))
  (check-equal? (file->string (file "new.txt")) "first")
  (type! view "the ")
  (choosing #f (save! view))
  (check-equal? (file->string (file "new.txt")) "the first" "it did not ask again")
  (close-all!))

(test-case "a new note is offered a name that ends in .md"
  (define offered #f)
  (define view (new-file! 'markdown))
  (parameterize ([current-file-choice (lambda (_mode _title _dir name . _) (set! offered name) #f)])
    (save! view)
    (turns))
  (check-equal? offered "Untitled.md")
  (close-all!))

(test-case "Save that is cancelled at the choice of a file keeps the document unsaved"
  (define view (new-file!))
  (type! view "not lost")
  (choosing #f (save! view))
  (check-true (unsaved? view))
  (check-equal? (text-in view) "not lost")
  (close-all!))

(test-case "Save As writes the new file, leaves the old one, and goes on with the new"
  (define view (opened "before.txt" "old"))
  (type! view "not so ")
  (choosing (file "after.txt") (document-save-as! (file-of view)))
  (check-equal? (map file->string (list (file "before.txt") (file "after.txt"))) '("old" "not so old"))
  (check-equal? (path-of view) (file "after.txt"))
  (type! view "really ")
  (save! view)
  (check-equal? (map file->string (list (file "before.txt") (file "after.txt"))) '("old" "really not so old"))
  (close-all!))

;; ---- another program --------------------------------------------------------------------------------

(define (edited-by-both name)
  (define view (opened name "shared"))
  (type! view "mine ")
  (put! name "theirs, and longer")
  view)

(test-case "Save asks before it writes over what another program wrote"
  (define view (edited-by-both "cancel.txt"))
  (answering "Cancel" (save! view))
  (check-equal? asked (changed-outside "cancel.txt"))
  (check-equal? (file->string (file "cancel.txt")) "theirs, and longer")
  (check-true (unsaved? view))
  (close-all!))

(test-case "Save Anyway writes over what another program wrote"
  (define view (edited-by-both "anyway.txt"))
  (answering "Save Anyway" (save! view))
  (check-equal? (file->string (file "anyway.txt")) "mine shared")
  (check-false (unsaved? view))
  (close-all!))

(test-case "Save As, when another program changed the file, keeps both"
  (define view (edited-by-both "both.txt"))
  (choosing (file "mine.txt") (answering "Save As\u2026" (save! view)))
  (check-equal? (map file->string (list (file "both.txt") (file "mine.txt"))) '("theirs, and longer" "mine shared"))
  (close-all!))

(test-case "a file that another program put in the place of the old one is noticed too"
  (define view (opened "replaced.txt" "shared"))
  (type! view "mine ")
  (rename-file-or-directory (put! "other.txt" "another file altogether") (file "replaced.txt") #t)
  (answering "Cancel" (save! view))
  (check-equal? asked (changed-outside "replaced.txt"))
  (check-equal? (file->string (file "replaced.txt")) "another file altogether")
  (close-all!))

(test-case "a file that was deleted is written again without a question, since nothing can be lost"
  (define view (opened "deleted.txt" "gone"))
  (type! view "not ")
  (delete-file (file "deleted.txt"))
  (answering "Cancel" (save! view))
  (check-equal? asked '())
  (check-equal? (file->string (file "deleted.txt")) "not gone")
  (close-all!))

(test-case "Reload shows what another program wrote, and Keep Mine keeps the person's"
  (define view (edited-by-both "reload.txt"))
  (answering "Keep Mine" (document-check! (file-of view)))
  (check-equal? (text-in view) "mine shared")
  (put! "reload.txt" "theirs once more")
  (answering "Reload" (document-check! (file-of view)))
  (check-equal? (text-in view) "theirs once more")
  (check-false (unsaved? view))
  (close-all!))

;; ---- the disk ---------------------------------------------------------------------------------------

(test-case "when the disk does not take the content the old file is whole, the work and its copy are kept, and the person is told"
  (define view (opened "refused.txt" "old"))
  (type! view "new and ")
  (until "a recovery copy" (lambda () (signal-peek (document-kept (file-of view)))))
  (define door
    (register! 'host-door 'flush-to-disk
               (lambda (_) (raise (exn:fail:filesystem "the disk is full" (current-continuation-marks))))))
  (answering "OK" (save! view))
  (unregister! door)
  (check-equal? asked '("\u201Crefused.txt\u201D was not saved."))
  (check-equal? (file->string (file "refused.txt")) "old")
  (check-true (unsaved? view))
  (check-equal? (text-in view) "new and old")
  (check-not-false (member "new and old" (copies)))
  (save! view)
  (check-equal? (file->string (file "refused.txt")) "new and old" "and it can be saved once the disk takes it")
  (check-equal? (copies) '())
  (close-all!))

(test-case "of two documents, the one that cannot be saved stays open with its work and the other is saved"
  (make-directory (file "gone"))
  (define good (opened "good.txt" "1"))
  (define bad (opened "gone/bad.txt" "2"))
  (type! good "a") (type! bad "b")
  (delete-directory/files (file "gone"))     ; so that nobody can write there, also not root
  (define left? #f)
  (answering "Save" (document-set-leave! files (lambda () (set! left? #t))))
  (check-equal? (file->string (file "good.txt")) "a1")
  (check-false left? "Rackmac does not end")
  (check-equal? (list (unsaved? bad) (text-in bad)) '(#t "b2"))
  (close-all!))

;; ---- parts that open and save -----------------------------------------------------------------------

(define opens '(#:open (lambda (file) (file-read file))))
(define (saves-with id save check!)
  (define name (format "~a.txt" id))
  (define view (opened name "old"))
  (type! view "new and ")
  (with-provider 'files id `(,@opens #:save ,save) (lambda () (save! view)))
  (check-equal? (file->string (file name)) "new and old")
  (check-false (unsaved? view))
  (check! name)
  (close-all!))
(define (says-rackmac-saved name)
  (check-true (told? (string-append "did not save \u201C" (regexp-quote name) "\u201D, so Rackmac did"))))

(test-case "a part that saves something else does not get its way, and the person is told"
  (saves-with 'saves-other '(lambda (file content) (file-write! file #"something else")) says-rackmac-saved))
(test-case "a part that saves nothing does not lose the work, and the person is told"
  (saves-with 'saves-nothing '(lambda (file content) (void)) says-rackmac-saved))
(test-case "a part that fails to save does not lose the work"
  (saves-with 'fails-to-save '(lambda (file content) (error "no")) void))
(test-case "a part that never ends while it saves does not lose the work"
  (saves-with 'saves-for-ever '(lambda (file content) (let loop () (loop))) void))
(test-case "a part that empties the file and then fails does not lose the work"
  (saves-with 'empties '(lambda (file content) (file-write! file #"") (error "no")) void))

(test-case "a part that shows something else than the file has is found out"
  (define path (put! "shown.txt" "what the file has"))
  (with-provider 'files 'shows-other '(#:open (lambda (file) #"something else") #:save (lambda (file content) (file-write! file content)))
    (lambda ()
      (define view (open-file! path))
      (check-equal? (text-in view) "something else")
      (check-true (told? "\u201Cshown.txt\u201D was changed by the part that opens files"))
      (check-equal? (file->string path) "what the file has")
      (close-all!))))

(test-case "a part cannot use the grant for a file after the call it was for"
  (define-values (first-path second-path) (values (put! "first.txt" "the first") (put! "second.txt" "the second")))
  (with-provider 'files 'keeps-grants
    '(#:open (lambda (file)
               (unless kept (set! kept file))
               (with-handlers ([exn:fail? (lambda (e) (string->bytes/utf-8 (exn-message e)))]) (file-read kept)))
      #:save (lambda (file content) (void)))
    #:before '((define kept #f))
    (lambda ()
      (check-equal? (text-in (open-file! first-path)) "the first")
      (check-regexp-match #rx"was taken back" (text-in (open-file! second-path)))))
  (close-all!))

(test-case "a document is not saved under a name that says it is something else, nor over one that is open"
  (define (save-as view name) (answering "OK" (choosing (file name) (document-save-as! (file-of view)))))
  (define letter (new-file! 'docx))
  (type! letter "Dear all")
  (for ([name '("Report.txt" "Report.pdf" "Report.xlsx")])
    (save-as letter name)
    (check-equal? (length asked) 1 name)
    (check-false (file-exists? (file name)) name)
    (check-true (unsaved? letter)))
  (save-as letter "Report.docx")
  (check-equal? asked '())
  (check-false (unsaved? letter))
  ;; A name without an ending gets the document's.
  (save-as letter "Second report")
  (check-equal? asked '())
  (check-false (file-exists? (file "Second report")))
  (check-true (file-exists? (file "Second report.docx")))
  (define table (open-file! (put! "prices.csv" "a,b\n1,2\n")))
  (save-as table "prices.xlsx")
  (check-equal? (length asked) 1)
  (check-false (file-exists? (file "prices.xlsx")))
  (save-as table "prices-2.csv")
  (check-equal? (file->string (file "prices-2.csv")) "a,b\n1,2\n")
  (define note (new-file! 'markdown))
  (type! note "# Tea\n")
  (save-as note "Tea")
  (check-equal? asked '())
  (check-equal? (file->string (file "Tea.md")) "# Tea\n")
  (save-as note "Tea.txt")
  (check-equal? (file->string (file "Tea.txt")) "# Tea\n" "words are words")
  (save-as note "prices-2.csv")
  (check-equal? (length asked) 1 "it is open")
  (check-equal? (file->string (file "prices-2.csv")) "a,b\n1,2\n")
  (define plain (new-file!))
  (type! plain "all:")
  (for ([name '("Makefile" "LICENSE" ".gitignore" "rules.mk")])      ; #1066
    (save-as plain name)
    (check-equal? (file->string (file name)) "all:" name))
  (define report (new-file!))
  (type! report "all:")
  (save-as report "Report")
  (check-equal? (file->string (file "Report.txt")) "all:")
  (define tea (new-file! 'markdown))
  (type! tea "# Tea")
  (save-as tea "TEA")
  (check-true (file-exists? (file "TEA.md")) "a note has its ending, whatever it is called")
  (close-all!))

(test-case "the mark that Excel puts before a text in UTF-8 stays before it"
  (define mark #"\357\273\277")
  (for ([name '("marked.csv" "marked.txt" "marked.md")])
    (define view (open-file! (put! name (bytes-append mark (string->bytes/utf-8 "caf\u00E9,1\r\n")))))
    (check-equal? (text-in view) "caf\u00E9,1\r\n")
    (type! view "\u65E5")
    (define told (length (messages)))
    (save! view)
    (check-equal? (file->bytes (file name)) (bytes-append mark (string->bytes/utf-8 "\u65E5caf\u00E9,1\r\n")) name)
    (choosing (file (string-append "again-" name)) (document-save-as! (file-of view)))
    (check-equal? (file->bytes (file (string-append "again-" name))) (file->bytes (file name)))
    (check-equal? (length (messages)) told "nothing was changed that the person has to know"))
  (close-all!))
