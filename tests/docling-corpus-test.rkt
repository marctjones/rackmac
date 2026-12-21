#lang racket/base
;; Editing the whole Docling corpus (docs/DOCLING-MODE-DESIGN.md §8): every ground-truth document of
;; docling's repository (RACKMAC_DOCLING_CORPUS=<a checkout>, or any folder of Docling JSON; skipped without
;; it) is read, edited by the structural commands and written back, two ways.
;;
;;  pure     the page as entries (docling/structure.rkt); a seeded run of split, merge, move, relabel and
;;           renumber, each written with docling/sync.rkt. After every step the written file has a sound tree
;;           (when the original had one) and reads back as exactly the entries that were written.
;;  editor   the file opened in a buffer, the same commands run on the page; the file saved is byte for byte
;;           the one opened when nothing was edited, has a sound tree after the edits, and undoing every
;;           command gives the original bytes back.
;;
;; Failures are collected and printed by file, not stopped at the first. RACKMAC_CORPUS_SEED and
;; RACKMAC_CORPUS_STEPS change the run.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string
         "../rackmac/editor.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "docling-page-util.rkt" "../rackmac/ext/docling/docling-view.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt"
         "../rackmac/ext/docling/model/structure.rkt")

(define corpus (getenv "RACKMAC_CORPUS_DIR"))
(define root (or (getenv "RACKMAC_DOCLING_CORPUS") corpus))
(define seed (string->number (or (getenv "RACKMAC_CORPUS_SEED") "20261019")))
(define steps (string->number (or (getenv "RACKMAC_CORPUS_STEPS") "8")))

(define dir (make-temporary-file "rackmac-docling-corpus~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (corpus-files)
  (sort (for/list ([p (in-directory root)]
                   #:when (and (regexp-match? #rx"groundtruth.*[.]json$" (path->string p))
                               (not (regexp-match? #rx"[.]meta[.]json$" (path->string p)))))
          p)
        string<? #:key path->string))

(define (blocks-of d) (docling-blocks d #:furniture? #t #:invisible? #t))
(define (run-view r) (list (run-text r) (run-bold r) (run-italic r) (run-underline r) (run-strike r) (run-script r) (run-link r)))
(define (block-view b)
  (list (block-kind b) (block-label b) (block-level b) (block-marker b) (block-enumerated b) (map run-view (block-runs b))
        (and (eq? (block-kind b) 'table) (list (block-rows b) (block-cols b) (length (block-cells b))))))
(define (rng-pick rng xs) (list-ref xs (random (length xs) rng)))

;; ---- pure -------------------------------------------------------------------------------------------

(define labels '("text" "section_header" "list_item" "title" "code" "caption" "footnote"))

(define (pure-step base es rng)
  (define bs (map entry-block es))
  (define text-ixs (for/list ([b bs] [i (in-naturals)] #:when (eq? (block-kind b) 'text)) i))
  (cond
    [(null? text-ixs) (values es "nothing to edit")]
    [else
     (define i (rng-pick rng text-ixs))
     (define b (list-ref bs i))
     (case (random 6 rng)
       [(0 1) (define runs (block-runs b))
              (cond [(null? runs) (values (split-entry base es i 0 0) (format "split ~a (no runs)" i))]
                    [else (define k (random (length runs) rng))
                          (define a (random (add1 (string-length (run-text (list-ref runs k)))) rng))
                          (values (split-entry base es i k a) (format "split ~a ~a ~a" i k a))])]
       [(2) (if (mergeable? es i)
                (let-values ([(x _) (merge-entry es i)]) (values x (format "merge ~a" i)))
                (values es (format "merge ~a (refused)" i)))]
       [(3) (define dir (if (zero? (random 2 rng)) -1 1))
            (let-values ([(x _) (move-entry base es i dir)]) (values x (format "move ~a ~a" i dir)))]
       [(4) (define l (rng-pick rng labels))
            (define lvl (and (equal? l "section_header") (add1 (random 3 rng))))
            (values (relabel-entry es i l lvl) (format "relabel ~a ~a ~a" i l lvl))]
       [else (values (renumber-list base es i) (format "renumber ~a" i))])]))

(define (pure-file p rng)
  (define problems '())
  (define whats '())
  (define (fail! fmt . args) (set! problems (cons (string-append (apply format fmt args) (format "~n    steps: ~s" (reverse whats))) problems)))
  (define s (file->string p))
  (define base (string->jdoc s))
  (define bs (blocks-of base))
  (define shown (map block-ref bs))
  (define base-problems (tree-problems base))
  (unless (eq? (blocks->jdoc base bs #:shown shown) base) (fail! "unedited blocks->jdoc is not the document itself"))
  (let loop ([es (map (lambda (b) (entry b #f)) bs)] [step 0])
    (when (and (< step steps) (null? problems))
      (define-values (es2 what) (with-handlers ([exn:fail? (lambda (e) (fail! "step ~a raised ~a" step (exn-message e)) (values es "raised"))])
                                  (pure-step base es rng)))
      (set! whats (cons what whats))
      (when (null? problems)
        (define d2 (with-handlers ([exn:fail? (lambda (e) (fail! "step ~a (~a) write raised ~a" step what (exn-message e)) #f)])
                     (blocks->jdoc base (entries-blocks es2) #:shown shown #:places (entries-places es2))))
        (when d2
          (define text (jdoc->string d2))
          (define d3 (with-handlers ([exn:fail? (lambda (e) (fail! "step ~a (~a): written file does not parse" step what) #f)])
                       (string->jdoc text)))
          (when d3
            (define after (tree-problems d3))
            (when (and (null? base-problems) (pair? after)) (fail! "step ~a (~a): unsound tree: ~a" step what (take after (min 3 (length after)))))
            (define read-back (map block-view (blocks-of d3)))
            (define wanted (map block-view (entries-blocks es2)))
            (unless (equal? read-back wanted)
              (define at (for/first ([x read-back] [y wanted] [i (in-naturals)] #:unless (equal? x y)) i))
              (fail! "step ~a (~a): the file reads back differently from the page (~a blocks, ~a wanted); first difference at block ~a:~n    read ~s~n    want ~s"
                     step what (length read-back) (length wanted) at
                     (and at (list-ref read-back at)) (and at (list-ref wanted at))))
            (loop es2 (add1 step)))))))
  (values (reverse problems) (pair? base-problems)))

;; ---- editor -----------------------------------------------------------------------------------------

(define (text-paragraphs b)
  (for/list ([p (in-range (add1 (last-paragraph b)))]
             #:when (let ([i (paragraph-info b p)]) (and i (eq? (hd-kind i) 'text))))
    p))

(define command-log (make-parameter #f))   ; a box of what the editor steps did, printed with a failure
(define (note! what b)
  (when (command-log)
    (set-box! (command-log) (cons (list what (position-paragraph b (page-caret b))
                                        (- (page-caret b) (paragraph-start b (position-paragraph b (page-caret b)))))
                                  (unbox (command-log))))))
(define (editor-step b rng)
  (define ps (text-paragraphs b))
  (cond
    [(null? ps) #f]
    [else
     (define p (rng-pick rng ps))
     (define ps-pos (paragraph-start b p))
     (case (random 6 rng)
       [(0 1) (define parts (paragraph-runs b p))
              (define part (rng-pick rng parts))
              (send (pg b) set-position (+ (vector-ref part 1) (random (add1 (- (vector-ref part 2) (vector-ref part 1))) rng)))
              (note! 'enter b) (run-command 'docling-enter) 'enter]
       [(2) (send (pg b) set-position (add1 ps-pos))
            (and (command-enabled? (find-command 'docling-backspace)) (begin (note! 'backspace b) (run-command 'docling-backspace) 'backspace))]
       [(3) (send (pg b) set-position (add1 ps-pos)) (let ([c (if (zero? (random 2 rng)) 'docling-move-up 'docling-move-down)]) (note! c b) (run-command c)) 'move]
       [(4) (send (pg b) set-position (add1 ps-pos))
            (let ([c (rng-pick rng '(docling-type-text docling-type-heading-2 docling-type-list-item docling-type-caption docling-type-code))]) (note! c b) (run-command c)) 'type]
       [else (send (pg b) set-position (add1 ps-pos))
             (and (command-enabled? (find-command 'docling-renumber-list)) (begin (note! 'renumber b) (run-command 'docling-renumber-list) 'renumber))])]))

(define (editor-file p rng)
  (define problems '())
  (define (fail! fmt . args) (set! problems (cons (apply format fmt args) problems)))
  (define original (file->bytes p))
  (define copy (make-temporary-file "corpus~a.json" #f dir))
  (call-with-output-file copy #:exists 'truncate (lambda (o) (write-bytes original o)))
  (define b (open-file! copy))
  (set-current-buffer! b)
  (define log (box '()))
  (define (fail!* fmt . args) (fail! "~a  [commands so far: ~s]" (apply format fmt args) (reverse (unbox log))))
  (cond
    [(not (docling-shown? b)) (fail! "did not open as a Docling page")]
    [else
     (unless (equal? (send b file-bytes) original) (fail! "opened and saved without an edit: the bytes differ"))
     (define base-problems (tree-problems (string->jdoc (bytes->string/utf-8 original))))
     (define done
       (for/sum ([step (in-range steps)])
         (define r (parameterize ([command-log log])
                     (with-handlers ([exn:fail? (lambda (e) (fail!* "step ~a raised ~a" step (exn-message e)) #f)]) (editor-step b rng))))
         (if r 1 0)))
     (when (null? problems)
       (define after (with-handlers ([exn:fail? (lambda (e) (fail!* "saved page does not parse: ~a ~a" (exn-message e) (for/list ([c (continuation-mark-set->context (exn-continuation-marks e))] [i 6]) (car c))) #f)])
                       (tree-problems (string->jdoc (bytes->string/utf-8 (send b file-bytes))))))
       (when (and after (null? base-problems) (pair? after)) (fail!* "unsound tree after ~a commands: ~a" done (take after (min 3 (length after)))))
       (for ([_ (in-range (+ done 2))]) (send (pg b) undo))
       (unless (equal? (send b file-bytes) original) (fail!* "undoing ~a commands did not give the original bytes back" done)))])
  (kill-buffer! b)
  (delete-file copy)
  (reverse problems))

;; ---- the tests ----------------------------------------------------------------------------------------

(cond
  [(not (and root (directory-exists? root)))
   (displayln "docling-corpus-test: RACKMAC_DOCLING_CORPUS is not set; the corpus checks are skipped.")]
  [else
   (define files (corpus-files))
   (test-case "the corpus has documents"
     (check-true (> (length files) 10)))
   (test-case "structural edits written back from entries read back as written, on every corpus document"
     (define rng (make-pseudo-random-generator))
     (parameterize ([current-pseudo-random-generator rng]) (random-seed seed))
     (define unsound-bases 0)
     (define failures
       (for*/list ([p (in-list files)]
                   [r (in-value (let-values ([(problems base-bad?) (pure-file p rng)])
                                  (when base-bad? (set! unsound-bases (add1 unsound-bases)))
                                  problems))]
                   #:when (pair? r))
         (cons (path->string p) r)))
     (for ([f failures]) (printf "PURE ~a\n  ~a\n" (car f) (string-join (cdr f) "\n  ")))
     (printf "pure: ~a files, ~a failing, ~a whose own tree is not sound (not checked for soundness)\n" (length files) (length failures) unsound-bases)
     (check-equal? (length failures) 0))
   (unless (equal? (getenv "RACKMAC_CORPUS_ONLY") "pure")
   (test-case "the corpus opens, saves and takes structural commands in the editor"
     (define rng (make-pseudo-random-generator))
     (parameterize ([current-pseudo-random-generator rng]) (random-seed (add1 seed)))
     (define failures
       (for*/list ([p (in-list files)]
                   [r (in-value (editor-file p rng))]
                   #:when (pair? r))
         (cons (path->string p) r)))
     (for ([f failures]) (printf "EDITOR ~a\n  ~a\n" (car f) (string-join (cdr f) "\n  ")))
     (printf "editor: ~a files, ~a failing\n" (length files) (length failures))
     (check-equal? (length failures) 0)))])
