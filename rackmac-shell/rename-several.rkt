#lang racket/base
;; Rename Several Files (rackmac #1017): the files chosen in the panel, each with its old name and the new one beside it. A new name is typed, or made
;; for all of them at once. What is wrong with one stands under it, and nothing happens on the disk before Rename is pressed. Then it is one rename, which asks about
;; the links once and which Undo Rename takes back as a whole (note-rename.rkt, note-changes.rkt).
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon choice column computed open-window row scroll-area signal signal-map signal-peek signal-ref signal-set!
                  text text-field window-close! window-closed? window?)
         "../rackmac-kernel/main.rkt"
         "folders.rkt" "look.rkt" "new-names.rkt" "note-rename.rkt" "stop.rkt" "window.rkt")
(provide rename-several (contract-out [rename-window (-> (or/c #f window?))]))     ; the one that is open

(define most 300)       ; files: each has a line with a field of its own
(define-command (rename-several [files listed-file-type #:from-subject #:many])
  #:title "Rename Several Files\u2026" #:help "Shows the old and the new names of the files you chose, to change them together." #:repeatable? #f
  #:applies (lambda (ctx) (> (length (subject-selection (context-subject ctx))) 1))
  (let ([paths (for/list ([f (in-list files)]) (string->path (cadr (grant-request f))))])
    (when (> (length paths) most) (raise-user-error (format "Choose no more than ~a files." most)))
    (call-soon (lambda () (open-rename-window! paths)))))

;; ---- what can be done to all names ------------------------------------------------------------------------

;; first, second: what its two fields ask for, or #f. make: the new names, of the names, what is in the fields and the files' days.
(struct change (title first second make))
(define changes
  (list (change "Replace words" "Replace" "With" (lambda (names a b _days) (replace-words names a b)))
        (change "Add before" "Words to add" #f (lambda (names a _b _days) (add-before names a)))
        (change "Add after" "Words to add" #f (lambda (names a _b _days) (add-after names a)))
        (change "Number them" "First number" #f (lambda (names a _b _days) (number-them names (or (string->exact-number a) 1))))
        (change "Put the date first" #f #f (lambda (names _a _b days) (put-day-first names days)))))
(define (string->exact-number s) (let ([n (string->number (string-trim s))]) (and (exact-nonnegative-integer? n) n)))

(define (day-of path) (with-handlers ([exn:fail? (lambda (_) (day-in-numbers (current-seconds)))]) (day-in-numbers (file-or-directory-modify-seconds path))))
(define (day-in-numbers seconds)
  (define d (seconds->date seconds))
  (define (two n) (string-append (if (< n 10) "0" "") (number->string n)))
  (string-join (list (number->string (date-year d)) (two (date-month d)) (two (date-day d))) "-"))
(define (names-there folder) (with-handlers ([exn:fail? (lambda (_) '())]) (map path->string (directory-list folder))))

;; ---- the window ---------------------------------------------------------------------------------------------

(define shown #f)
(define (rename-window) (and shown (not (window-closed? shown)) shown))
(define (open-rename-window! paths)
  (when (rename-window) (window-close! shown))      ; it was for other files
  (set! shown (open-window (hear-stop! (page paths (lambda () (window-close! shown))))
                           #:title "Rename Several Files" #:width 640 #:height 520 #:min-width 460 #:min-height 300
                           #:menu-bar? #f #:follow-appearance window-theme #:owner (open-shell!))))

(define (page paths close!)
  (define olds (map name-of paths))
  (define folders (map path-only paths))
  (define days (map day-of paths))
  (define news (signal olds))
  (define there (signal (for/hash ([f (in-list (remove-duplicates folders))]) (values f (names-there f)))))
  (define problems (computed (lambda () (let ([had (signal-ref there)]) (problems-with folders olds (signal-ref news) (lambda (f) (hash-ref had f)))))))
  (define wrong (signal-map (lambda (all) (count values all)) problems))
  (define changed (signal-map (lambda (names) (count (lambda (a b) (not (string=? a b))) olds names)) news))

  (define which (signal 0))
  (define-values (a b) (values (signal "") (signal "")))
  (define (asks part) (signal-map (lambda (i) (part (list-ref changes i))) which))
  (define (field words part)
    (text-field words #:name (signal-map (lambda (label) (or label "")) (asks part)) #:placeholder (signal-map (lambda (label) (or label "")) (asks part))
                #:visible? (signal-map (lambda (label) (and label #t)) (asks part)) #:width 150
                #:on-change (lambda (typed) (signal-set! words typed)) #:on-enter (lambda (_) (change-all!))))
  (define (change-all!)
    (signal-set! news ((change-make (list-ref changes (signal-peek which))) (signal-peek news) (signal-peek a) (signal-peek b) days)))
  (define (rename!)
    (signal-set! there (for/hash ([f (in-list (remove-duplicates folders))]) (values f (names-there f))))      ; it may have changed meanwhile
    (when (zero? (signal-peek wrong))
      (define pairs (for/list ([path (in-list paths)] [folder (in-list folders)] [old (in-list olds)] [new (in-list (signal-peek news))] #:unless (string=? old new))
                      (list path (build-path folder new))))
      (close!)
      (when (pair? pairs) (rename-with-links! pairs))))

  (define (line old i)
    (define problem (signal-map (lambda (all) (list-ref all i)) problems))
    (column #:gap 2 #:align 'stretch
            (row #:gap 12 #:align 'center
                 (text old #:grow 1)
                 (text-field (signal-map (lambda (names) (list-ref names i)) news) #:name (format "New name of ~a" old) #:grow 1
                             #:on-change (lambda (typed) (signal-set! news (list-set (signal-peek news) i typed)))))
            (text (signal-map (lambda (p) (or p "")) problem) #:visible? (signal-map (lambda (p) (and p #t)) problem) #:font 'caption #:foreground 'error)))

  (column #:align 'stretch
          (row #:padding 20 #:gap 8 #:align 'center
               (choice (map change-title changes) #:name "Change" #:selection which #:on-change (lambda (i) (signal-set! which i)))
               (field a change-first)
               (field b change-second)
               (button "Change All" #:action change-all!))
          (scroll-area #:grow 1 (apply column #:padding 20 #:gap 8 #:align 'stretch (for/list ([old (in-list olds)] [i (in-naturals)]) (line old i))))
          (row #:padding 20 #:gap 8 #:align 'center
               (text (computed (lambda () (summary (signal-ref changed) (signal-ref wrong)))) #:live 'polite #:grow 1)
               (button "Start Over" #:enabled? (signal-map positive? changed) #:action (lambda () (signal-set! news olds)))
               (button "Cancel" #:action close!)
               (button "Rename" #:style-class 'accent #:action rename!
                       #:enabled? (computed (lambda () (and (positive? (signal-ref changed)) (zero? (signal-ref wrong)))))))))
(define (summary changed wrong)
  (cond [(positive? wrong) (if (= wrong 1) "1 name cannot be used" (format "~a names cannot be used" wrong))]
        [(zero? changed) "No name is changed yet"]
        [else (if (= changed 1) "1 file gets a new name" (format "~a files get new names" changed))]))
