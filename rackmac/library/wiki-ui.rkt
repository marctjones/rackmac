#lang racket/base
;; Wiki links, the half people touch (#304 wiki-links): typing `[[` in a Markdown note offers the
;; Library's notes, and following a `[[Title]]` (⌘-click) opens the note it names -- asking when
;; two notes share the name, and offering to create the note when none does. The matching is
;; wiki.rkt's (the Library index); the questions are parameters, so tests answer them.
;;
;; md-links-open.rkt hands wiki targets to `follow-wiki!`; requiring that module loads this one, so
;; the typing hook below is installed wherever links are.
(require racket/class "../buffer-api.rkt"
         racket/gui/base racket/list racket/string racket/path racket/file
         "wiki.rkt" "index.rkt" "folders.rkt" "new-note.rkt"
         "../editor.rkt" "../hook.rkt" "../picker.rkt" "../owner.rkt" "../md-links.rkt")
(provide follow-wiki! offer-wiki-completions! choose-wiki-note choose-wiki-completion
         confirm-create-wiki-note)

;; (name notes) -> the chosen note's path, or #f: two or more notes carry the name.
(define choose-wiki-note
  (make-parameter
   (lambda (name notes)
     (pick (format "Which “~a”?" name)
           (for/list ([n (in-list notes)]) (list (index-note-title n) (index-note-path n) (index-note-path n)))
           #:detail-heading "Where"))))

;; (notes) -> the chosen index-note, or #f: what `[[` offers. Every Markdown note in the Library,
;; however many; the picker's box narrows them.
(define choose-wiki-completion
  (make-parameter
   (lambda (notes)
     (pick "Link to a note"
           (for/list ([n (in-list notes)])
             (list (index-note-title n) (index-note-name n) n))
           #:detail-heading "File"))))

;; (name folder) -> boolean: no note has this name; make it?
(define confirm-create-wiki-note
  (make-parameter
   (lambda (name folder)
     (eq? 1 (message-box/custom "Rackmac" (format "There is no note called “~a”. Create it?" name)
                                "Create" "Cancel" #f (ui-parent) '(default=1) 2)))))

(define (open-note! p) (set-current-buffer! (open-file! p)))

;; Opens the note `target` ("[[Title]]", "[[Title|shown text]]") names, for the note in `b`.
;; Always handles the link: returns #t.
(define (follow-wiki! b target)
  (define name (wiki-target-name target))
  (define matches (wiki-matches target))
  (cond
    [(string=? name "") (message "This link has no note name in it.")]
    [(pair? matches)
     (cond
       [(null? (cdr matches)) (open-note! (index-note-path (car matches)))]
       [else (define p ((choose-wiki-note) name matches))
             (when p (open-note! p))])]
    [else
     ;; not in the index (it is still building, or the note is outside the Library): a note of
     ;; that name beside this one still opens
     (define-values (kind where) (resolve-link (string-append "[[" name "]]") (send b get-path)))
     (if (eq? kind 'note) (open-note! where) (offer-to-create! b name))])
  #t)

(define (offer-to-create! b name)
  (define here (let ([p (send b get-path)]) (and p (let-values ([(base n d?) (split-path p)]) (and (path? base) base)))))
  (define folder (or here (existing-library-folder)))
  (define file (sanitize-note-filename name))
  (cond
    [(not file) (message "“~a” cannot be a file name." name)]
    [(not folder) (message "Save this note first, or add a Library folder, so ~a can be created." file)]
    [((confirm-create-wiki-note) name folder)
     (define p (build-path folder (string-append file ".md")))
     (with-handlers ([exn:fail? (lambda (e) (message "Could not create ~a: ~a" file (exn-message e)))])
       (unless (file-exists? p) (display-to-file (string-append "# " name "\n") p))
       (open-note! p))]
    [else (void)]))

;; ---- typing `[[` -----------------------------------------------------------------------------

;; `at`: the position just after the two brackets. Offers every Markdown note in the Library; the
;; picker's own box narrows them as more is typed. Nothing happens when the caret has moved on,
;; the index is not ready, or the Library has no notes.
(define (offer-wiki-completions! b at)
  (when (and (eq? b (current-buffer)) (= (buffer-selection-start b) at) (library-index-ready?))
    (define notes (wiki-completions ""))
    (unless (null? notes)
      (define chosen ((choose-wiki-completion) notes))
      (define text (and chosen (wiki-insert-text chosen)))      ; one query, for the one note
      (when text
        (define closed? (and (<= (+ at 2) (buffer-length b))
                             (equal? (buffer-substring at (+ at 2) b) "]]")))
        (define s (if closed? text (string-append text "]]")))
        (replace-range! at at s b)
        (set-buffer-selection! (+ at (string-length s)) (+ at (string-length s)) b)))))

;; Is position `s` inside a `code span` on its line, or a fenced block? There `[[` is just text.
(define (in-code? b s)
  (define before (buffer-substring 0 s b))
  (define line (car (regexp-match #rx"[^\n]*$" before)))
  (or (odd? (length (regexp-match* #rx"`" line)))
      (odd? (length (regexp-match* #px"(?m:^ {0,3}(?:```|~~~))" before)))))

;; One `[` typed right after another `[` in a Markdown note. A paste, an undo or a load comes in
;; as a longer (or no) insertion, so it never opens the picker.
(define (on-text-edited b s old-end new-len)
  (when (and (= new-len 1) (= old-end s) (>= s 1)
             (eq? (send b get-mode) 'markdown-mode)
             (equal? (buffer-substring (sub1 s) (add1 s) b) "[[")
             (not (in-code? b s)))
    (queue-callback (lambda () (offer-wiki-completions! b (add1 s))) #f)))

(add-hook! 'text-edited on-text-edited)

;; A note in the engine runs 'text-changed after each edit, not 'text-edited (which says where; F4).
;; The same rule from what it does give: the note grew by exactly one character, and the caret is
;; just after `[[`. A paste of one `[` counts, as it does in text%.
(define engine-lengths (make-weak-hasheq))
(define (on-engine-text-changed b)
  (when (and (object? b) (eq? (send b get-mode) 'markdown-engine-mode) (text-engine-buffer? b))
    (define n (buffer-length b))
    (define before (hash-ref engine-lengths b #f))
    (hash-set! engine-lengths b n)
    (define-values (s e) (buffer-selection b))
    (when (and before (= n (add1 before)) (= s e) (>= s 2)
               (equal? (buffer-substring (- s 2) s b) "[[")
               (not (in-code? b (sub1 s))))
      (queue-callback (lambda () (offer-wiki-completions! b s)) #f))))

(add-hook! 'text-changed on-engine-text-changed)
