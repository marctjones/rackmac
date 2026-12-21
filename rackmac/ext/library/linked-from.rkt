#lang racket/base
;; The Linked From section (#305 backlinks-panel; the old UI design §2.5 (git history) "Backlinks"): under the
;; Outline, the notes that link to the open one -- a row per linking line -- and below them the
;; notes that mention its title without linking ("Unlinked mentions"). The data comes from the
;; Library index (index.rkt: `library-index-links-to`, and a phrase search for mentions); this
;; module turns it into rows (rows.rkt) for the sidebar's list (ui/sidebar.rkt, like the Outline)
;; and says what a row does: open that note at that line, or at the mention.
;;
;; "Live after save": library/sidebar.rkt rebuilds the section on 'library-index-changed, which
;; the index runs once its worker has committed a save, and when the open document changes.
(require racket/class "../../buffer-api.rkt"
         racket/list racket/string racket/path
         "index.rkt" "rows.rkt" "../../editor.rkt" "../../document-view.rkt")
(provide linked-from-rows linked-from-mentions open-linked! empty-linked-from-text
         (struct-out link-ref) (struct-out mention-ref))

(define empty-linked-from-text "No notes link here yet.")

;; The data of a row: the note to open, and where in it.
(struct link-ref (path pos) #:transparent)               ; a linking line: a 0-based offset
(struct mention-ref (path title) #:transparent)          ; a mention: the words to find

(define (note-label path title)
  (if (string=? title "") (path->string (file-name-from-path path)) title))

(define (clip s n) (if (> (string-length s) n) (string-append (substring s 0 (- n 1)) "…") s))

;; Notes that say `title` in their text but link to `path` in no way, as (path . title-of-note).
;; Short titles ("A", "To do") would match everywhere, so a title needs three letters.
(define (linked-from-mentions path title linking-paths #:index [idx (current-library-index)] #:limit [limit 20])
  (cond
    [(< (string-length (string-trim title)) 3) '()]
    [else
     (for/list ([h (in-list (library-index-search title #:phrase? #t #:limit (+ limit 5) #:index idx))]
                #:unless (or (equal? (index-hit-path h) path) (member (index-hit-path h) linking-paths)))
       (cons (index-hit-path h) (index-hit-title h)))]))

;; The rows for the note at `path` (a path string), or '() when it is not in the index.
;; Linking notes first, one row per link: "Note title: the line it is on"; then the mentions under
;; their own unselectable heading.
(define (linked-from-rows path #:index [idx (current-library-index)])
  (define me (and path (library-index-note path #:index idx)))
  (cond
    [(not me) (list (empty-outline-row empty-linked-from-text))]
    [else
     (define links (library-index-links-to path #:index idx))
     (define linking (remove-duplicates (map index-link-path links)))
     (define titles (for/hash ([p (in-list linking)])
                      (values p (let ([n (library-index-note p #:index idx)]) (if n (index-note-title n) "")))))
     (define link-rows
       (for/list ([l (in-list links)])
         (heading-row 1 (clip (format "~a: ~a" (note-label (index-link-path l) (hash-ref titles (index-link-path l) ""))
                                      (index-link-context l))
                              140)
                      (link-ref (index-link-path l) (index-link-pos l)))))
     (define mentions (linked-from-mentions path (index-note-title me) linking #:index idx))
     (append
      (if (null? link-rows) (list (empty-outline-row empty-linked-from-text)) link-rows)
      (if (null? mentions)
          '()
          (cons (outline-row 1 "Unlinked mentions" #f #f #f)
                (for/list ([m (in-list mentions)])
                  (heading-row 2 (note-label (car m) (cdr m)) (mention-ref (car m) (cdr m)))))))]))

;; Opens the note of a row and puts the caret at the link (or at the first mention of `title`).
(define (open-linked! data)
  (define path (if (link-ref? data) (link-ref-path data) (mention-ref-path data)))
  (define b (open-file! path))
  (when b (open-linked-at! b data)))
(define (open-linked-at! b data)
  (set-current-buffer! b)
  (define pos
    (cond
      [(not (text-buffer? b)) 0]
      [(link-ref? data) (min (link-ref-pos data) (buffer-length b))]
      [else
       (define text (buffer-substring 0 (buffer-length b) b))
       (define m (regexp-match-positions (regexp (string-append "(?i:" (regexp-quote (mention-ref-title data)) ")")) text))
       (if m (caar m) 0)]))
  (when (text-buffer? b) (set-buffer-selection! pos pos b)))
