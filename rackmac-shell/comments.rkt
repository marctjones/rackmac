#lang racket/base
;; What is said beside a document's text, in a panel: its comments, and the words of its footnotes. Choosing one puts the caret there.
;;
;; A kind of document has them when the registry says how to read them from a record, as for the outline (outline.rkt):
;;
;;   (register! 'text-notes 'word (lambda (record) (list (margin-note "A. Doe, 2026-10-02" "Is this realistic?" 120 "3") ...)) #:scope (in-kind 'word))
;;
;; It is asked after each change while the panel shows, so it reads what was computed in the background (derived.rkt).
(require racket/contract/base racket/list racket/string
         (only-in "../rally/editor.rkt" selection-cursor)
         "../rackmac-kernel/main.rkt" "entries.rkt" "panel.rkt" "workspace.rkt")
(provide go-to-note)

(define-registry-kind text-notes
  #:key symbol? #:value (-> document-record? (listof margin-note?))
  #:doc "What is said beside the text of a document, such as its comments, in order.")

(define (notes-of ctx)
  (define record (context-record ctx))
  (define readers (if record (resolve-every 'text-notes (context-scope ctx)) '()))
  (if (pair? readers) ((entry-value (first readers)) record) '()))

;; A row of a panel is one line, so the words are rows below their title.
(define line-length 44)
(define (rows ctx)
  (for/list ([n (in-list (notes-of ctx))] [i (in-naturals)])
    (panel-item i (list (margin-note-title n)) n
                (for/list ([line (in-list (wrapped (margin-note-words n)))] [j (in-naturals)]) (panel-item (cons i j) (list line) n '() #f))
                #t)))
(define (wrapped words)
  (define-values (lines last)
    (for/fold ([lines '()] [line ""]) ([word (in-list (string-split words))])
      (cond [(string=? line "") (values lines word)]
            [(<= (+ (string-length line) 1 (string-length word)) line-length) (values lines (string-append line " " word))]
            [else (values (cons line lines) word)])))
  (reverse (if (string=? last "") lines (cons last lines))))

(define-command (go-to-note [note margin-note-type #:from-subject])
  #:title "Go to Comment" #:help "Puts the caret at what the comment is about." #:applies (lambda (ctx) (and (context-view ctx) #t))
  (let ([w (context-workspace ctx)] [view (context-view ctx)])
    (arrange! (view-change view (with-view (view-of w view) #:selection (selection-cursor (margin-note-position note)))))))

;; Who the person is to others who get their documents: what stands at a comment or a tracked change that they make. Until they say it, the name that
;; they log in with.
(void (register! 'setting 'author.name
                 (make-setting-spec 'author.name string? (string->immutable-string (or (getenv "USER") (getenv "USERNAME") "Author"))
                                    #:doc "The name that stands at your comments and tracked changes.")))
(void (register! 'settings-item 'author.name
                 (settings-item "Your name" "Stands at the comments and tracked changes that you make, for others to see." "Comments" 35 'text)))

(void (register! 'panel 'comments
                 (panel "Comments" 'right rows #:type 'margin-note #:activate-on 'click #:empty "No comments or footnotes")))
