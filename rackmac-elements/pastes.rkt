#lang racket/base
;; Who may have what is on the clipboard put into an element (#1063). Rally asks before it reads the clipboard for a paste. The person's own Paste goes wherever the person is,
;; also into a part's field. Any other, such as one that a part's code sets off, goes into what a part made only when that part has the grant (clipboard-read).
;; Reading the clipboard without a paste is not in the libraries for parts at all.
(require racket/contract/base
         (only-in "../rally/rally/element.rkt" element-ancestors element-inputs inputs-arguments inputs? set-paste-check!)
         (only-in "../rally/rally/editor.rkt" text-view-run! text-view?)
         (only-in "../rackmac-kernel/main.rkt" current-owner) "owners.rkt")
(provide
 (contract-out
  ;; Paste as the person asked for it, for Rackmac's own Paste, which looks first at what there is (arrivals.rkt).
  [paste-for-the-person! (-> text-view? any)]
  ;; Remembers that the part that runs made these inputs, and gives them back.
  [note-maker! (-> inputs? inputs?)]))

;; An element made of a part's inputs has the owner of whoever shows it (rally #645): so who made them is kept here. Rally makes them anew with a key, and
;; keeps their arguments then.
(define makers (make-weak-hasheq))
(define (note-maker! i)
  (define part (current-owner))
  (hash-set! makers i part)
  (define arguments (inputs-arguments i))
  (unless (hash-empty? arguments) (hash-set! makers arguments part))
  i)
(define (maker-of i) (or (hash-ref makers i #f) (hash-ref makers (inputs-arguments i) #f)))

(define asked-for #f)      ; the text that the person's Paste goes into now, or #f
(define (paste-for-the-person! text)
  (dynamic-wind (lambda () (set! asked-for text))
                (lambda () (text-view-run! text 'paste))
                (lambda () (set! asked-for #f))))

(define (may-paste? el who)
  (or (eq? who 'person)
      (eq? el asked-for)
      (let* ([around (cons el (element-ancestors el))]
             [made-of (for*/list ([e (in-list around)] [i (in-value (element-inputs e))] #:when i) (maker-of i))]
             [parts (append (filter values (map element-part around)) made-of)])
        ;; #f among them: inputs that nobody is known to have made, in a part's view
        (or (not (ormap values parts))
            (for/and ([p (in-list parts)]) (and p (part-may? p '(clipboard-read))))))))
(set-paste-check! may-paste?)
