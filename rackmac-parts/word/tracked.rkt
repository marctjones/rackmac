#lang rackmac/part
;; Tracked changes in a Word document's text (rackmac-docx/text.rkt): 'inserted and 'deleted say who and when, and 'word-tracking on all of the text
;; that further ones are to be tracked. What typing becomes then; typing.rkt asks. Accepting and rejecting are in change-commands.rkt.
;;
;; As in Word, what is deleted stays and is struck through, but for what the same person had put in, which goes. What is typed in the place of other
;; words comes after them. A field stays as it is.
(require racket/list rackmac/text)
(provide tracking? tracked-edits moved-place)

(define (size document) (rope-length (document-text document)))
;; The last break is always there.
(define (tracking? document)
  (define n (size document))
  (and (> n 0) (hash-ref (property-set-at (document-properties document) (sub1 n)) 'word-tracking #f)))

;; Where a place comes to be: what begins there goes after what is put in there.
(define (moved-place edits place)
  (for/fold ([at place]) ([e (in-list edits)] #:when (<= (second e) place)) (+ at (string-length (third e)) (- (first e) (second e)))))

;; edits: those that could be made if nothing were tracked, in order. -> the ones to make, and what to set in the text that they give.
(define (tracked-edits document edits me time)
  (define properties (document-properties document))
  (define n (size document))
  (define (mine at key)          ; what a place says of a change of the person's own, or #f
    (define v (and (<= 0 at) (< at n) (hash-ref (property-set-at properties at) key #f)))
    (and v (equal? (first v) me) v))
  ;; (list from to what) each: 'kept, 'before for what was deleted already, 'own or 'other
  (define (stretches from to)
    (define its (filter (lambda (p) (memq (third p) '(inserted deleted word-field))) (property-set-in properties from to)))
    (define edges
      (sort (remove-duplicates (append (list from to) (filter (lambda (at) (< from at to)) (append (map first its) (map second its))))) <))
    (for/list ([a (in-list edges)] [b (in-list (rest edges))])
      (define said (property-set-at properties a))
      (list a b (cond [(hash-has-key? said 'word-field) 'kept] [(hash-has-key? said 'deleted) 'before] [(mine a 'inserted) 'own] [else 'other]))))
  (define parts (append* (for/list ([e (in-list edits)] #:when (< (first e) (second e))) (stretches (first e) (second e)))))
  (define (of what) (filter (lambda (p) (eq? (third p) what)) parts))
  (define made
    (append*
     (for/list ([e (in-list edits)])
       (define-values (to string) (values (second e) (third e)))
       (define gone (for/list ([p (in-list (of 'own))] #:when (<= (first e) (first p) (second p) to)) (list (first p) (second p) "")))
       (cond [(string=? string "") gone]
             [(and (pair? gone) (= (second (last gone)) to)) (append (drop-right gone 1) (list (list (first (last gone)) to string)))]
             [else (append gone (list (list to to string)))]))))
  ;; a change that goes on from one of the person's own is that one still
  (define inserted
    (for/list ([(e i) (in-indexed made)] #:unless (string=? (third e) ""))
      (define at (moved-place (take made i) (first e)))
      ;; below the last paragraph it is that one's break that is new, or rejecting it would leave an empty one
      (define from (if (and (= (first e) n) (> n 0)) (sub1 at) at))
      (list from (+ from (string-length (third e))) 'inserted (or (mine (sub1 (first e)) 'inserted) (mine (second e) 'inserted) (list me time)))))
  (define (struck parts value)
    (for/list ([p (in-list parts)]) (let ([from (moved-place made (first p))]) (list from (+ from (- (second p) (first p))) 'deleted (value p)))))
  (define others (struck (of 'other) (lambda (p) (or (mine (sub1 (first p)) 'deleted) (mine (second p) 'deleted) (list me time)))))
  (values made
          (if (and (null? made) (null? others))
              ;; it was all deleted before. Said again, so that the caret goes over it
              (struck (of 'before) (lambda (p) (hash-ref (property-set-at properties (first p)) 'deleted)))
              (append inserted others))))
