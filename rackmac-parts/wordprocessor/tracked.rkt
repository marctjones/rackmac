#lang rackmac/part
;; Tracked changes in a .docx document's text (rackmac-docx/text.rkt): 'inserted and 'deleted say who and when, and 'word-tracking on all of the text
;; that further ones are to be tracked. 'word-was and 'word-paragraph-was say it of formatting, with what was there before. What typing becomes then,
;; for typing.rkt, and what is said of formatting, for format.rkt. Accepting and rejecting are in change-commands.rkt.
;;
;; As in Word, what is deleted stays and is struck through, but for what the same person had put in, which goes. What is typed in the place of other
;; words comes after them.
(require racket/list rackmac/text)
(provide tracking? tracking-forced? tracked-as other-format need-record! tracked-edits moved-place outside letters letters-marked paragraph-properties of-first-line paragraph-says next-record)

(define (size document) (rope-length (document-text document)))
;; The last break is always there.
(define (tracking? document) (and (said-of-all document 'word-tracking) #t))
;; The document's author restricted it to tracked changes. For a person who follows that, tracking cannot be turned off, nor a change be answered, as in Word.
(define (tracking-forced? ctx) (and (context-setting ctx 'documents.follow-restrictions) (eq? (said-of-all (context-value ctx) 'word-tracking) 'always)))
;; `new`, with tracking on or off as it is in `document`: a file that is restricted to tracked changes always says that they are tracked.
(define (tracked-as document new)
  (define-values (before after) (values (said-of-all document 'word-tracking) (said-of-all new 'word-tracking)))
  (define range (list 0 (size new) 'word-tracking))
  (cond [(or (equal? before after) (zero? (size new))) new]
        [else (define-values (same _inverse)
                (change-apply (if before (text-change new '() #:set (list (append range (list before)))) (text-change new '() #:remove (list range))) new))
              same]))
(define (said-of-all document key)
  (define n (size document))
  (and (> n 0) (hash-ref (property-set-at (document-properties document) (sub1 n)) key #f)))
;; 'odt, 'rtf, or #f for a .docx document. A file in another format has records of what was inserted and deleted, but none of how something looked before, or of rows and columns.
(define (other-format document) (said-of-all document 'word-other-format))
(define (need-record! document) (case (other-format document)
    [(odt) (error "This cannot be tracked in an OpenDocument text. Turn off Track Changes to do it.")]
    [(rtf) (error "This cannot be tracked in an .rtf file. Turn off Track Changes to do it.")]
    [else (void)]))

;; Where a place comes to be: what begins there goes after what is put in there.
(define (moved-place edits place)
  (for/fold ([at place]) ([e (in-list edits)] #:when (<= (second e) place)) (+ at (string-length (third e)) (- (first e) (second e)))))

;; What of from..to is in none of these, (cons from to) each, in any order.
(define (outside from to stretches)
  (define-values (left at)
    (for/fold ([left '()] [at from]) ([s (in-list (sort stretches < #:key car))] #:when (and (> (cdr s) at) (< (car s) to)))
      (values (if (< at (car s)) (cons (cons at (car s)) left) left) (cdr s))))
  (reverse (if (< at to) (cons (cons at to) left) left)))

;; edits: those that could be made if nothing were tracked, in order. -> the ones to make, and what to set in the text that they give.
(define (tracked-edits document edits me time)
  (define properties (document-properties document))
  (define n (size document))
  (define (mine at key)          ; what a place says of a change of the person's own, or #f
    (define v (and (<= 0 at) (< at n) (hash-ref (property-set-at properties at) key #f)))
    (and v (equal? (first v) me) v))
  ;; (list from to what) each: 'before for what was deleted already, 'own or 'other
  (define (stretches from to)
    (define its (filter (lambda (p) (memq (third p) '(inserted deleted))) (property-set-in properties from to)))
    (define edges
      (sort (remove-duplicates (append (list from to) (filter (lambda (at) (< from at to)) (append (map first its) (map second its))))) <))
    (for/list ([a (in-list edges)] [b (in-list (rest edges))])
      (define said (property-set-at properties a))
      (list a b (cond [(hash-has-key? said 'deleted) 'before] [(mine a 'inserted) 'own] [else 'other]))))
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

;; ---- formatting -----------------------------------------------------------------------------------------

(define letters '(bold italic underline strike word-font word-size word-color word-highlight word-caps word-position word-hidden))
(define paragraph-properties
  '(word-style align indent-start indent-end indent-first space-before space-after list-level word-number word-shading word-borders word-line-spacing word-tabs
    word-spacing))
;; Those that the first line's break says, where a paragraph has several lines.
(define of-first-line '(list-level indent-first space-before))

;; What stands after a change of formatting, #f for nothing: `record` stood there, and `now` becomes `after`, each a hash. As in Word it is kept what
;; was there before the first change of the same person, and what is as it was then is no change any more.
(define (next-record record now after keys me time)
  (define own (and record (equal? (first record) me) record))
  (define (was key) (let ([old (and own (assq key (third own)))]) (if old (cdr old) (hash-ref now key #f))))
  (define changed (for/list ([key (in-list keys)] #:unless (equal? (was key) (hash-ref after key #f))) (cons key (was key))))
  (cond [(for/and ([key (in-list keys)]) (equal? (hash-ref now key #f) (hash-ref after key #f))) record]
        [(null? changed) #f]
        [else (list me (if own (second own) time) changed)]))

;; What to set and to take away beside a change of the letters of these stretches, (from . to) each. after: what a place says -> what it will.
(define (letters-marked document stretches after me time)
  (define properties (document-properties document))
  (for*/fold ([sets '()] [removals '()]) ([s (in-list stretches)] [part (in-list (evenly properties (car s) (cdr s) (list* 'word-was 'inserted letters)))])
    (define-values (from to) (values (car part) (cdr part)))
    (define said (property-set-at properties from))
    (define record (hash-ref said 'word-was #f))
    (define next (next-record record said (after said) letters me time))
    (define by (hash-ref said 'inserted #f))
    (cond [(or (equal? next record) (and by (equal? (first by) me))) (values sets removals)]
          [else (values (if next (cons (list from to 'word-was next) sets) sets)
                        (list* (list from to 'word-was) (list from to 'word-restored) removals))])))
;; from..to in stretches in each of which none of these keys changes.
(define (evenly properties from to keys)
  (define its (filter (lambda (p) (memq (third p) keys)) (property-set-in properties from to)))
  (define edges (sort (remove-duplicates (append (list from to) (filter (lambda (at) (< from at to)) (append (map first its) (map second its))))) <))
  (map cons (drop-right edges 1) (rest edges)))

;; A paragraph's properties by what its places say. A number is the list and the level, without the label. value: key -> its value or #f
(define (paragraph-says value)
  (for*/hash ([key (in-list paragraph-properties)] [v (in-value (value key))] #:when v) (values key (if (eq? key 'word-number) (take v 2) v))))
