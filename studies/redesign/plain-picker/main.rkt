#lang rackmac/part
;; Another picker, to stand in for Rackmac's: described as data, so all it asks for is to be the picker. With the setting
;; services.picker at plain-picker it is the one that shows, and Rackmac's takes over when it fails.
(require rackmac/views rackmac/shell racket/string)
(provide start)

(define (start _grants) (provide-service! 'picker choose))
(define (choose request answer)
  (define typed "")
  (define (found)
    (define sought (string-foldcase typed))
    (for/list ([c (in-list (pick-request-candidates request))] #:when (string-contains? (string-foldcase (candidate-title c)) sought)) c))
  (described-view (pick-request-title request)
                  (lambda ()
                    (column/data #:gap 6 #:grow 1
                                 (field/data typed #:label (pick-request-prompt request) #:key 'typed #:on-change 'typed)
                                 (list/data (for/list ([c (in-list (found))]) (item (candidate-key c) (candidate-title c) #:detail (candidate-detail c)))
                                            #:key 'found #:grow 1 #:on-activate 'picked)))
                  #:on-event
                  (lambda (e)
                    (case (view-event-id e)
                      [(typed) (set! typed (view-event-value e))]
                      [(picked) (answer (for/first ([c (in-list (found))] #:when (eqv? (candidate-key c) (view-event-value e))) c))]))))
