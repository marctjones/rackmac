#lang racket/base
;; Another part in the place of the documents or the history, which raises, hangs or does it wrong, and going back from it (rackmac #938, #941,
;; #947): the texts and Undo are then what Rackmac's own part would have made of the same calls. Such a part is Rackmac's own with one line more.
(require rackunit racket/file racket/list racket/match racket/runtime-path racket/string rackcheck "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/tests/made-part.rkt"
         "../../rackmac-kernel/tests/support.rkt" "../../rackmac-kernel/part/documents.rkt" (only-in "../../rackmac-kernel/part/text.rkt" text-change))

(define-runtime-path shipped "..")
(define elsewhere (make-temporary-directory "other-parts-~a"))
(void (plumber-add-flush! (current-plumber) (lambda (_) (delete-directory/files elsewhere #:must-exist? #f))))

;; The shipped part of that name as another one, id, with `after` for `before` in its main.rkt.
(define (load-changed! name id before after #:limits [its-limits quiet-limits])
  (define at (build-path elsewhere (symbol->string id)))
  (copy-directory/files (build-path shipped (symbol->string name)) at)
  (delete-directory/files (build-path at "compiled") #:must-exist? #f)
  (define (put! file from to)
    (define old (file->string (build-path at file)))
    (define new (string-replace old from to))
    (when (equal? old new) (error 'load-changed! "~a is not as this test expects" file))
    (display-to-file new (build-path at file) #:exists 'truncate))
  (put! "part.rktd" (format "(id ~a)" name) (format "(id ~a)" id))
  (put! "main.rkt" before after)
  (put! "main.rkt" "rackmac/documents" "rackmac/documents rackmac/text")
  (when (eq? name 'history) (put! "part.rktd" "(needs " "(needs (replace (command undo)) (replace (command redo)) "))
  (define-values (manifest hash) (read-part-manifest at))
  (load-part! at #:limits its-limits #:approval (make-approval hash id (cons (list 'provide name) (part-manifest-needs manifest)))))

(define loop "(let loop () (loop))")
;; Fails at an edit with one of these labels, and at the undo of one with the label "hang undo".
(define (load-documents! id #:limits [its-limits quiet-limits])
  (load-changed! 'documents id #:limits its-limits
                 "(define (commit-all edits)"
                 (string-append "(define (commit-all given)\n"
                                "    (define note (edit-note (first given)))\n"
                                "    (define edit? (not (hash-ref note 'purpose #f)))\n"      ; an undo has the label of what it undoes
                                "    (define label (and edit? (hash-ref note 'label #f)))\n"
                                "    (when (or (equal? label \"hang\") (and (not edit?) (equal? (hash-ref note 'label #f) \"hang undo\"))) " loop ")\n"
                                "    (when (equal? label \"raise\") (error \"it fails\"))\n"
                                "    (define (wrong e) (edit (edit-document e) (edit-base e) (text-change (snapshot-value (read-one (number-of (edit-document e)))) '((0 0 \"WRONG \"))) (edit-note e)))\n"
                                "    (define edits (if (equal? label \"wrong\") (map wrong given) given))")))
(define (load-history! id #:limits [its-limits quiet-limits])
  (load-changed! 'history id #:limits its-limits
                 "(define (hear c)"
                 (string-append "(define (hear c)\n"
                                "    (define label (and (not (hash-ref (commit-note c) 'purpose #f)) (hash-ref (commit-note c) 'label #f)))\n"
                                "    (when (equal? label \"hang\") " loop ")\n"
                                "    (when (equal? label \"raise\") (error \"it fails\"))\n"
                                "    (unless (equal? label \"wrong\") (hear-it c)))\n"
                                "  (define (hear-it c)")))

(define (labelled! d label s) (insert! d 0 s #:note (hasheq 'label label)))
(define (shipped-of service) (appointed-provider service))
(define own-documents (shipped-of 'documents))
(define own-history (shipped-of 'history))

;; ---- what an honest part would have given ------------------------------------------------------------

(struct call (base change note) #:transparent)
;; Does the steps in the document: 'undo, 'redo or a label, for an edit. Gives the calls that asked the documents for a change, also one that failed.
(define (do-steps! d steps)
  (define heard '())
  (define-values (listener _s)
    (with-owner 'listens (lambda () (register! 'change-listener 'listens (lambda (c) (when (= (commit-document c) d) (set! heard (cons c heard))))))))
  (define calls
    (for/list ([step (in-list steps)] [i (in-naturals)])
      (set! heard '())
      (define base (version-now d))
      (match step
        [(or 'undo 'redo)
         (if (eq? step 'undo) (undo! d) (redo! d))
         (and (pair? heard) (call base (commit-change (first heard)) (commit-note (first heard))))]
        [label
         (define change (text-change (snapshot-value (call-service 'documents 'read d)) (list (list 0 0 (format "~a " i)))))
         (define note (hasheq 'label label))
         (with-handlers ([exn:fail:kernel:owner? void]) (call-service 'documents 'commit-one d base change note))
         (call base change note)])))
  (unload listener)
  (filter values calls))
;; How many no longer fit.
(define (play! d calls)
  (for/sum ([c (in-list calls)])
    (with-handlers ([exn:fail? (lambda (_) 1)])
      (call-service 'documents 'commit-one d (call-base c) (call-change c) (call-note c))
      0)))
(define (check-alike d twin)
  (check-equal? (text-now d) (text-now twin))
  (check-equal? (undo-steps d) (undo-steps twin))
  (let loop ()
    (when (pair? (undo-steps twin))
      (undo! d)
      (undo! twin)
      (check-equal? (text-now d) (text-now twin))
      (loop)))
  (check-equal? (undo-steps d) '()))

(define gen:step (gen:frequency (list (cons 4 (gen:const "Edit")) (cons 2 (gen:const 'undo)) (cons 1 (gen:const 'redo)))))
(define gen:fault (gen:one-of '("raise" "hang" "wrong")))
;; before: steps while Rackmac's own is there; then the part, on trial, fails between two lots of others.
(define (check-going-back service own p)
  (define id (owner-id (part-owner p)))
  (check-property
   (make-config #:tests 40 #:deadline (+ (current-inexact-milliseconds) 60000))
   (property ([before (gen:list gen:step #:max-length 5)] [during (gen:list gen:step #:max-length 5)] [fault gen:fault] [after (gen:list gen:step #:max-length 5)])
     (define-values (d twin) (values (open! "start") (open! "start")))
     (do-steps! d before)
     (do-steps! twin before)
     (appoint-provider! (part-owner p) service)
     (define calls (do-steps! d (append during (list fault) after)))
     (define refused (restore-provider! own service))
     (accept-provider! service)
     (turn-on! id)              ; what was counted against it
     (check-equal? (length refused) (if (eq? service 'documents) (play! twin calls) (begin (play! twin calls) 0)))
     (check-alike d twin)
     (for-each close! (list d twin)))))

(test-case "after another part's documents failed in any way at any step, all is as if they had never been there"
  (define p (load-documents! 'any-documents))
  (check-going-back 'documents own-documents p)
  (end-part! p))
(test-case "and after another part's history did"
  (define p (load-history! 'any-history))
  (check-going-back 'history own-history p)
  (end-part! p))

(test-case "the two are not on trial at once, since going back could not tell them apart"
  (define-values (documents history) (values (load-documents! 'first-of-two) (load-history! 'second-of-two)))
  (define d (open! "text"))
  (appoint-provider! (part-owner documents) 'documents)
  (check-exn #rx"documents service is on trial" (lambda () (appoint-provider! (part-owner history) 'history)))
  (labelled! d "Edit" "a ")
  (restore-provider! own-documents 'documents)
  (accept-provider! 'documents)
  (appoint-provider! (part-owner history) 'history)
  (check-exn #rx"history service is on trial" (lambda () (appoint-provider! (part-owner documents) 'documents)))
  (check-false (provider-on-trial? 'settings) "which would have been tied to that trial")
  (labelled! d "Edit" "b ")
  (restore-provider! own-history 'history)
  (accept-provider! 'history)
  (check-equal? (undo-steps d) '("Edit" "Edit"))
  (for ([_ 2]) (undo! d))
  (check-equal? (text-now d) "text")
  (for-each end-part! (list documents history)))

;; ---- one that hangs three times ------------------------------------------------------------------------

(test-case "another part's documents that hang three times are turned off, and Rackmac's own has every document as it was"
  (define p (load-documents! 'hangs))
  (define d (open! "text"))
  (appoint-provider! (part-owner p) 'documents #:on-trial? #f)
  (labelled! d "Edit" "a ")
  (for ([_ 3]) (check-exn exn:fail:kernel:owner? (lambda () (labelled! d "hang" "hung "))))
  (check-true (turned-off? 'hangs))
  (check-equal? (text-now d) "a text")
  (check-equal? (owner-from (shipped-of 'documents)) 'shipped)
  (labelled! d "Edit" "still ")
  (check-equal? (text-now d) "still a text")
  (undo! d) (undo! d)
  (check-equal? (text-now d) "text"))

(test-case "a history that hangs in a key three times is turned off, and Rackmac's own takes back every key"
  (define p (load-history! 'hangs-too))
  (define d (open! "text"))
  (labelled! d "Edit" "a ")
  (appoint-provider! (part-owner p) 'history #:on-trial? #f)
  (for ([s '("b " "c " "d ")]) (labelled! d "hang" s))
  (check-equal? (text-now d) "d c b a text" "no key is lost")
  (check-true (turned-off? 'hangs-too))
  (check-true (eventually (lambda () (eq? (owner-from (or (shipped-of 'history) (part-owner p))) 'shipped))))
  (for ([was '("c b a text" "b a text" "a text" "text")])
    (undo! d)
    (check-equal? (text-now d) was)))

;; ---- Stop, and being killed ------------------------------------------------------------------------------

(define-command (say [label string-type] [s string-type]) #:title "Say" #:help "Types." (void (labelled! (context-document ctx) label s)))
(define (stopped name d . arguments)
  (define ctx (context-on d))
  (define result (make-channel))
  (void (thread (lambda () (channel-put result (run-command name ctx #:arguments arguments)))))
  (sleep 0.2)                                    ; it is in the part by then, or has not begun, which must be no different
  (stop!)
  (sync/timeout 30 result))
(test-case "Stop in a change, or in an undo, leaves the text from before it, and Undo goes on"
  (define p (load-documents! 'never-late #:limits (limits (* 64 1024 1024) 600000 600000 5000)))
  (define d (open! "text"))
  (appoint-provider! (part-owner p) 'documents #:on-trial? #f)
  (labelled! d "hang undo" "a ")
  (check-equal? (stopped 'say d "hang" "b ") 'stopped)
  (check-equal? (text-now d) "a text")
  (check-equal? (stopped 'undo d) 'stopped)
  (check-equal? (text-now d) "a text")
  (check-equal? (undo-steps d) '("hang undo"))
  (define own (part-owner (load-part! (simplify-path (build-path shipped "documents")))))
  (appoint-provider! own 'documents #:on-trial? #f)
  (undo! d)
  (check-equal? (text-now d) "text")
  (end-part! p))

(test-case "whoever goes back may be killed at any moment, and going back again is whole"
  (define own (shipped-of 'documents))
  (define p (load-documents! 'to-go-back))
  (for ([ms '(0 1 3 10 30)])
    (define d (open! ""))
    (appoint-provider! (part-owner p) 'documents)
    (for ([i 200]) (labelled! d "Edit" "x"))
    (define going (thread (lambda () (restore-provider! own 'documents))))
    (sleep (/ ms 1000))
    (kill-thread going)
    (check-equal? (restore-provider! own 'documents) '())
    (accept-provider! 'documents)
    (check-equal? (text-now d) (make-string 200 #\x))
    (check-equal? (length (undo-steps d)) 200)
    (close! d))
  (end-part! p))

;; ---- a kind whose part is gone ---------------------------------------------------------------------------

(test-case "a document of a kind whose part was ended keeps its value, and can be changed when the part is back"
  (define (load-counting!)
    (load-made! 'counting
                '(define (start _grants)
                   (register! 'document-kind 'count
                              (make-document-kind 'count #:empty 0 #:doc "A number." #:apply (lambda (n old) (values (+ old n) (- n))) #:present number->string
                                                  #:encode (lambda (n) (string->bytes/utf-8 (number->string n)))
                                                  #:decode (lambda (b) (string->number (bytes->string/utf-8 b)))))
                   (lambda (n) (kind-change 'count n)))))
  (define (kind) (entry-value (registry-lookup 'document-kind 'count)))
  (define (value d) ((document-kind-encode (kind)) (snapshot-value (call-service 'documents 'read d))))
  (define p (load-counting!))
  (define d (open! ((document-kind-decode (kind)) #"5") #:kind 'count))
  (call-service 'documents 'commit-one d 0 ((part-started p) 3) (hasheq))
  (end-part! p)
  (check-equal? (version-now d) 1)
  (check-exn exn:fail? (lambda () (undo! d)) "nobody knows how")
  (check-equal? (version-now d) 1)
  (define again (load-counting!))
  (check-equal? (value d) #"8")
  (call-service 'documents 'commit-one d 1 ((part-started again) 10) (hasheq))
  (check-equal? (value d) #"18")
  (undo! d)
  (undo! d)
  (check-equal? (value d) #"5")
  (end-part! again))
