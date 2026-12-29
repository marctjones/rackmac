#lang racket/base
;; Asking the person about a part (docs/REDESIGN.md §3.4, docs/TRUST.md §10): what a prompt has to say, as data, and the one
;; way for the answer into the kernel's file. The prompt itself is the window's. Nothing of the part runs for any of it.
(require racket/list racket/match
         "ambient.rkt" "cell.rkt" "errors.rkt" "grant.rkt" "home.rkt" "invoker.rkt" "kernel-file.rkt" "live.rkt" "part.rkt" "provide.rkt" "registry.rkt" "service.rkt")
(provide (struct-out question) part-question source-question request-words answer-question! program-from-before
         approvals-now withdraw-approval! turn-off-part! turn-on-part! part-off? keep-provider! forget-provider! home-kernel-file)

;; part: its id. hash: of the content that is asked about. requests: what it asks for. before: which of these were approved for
;; other content of a part with this id, so that a prompt can show what is new.
(struct question (part path hash requests before) #:transparent #:sealed)

;; The question to ask before the part can be loaded, or #f when this very content was approved. Also for a part that asks for
;; nothing: a file that something else put there is not run unasked.
(define (part-question path)
  (source-question (home-kernel-file) (simplify-path (path->complete-path path)) (read-part-source path)))
(define (source-question f path source)
  (define hash (part-source-hash source))
  (define manifest (part-source-manifest source))
  (define id (part-manifest-id manifest))
  (define requests (remove-duplicates (requests-of manifest)))
  (define given (map asked-for (approved-before f id)))
  (and (not (kernel-file-approval f hash))
       (question id path hash requests (filter (lambda (q) (member q given)) requests))))

;; What was approved for any content of the part.
(define (approved-before f id) (append-map approval-grants (filter (lambda (a) (eq? (approval-part a) id)) (all-approvals f))))
;; The program that the person chose before for a request of this part's by name, as a string, or #f.
(define (program-from-before id q) (chosen-program q (approved-before (home-kernel-file) id)))

;; The person's answer: which of the requests the part is given. It is loaded with those, and a part that is loaded already is
;; not changed. A person who wants none of the part does not answer. A program that is asked for by name
;; is approved with its path. The answer takes the place of those about earlier contents of the
;; part, so that the list of approvals has each part once.
(define (answer-question! q approved)
  (only-kernel 'answer-question!)
  (when (safe-mode?) (raise-refused "answer-question!: in safe mode no part but the shipped ones is loaded or approved"))
  (for ([r (in-list approved)])
    (unless (and (approved-request? r) (member (asked-for r) (question-requests q))) (raise-arguments-error 'answer-question! "the part did not ask for it" "part" (question-part q) "request" r)))
  (define a (make-approval (question-hash q) (question-part q) approved))
  (define (earlier? old) (eq? (approval-part old) (question-part q)))
  (change-file! (lambda (f)
                  (kernel-file-approve (for/fold ([f f]) ([old (in-list (filter earlier? (all-approvals f)))]) (kernel-file-withdraw f (approval-hash old))) a)))
  a)

(define (approvals-now) (sort (all-approvals (home-kernel-file)) symbol<? #:key approval-part))
;; The part is asked about again before it is loaded the next time. In safe mode too: it is a way back.
(define (withdraw-approval! a)
  (only-kernel 'withdraw-approval!)
  (change-file! (lambda (f) (kernel-file-withdraw f (approval-hash a)))))

;; Ends the part, by its id, and leaves it out at every start until it is turned on again. Its approval stays. Not a shipped one:
;; that is brought back when nobody provides its service. In safe mode too. For a copy of a shipped part, that one is loaded first, and takes
;; back what the copy provided. Gives the changes made while the copy was on trial that no longer fit.
(define (turn-off-part! id)
  (only-kernel 'turn-off-part!)
  (define-values (shipped its)
    (partition (lambda (o) (eq? (owner-from o) 'shipped))
               (filter (lambda (o) (eq? (owner-id o) id)) (map entry-value (entries-of (current-registry) 'owner)))))
  (when (or (memq id '(kernel person))
            (and (pair? shipped) (null? its) (not (for/or ([a (in-list (all-approvals (home-kernel-file)))]) (eq? (approval-part a) id)))))
    (raise-refused "turn-off-part!: ~a is Rackmac's own" id))
  (define original (and (pair? its) (newest-entry (current-registry) 'shipped-part id)))
  (define refused (if original ((entry-value original)) '()))
  (define kept (if original (for/list ([e (in-list (entries-of (current-registry) 'service-slot))]
                                       #:when (and (service-slot-cell (entry-value e)) (let ([p (appointed-provider (entry-key e))]) (and p (eq? (owner-id p) id)))))
                              (entry-key e))
                   '()))
  (define (tied? service)   ; it goes with another that is still on trial
    (define leader (service-slot-follows (entry-value (newest-entry (current-registry) 'service-slot service))))
    (and leader (provider-on-trial? leader)))
  (for ([service (in-list kept)] #:when (and (provider-on-trial? service) (not (tied? service)))) (accept-provider! service))
  (change-file! (lambda (f) (for/fold ([f (kernel-file-turn-off f id)]) ([service (in-list kept)]) (kernel-file-provide f service #f))))
  (for-each unload! its)
  (bring-providers!)
  refused)
;; Whether the person or the kernel turned it off. It is loaded by whoever has the path (load-part-again!).
(define (turn-on-part! id)
  (turn-on! id)
  (change-file! (lambda (f) (kernel-file-turn-on f id))))
(define (part-off? id) (kernel-file-off? (home-kernel-file) id))

;; The person accepts the provider that a service has, which ends its trial, and only then is it written: until then a start has
;; the one from before (REDESIGN.md §3.12). This is the one place that writes a provider.
(define (keep-provider! service)
  (only-kernel 'keep-provider!)
  (when (safe-mode?) (raise-refused "keep-provider!: safe mode always has the shipped parts"))
  (define o (or (appointed-provider service) (raise-refused "nothing provides the service ~a yet" service)))
  (accept-provider! service)
  (change-file! (lambda (f) (kernel-file-provide f service (and (not (eq? (owner-from o) 'shipped)) (owner-id o))))))
;; The next start has the shipped part again. In safe mode too.
(define (forget-provider! service)
  (only-kernel 'forget-provider!)
  (change-file! (lambda (f) (kernel-file-provide f service #f))))

(define (only-kernel who) (when (held? (current-owner)) (raise-refused "~a: ~a may not" who (owner-id (current-owner)))))

;; ---- the file ------------------------------------------------------------------------------------

(define (kernel-file-path) (home-file (or (current-home) (raise-refused "set-kernel-home! has not said where the kernel's file is"))))
(define (home-kernel-file)
  (define-values (f _problem) (read-kernel-file (kernel-file-path)))
  f)

;; By one thread of the kernel's at a time, which goes on when whoever asked is ended.
(define changing (make-semaphore 1))
(define (change-file! f)
  (define path (kernel-file-path))
  (define outcome (make-channel))
  (define asker (current-thread))
  (define (change)
    (with-handlers ([exn:fail? values])
      (define-values (old _problem) (read-kernel-file path))
      (write-kernel-file! path (f old))))
  (call-in-kernel
   (lambda ()
     (thread (lambda ()
               (define result (call-with-semaphore changing change))
               (sync (channel-put-evt outcome result) (thread-dead-evt asker))))))
  (define result (channel-get outcome))
  (when (exn? result) (raise result))
  (void))

;; ---- in words ------------------------------------------------------------------------------------

;; What saying yes to a request allows, for the person: also what is not the point of it, since it is all they are told. SECURITY.md, "What a part is allowed", says the same.
(define (request-words q)
  (define (named n) (format "~a ~a" (car n) (cadr n)))
  (define (reads mode) (if (eq? mode 'read) "Read" "Read, change and delete"))
  (match q
    [(list 'file path mode) (format "~a the file ~a" (reads mode) path)]
    [(list 'folder path mode) (format "~a everything in the folder ~a" (reads mode) path)]
    [(list 'network host port) (format "Connect to ~a (port ~a) and send it anything it can see" host port)]
    [(or (list 'program (? written-path path)) (list 'program _ path)) (format "Run the program ~a, which can do all that you can" path)]
    [(list 'program name) (format "Run the program ~a that you point to, which can do all that you can" name)]
    [(list 'environment name) (format "Read the environment variable ~a" name)]
    ['(clipboard-read) "Read what you copy in any program, at any time"]
    ['(open-with-system) "Open links and files in other programs. A link can carry what the part knows to a website"]
    ['(documents titles) "See the names of your open documents"]
    ['(documents read) "Read every open document and your settings, and change how documents look and what keys type in them"]
    ['(documents change) "Read and change every open document and your settings"]
    ['(notes tasks) "Read the files of its own kinds in your folders of notes, and change them when you change a task in Today, capture one, or move or archive a heading. See the tasks, headings and properties in all your notes, and tick tasks off"]
    ['(notes names) "See the names of your notes and of the headings in them, and whether a file is beside an open document"]
    ['(provide documents) "Keep all your open documents, and read and change them. A fault in it can damage them; the copy from before stays until you accept it"]
    ['(provide history) "Keep all that you can undo, and decide what Undo changes. The copy from before stays until you accept it"]
    ['(provide settings) "Keep all your settings, and read and change them. The copy from before stays until you accept it"]
    ['(provide files) "Open and save your files. It sees all that is in them, and what it gives is what is saved"]
    [(list 'provide name) (format "Stand in for the ~a. It sees all that the ~a is given, and its answers are used" name name)]
    [(list 'replace (list 'part name)) (format "Take the place of Rackmac's own part \u201c~a\u201d. All that Rackmac's own is trusted with, it is trusted with" name)]
    [(list 'replace (list 'key-binding key)) (format "Use the key ~a, which another command has too" key)]
    [(list 'replace (list 'setting name)) (format "Give the setting ~a another value" name)]
    [(list 'replace n) (format "Replace the ~a" (named n))]
    [(list 'wrap (list 'hook name)) (format "Hear all that the hook ~a is told" name)]
    [(list 'wrap (list 'function (app function-key-parts (list part file name))))
     (format "Step in before and after \u201c~a\u201d, in ~a of the part \u201c~a\u201d. It sees what that is given, and can change or stop it" name file part)]
    [(list 'wrap n) (format "Step in before and after the ~a. It sees what that is given, and can change or stop it" (named n))]
    ['(call (service settings)) "Read and change your settings"]
    ['(call (service versions)) "Read your open documents and their earlier versions, and give those names"]
    ['(call (service assistant)) "Read your conversation with the assistant, and ask its model anything, also with what is in your documents. The model may be on another computer"]
    ;; they paste from code too, and a part reads the document that its own command was used in
    [(list 'call (list 'command (or 'paste-as-markdown 'paste-formatted 'paste-with-formatting)))
     "Paste what you copied in any program into your document, at any time, and read it there"]
    [(list 'call (list 'setting name)) (format "Read the setting ~a" name)]
    [(list 'call n) (format "Use the ~a" (named n))]
    ['(view data) "Show a panel of its own"]
    ['(view elements) (string-append "Draw its own controls. They can cover the rest of the window, take over the keyboard, get what you paste, and replace what you copied. "
                                   "They can also make the window hang, and Stop cannot end that")]
    ['(observe-input) "See everything you type"]
    ['(full) "Full access. It can do all that you can on this computer, also read, delete and send your files. Rackmac cannot hold this part to its list"]))
