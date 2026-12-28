#lang racket/base
;; The person's own parts as they stand (docs/KERNEL.md §9.6): the folders below `parts` in Rackmac's folder, what the kernel says of each, and
;; the parts and providers there are to choose from. No window; everything here is asked and done on the interface thread.
(require racket/contract/base racket/file racket/list racket/path
         (only-in "../rally/rally/platform/paths.rkt" app-dirs-cache app-dirs-config app-dirs-data app-dirs? app-paths)
         "../rackmac-kernel/main.rkt" "error-place.rkt" "files.rkt" "recovery.rkt" "settings.rkt" "start.rkt")

(define state/c (or/c 'on 'changed 'off 'stopped 'not-allowed 'failed 'safe-mode))
(provide
 (contract-out
  [every-part string?]                                             ; what a part can do that was given nothing, for the person
  [folders (-> app-dirs?)]
  [parts-folder (-> path?)]
  ;; state: 'changed is on, with files that are other than when it was allowed; 'off was turned off by the person, 'stopped by the kernel because it
  ;; failed too often; 'failed did not load. requests: what it may do, or asks to. problem: the last thing that went wrong, or #f.
  ;; place: the file and the line where that was, or #f.
  ;; copy: for a copy of a part of Rackmac's own, whether that one is still as it was then: 'current or 'older. Else #f, or the names of the definitions that are the
  ;; person's, for one that is Rackmac's own but for these.
  [struct own-part ([id symbol?] [path path?] [state state/c] [requests (listof known/c)] [problem (or/c #f string?)] [place (or/c #f (cons/c path? exact-positive-integer?))] [copy (or/c #f 'current 'older (listof symbol?))])]
  [own-parts (-> (listof own-part?))]
  [shipped-parts (-> (listof symbol?))]                            ; Rackmac's own, also those that a copy is used for
  [free-folder (-> string? path?)]                                 ; one in the parts folder that is not there yet, with that name or a number after it
  [part-of-file (-> path-string? (or/c #f path?))]                 ; the folder of the person's part that the file is in
  [approval-for (-> path-string? (or/c #f approval?))]             ; of what the part's files say now
  [stray-approvals (-> (listof approval?))]                        ; of parts that are in the folder no more
  [withdraw! (-> symbol? void?)]
  ;; A service that a part of the person's offers. offers: the ids of those parts. chosen: the one that provides it, or #f for Rackmac's own.
  [struct replaceable ([service symbol?] [doc string?] [offers (listof symbol?)] [chosen (or/c #f symbol?)] [trial? boolean?])]
  [replaceables (-> (listof replaceable?))]
  [choose-provider! (-> symbol? (or/c #f symbol?) void?)]
  [keep-choice! (-> symbol? void?)]
  ;; Runs what may put a service on trial, with the unsaved work copied as it was before.
  [call-with-copies-from-before (-> (-> any) any)]
  [go-back! (-> symbol? (listof refused-call?))]))                 ; to Rackmac's own; gives the changes that no longer fit

(define known/c request?)
(struct own-part (id path state requests problem place copy) #:transparent)
(struct replaceable (service doc offers chosen trial?) #:transparent)

(define every-part
  "Every part can add commands, menu items, toolbar buttons and a panel of its own, and sees the document in front.")

(define (folders) (app-paths application-name))
(define (parts-folder) (simple-form-path (build-path (app-dirs-config (folders)) "parts")))

(define (free-folder name)
  (let try ([n 1])
    (define folder (build-path (parts-folder) (if (= n 1) name (format "~a-~a" name n))))
    (if (or (directory-exists? folder) (file-exists? folder)) (try (add1 n)) folder)))

;; ---- the parts --------------------------------------------------------------------------------------

(define (loaded-from path) (findf (lambda (o) (equal? (owner-source o) path)) (loaded-owners)))
(define (shipped-parts) (sort (map entry-key (registry-entries 'shipped-part)) symbol<?))
;; Whether it is a copy of one of these, which has its name.
(define (copy? o) (and (persons? o) (memq (owner-id o) (shipped-parts)) #t))

(define (own-parts)
  (define approvals (approvals-now))
  (for/list ([path (in-list (parts-in (parts-folder)))]) (standing path approvals)))

(define (standing path approvals)
  (define owner (loaded-from path))
  (define-values (manifest hash)
    (with-handlers ([exn:fail? (lambda (e) (values (exn-message e) #f))]) (read-part-manifest path)))
  (cond
    [(string? manifest)
     (define id (if owner (owner-id owner) (string->symbol (path->string (file-name-from-path path)))))
     (own-part id path (if owner 'changed 'failed) (if owner (owner-requests owner) '()) manifest #f #f)]
    [else
     (define id (part-manifest-id manifest))
     (define approval (findf (lambda (a) (equal? (approval-hash a) hash)) approvals))
     (define state
       (cond [owner (if approval 'on 'changed)]
             [(safe-mode?) 'safe-mode]
             [(part-off? id) 'off]
             [(or (turned-off? id) (let ([r (last-problem owner id path)]) (and r (eq? (report-detail r) 'turned-off)))) 'stopped]
             [approval 'failed]
             [else 'not-allowed]))
     (define problem (last-problem owner id path))
     (own-part id path state
               (cond [owner (filter (lambda (q) (not (equal? q '(view data)))) (owner-requests owner))]
                     [approval (approval-grants approval)]
                     [else (asked-by manifest)])
               (and problem (report-message problem))
               (and problem (report-place problem))
               (copy-standing manifest))]))

(define (copy-standing manifest)
  (define copied (part-manifest-copy-of manifest))
  (define original (build-path shipped-folder (symbol->string (part-manifest-id manifest))))
  (define changes (part-manifest-changes manifest))
  (cond
    [changes (map second changes)]
    [copied
     (define-values (_manifest now) (if (directory-exists? original) (read-part-manifest original) (values #f #f)))
     (if (equal? copied now) 'current 'older)]
    [else #f]))

(define (asked-by manifest)
  (append (for/list ([p (in-list (part-manifest-provides manifest))]) (list 'provide (second p))) (part-manifest-needs manifest)))

;; Of the copy that is loaded, or of the last try when none is.
(define (last-problem owner id path)
  (findf (lambda (r)
             (and (memq (report-level r) '(error load-failed))
                  (if owner (eq? (report-owner r) owner)
                      (or (and (eq? (owner-id (report-owner r)) id) (not (eq? (owner-from (report-owner r)) 'shipped))) (equal? (report-subject r) path)))))
           (recent-reports 200)))

(define (part-of-file file)
  (define steps (explode-path (find-relative-path (parts-folder) (simple-form-path file))))
  (define name (first steps))
  (define folder (and (path? name) (pair? (rest steps)) (build-path (parts-folder) name)))
  (and folder (file-exists? (build-path folder "part.rktd")) folder))

;; ---- approvals --------------------------------------------------------------------------------------

(define (approval-for path)
  (define-values (_manifest hash) (read-part-manifest path))
  (findf (lambda (a) (equal? (approval-hash a) hash)) (approvals-now)))

(define (stray-approvals)
  (define here (map own-part-id (own-parts)))
  (filter (lambda (a) (not (memq (approval-part a) here))) (approvals-now)))

;; The part is ended, and asks again before it is loaded the next time.
(define (withdraw! id)
  (for ([a (in-list (approvals-now))] #:when (eq? (approval-part a) id)) (withdraw-approval! a))
  (for ([o (in-list (loaded-owners))] #:when (and (eq? (owner-id o) id) (eq? (owner-from o) 'person)))
    (cond [(copy? o) (void (turn-off-part! id))   ; which has Rackmac's own back first
                     (turn-on-part! id)]
          [else (unload-owner! o)])))

;; ---- who provides a service --------------------------------------------------------------------------

(define (has-cell? slot) (and (service-slot-cell slot) #t))
(define (slot-named service) (entry-value (registry-lookup 'service-slot service)))
(define (choice-setting service) (string->symbol (format "services.~a" service)))
(define (persons? o) (and o (memq (owner-from o) '(person installed)) #t))

(define (replaceables)
  (for*/list ([e (in-list (sort (registry-entries 'service-slot) symbol<? #:key entry-key))]
              [service (in-value (entry-key e))]
              [offers (in-value (remove-duplicates (for/list ([o (in-list (registry-entries 'service service))]
                                                                #:when (and (persons? (entry-owner o)) (or (has-cell? (entry-value e)) (not (copy? (entry-owner o))))))
                                                     (owner-id (entry-owner o)))))]
              #:unless (null? offers))
    (define cell? (has-cell? (entry-value e)))
    (define chosen
      (cond [cell? (let ([o (appointed-provider service)]) (and (persons? o) (owner-id o)))]
            [else (let ([wanted (setting-now (choice-setting service))]) (and (memq wanted offers) wanted))]))
    (replaceable service (service-slot-doc (entry-value e)) offers chosen (and cell? (provider-on-trial? service)))))

;; A service whose value the kernel keeps, such as the documents, has its new provider on trial until keep-choice! or go-back!. So long
;; the disk has the unsaved work as it was before (recovery.rkt).
(define (choose-provider! service id)
  (cond
    [(not (has-cell? (slot-named service)))
     (if id (set-setting! (choice-setting service) id) (reset-settings! (list (choice-setting service))))]
    [id (define o (findf (lambda (o) (and (eq? (owner-id o) id) (persons? o))) (loaded-owners)))
        (call-with-copies-from-before (lambda () (appoint-provider! o service)))]
    [(or (provider-on-trial? service) (copy? (appointed-provider service))) (void (go-back! service))]
    [else (appoint-provider! (shipped-provider service) service #:on-trial? #f)
          (forget-provider! service)]))
(define (call-with-copies-from-before thunk)
  (keep-copies-from-before!)
  (dynamic-wind void thunk drop-copies-after-trials!))
(define (drop-copies-after-trials!)
  (unless (for/or ([e (in-list (registry-entries 'service-slot))]) (and (has-cell? (entry-value e)) (provider-on-trial? (entry-key e))))
    (drop-copies-from-before!)))
(define (keep-choice! service)
  (keep-provider! service)
  (drop-copies-after-trials!))
(define (go-back! service)
  (define now (appointed-provider service))
  (begin0 (cond [(copy? now) (turn-off-part! (owner-id now))]
                [else (begin0 (restore-provider! (shipped-provider service) service)
                              (accept-provider! service)
                              (forget-provider! service))])
          (drop-copies-after-trials!)))
(define (shipped-provider service)
  (define e (findf (lambda (e) (eq? (owner-from (entry-owner e)) 'shipped)) (registry-entries 'service service)))
  (if e (entry-owner e) (raise-arguments-error 'parts "Rackmac's own part for this is not loaded" "service" service)))
