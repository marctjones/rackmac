#lang racket/base
;; The question of a view (view-query.rkt) as choices in a form, and back, so that nobody has to know its words (rackmac #769). A question that says more than the choices can
;; is not read into them: question->form gives #f, and it is changed in words.
(require racket/contract/base racket/list racket/string)
(define kind/c (or/c 'tasks 'notes 'sections 'time))
(provide
 (contract-out
  ;; which: one of `whiches`. tag, person, place, words: as they were typed, "" for none; place is a note, or for notes a folder. group, sort: fields, "" for none. columns: "" for the usual.
  [struct form ([kind kind/c] [which symbol?] [tag string?] [person string?] [place string?] [words string?] [group string?] [sort string?] [layout symbol?] [columns string?] [limit string?])]
  [first-form form?]
  [form->question (-> form? string?)]                   ; on one line
  [question->form (-> string? (or/c #f form?))]
  [fitting (-> form? form?)]                            ; without what its kind or its layout does not have
  ;; What there is to choose from, each a list of (cons value words).
  [whiches (-> kind/c (listof pair?))] [groups (-> kind/c (listof pair?))] [sorts (-> kind/c (listof pair?))] [layouts (-> kind/c (listof pair?))]))

(struct form (kind which tag person place words group sort layout columns limit) #:transparent)
(define first-form (form 'tasks 'open "" "" "" "" "" "" 'list "" ""))

(define left "not done and not cancelled")
;; (list value words condition)
(define conditions
  (hasheq 'tasks `((open "Not done" ,left)
                   (all "All, also done" "")
                   (overdue "Overdue" "overdue")
                   (today "Due today or before" ,(string-append "due on or before today and " left))
                   (week "Due within a week" ,(string-append "due before today + 8 and " left))
                   (upcoming "Due after today, within two weeks" ,(string-append "due after today and due before today + 15 and " left))
                   (undated "Not done, without a due date" ,(string-append "not due and " left))
                   (waiting "Waiting for another task" "blocked")
                   (ready "Ready to start" "ready")
                   (done "Done" "done"))
          'notes '((all "All" "") (busy "With open tasks" "open tasks > 0") (late "With overdue tasks" "overdue tasks > 0") (recent "Changed in the last week" "modified after today - 7"))
          'sections '((all "All" "") (busy "With open tasks" "open tasks > 0") (late "With overdue tasks" "overdue tasks > 0"))
          'time '((all "All" "") (today "Today" "day = today") (week "This week" "this week") (last-week "Last week" "last week") (month "This month" "this month") (last-month "Last month" "last month"))))
(define (whiches kind) (map (lambda (c) (cons (first c) (second c))) (hash-ref conditions kind)))
(define (condition-of kind which) (third (or (assq which (hash-ref conditions kind)) (first (hash-ref conditions kind)))))

(define (groups kind)
  (cons '("" . "Nothing")
        (case kind
          [(tasks) '(("note" . "Note") ("due" . "Due date") ("priority" . "Priority") ("state" . "State") ("tag" . "Tag") ("person" . "Person") ("heading" . "Heading") ("folder" . "Folder"))]
          [(notes) '(("folder" . "Folder") ("tag" . "Tag") ("type" . "Type"))]
          [(time) '(("note" . "Note") ("title" . "What it was for") ("day" . "Day") ("month" . "Month") ("folder" . "Folder"))]
          [else '(("note" . "Note") ("folder" . "Folder") ("tag" . "Tag"))])))
(define (sorts kind)
  (case kind
    [(tasks) '(("" . "Due date, then priority") ("priority, due" . "Priority, then due date") ("title" . "Title") ("note" . "Note") ("created descending" . "Newest first"))]
    [(notes) '(("" . "Title") ("modified descending" . "Last changed first") ("folder, title" . "Folder"))]
    [(time) '(("" . "Day") ("day descending" . "Latest first") ("note, day" . "Note"))]
    [else '(("" . "Note") ("title" . "Title"))]))
(define (layouts kind)
  (append '((list . "List") (table . "Table") (board . "Board, a column for each group"))
          (case kind [(tasks) '((calendar . "Calendar") (timeline . "Timeline") (habits . "Habits"))] [(notes time) '((calendar . "Calendar"))] [else '()])))

(define (fitting f)
  (define kind (form-kind f))
  (define layout (if (assq (form-layout f) (layouts kind)) (form-layout f) 'list))
  (define group (cond [(eq? layout 'calendar) ""] [(and (eq? layout 'board) (string=? (form-group f) "")) (case kind [(tasks) "state"] [(time) "note"] [else "folder"])] [else (form-group f)]))
  (struct-copy form f [which (if (assq (form-which f) (hash-ref conditions kind)) (form-which f) (first (first (hash-ref conditions kind))))]
               [tag (if (eq? kind 'time) "" (form-tag f))] [person (if (memq kind '(notes time)) "" (form-person f))] [group group] [layout layout]))

;; ---- to words ---------------------------------------------------------------------------------------

(define (plain s) (string-normalize-spaces (string-replace s "\"" "")))
(define (tag-word s) (regexp-replace* #px"(?:(?!\\p{L}|\\p{N}|[_/-]).)+" (regexp-replace #rx"^#" (plain s) "") "-"))
(define (person-word s)
  (define name (regexp-replace* #rx"[][]" (regexp-replace #rx"^@" (plain s) "") ""))
  (cond [(string=? name "") ""] [(regexp-match? #px"^(?:\\p{L}|\\p{N}|[_-])+$" name) (string-append "@" name)] [else (format "@[[~a]]" name)]))

(define (form->question f)
  (define kind (form-kind f))
  (define (when-some s make) (let ([p (plain s)]) (if (string=? p "") "" (make p))))
  (define all
    (filter (lambda (s) (not (string=? s "")))
            (list (condition-of kind (form-which f))
                  (let ([t (string-trim (tag-word (form-tag f)) "-")]) (if (string=? t "") "" (string-append "#" t)))
                  (person-word (form-person f))
                  (when-some (form-place f) (lambda (p) (format "~a is \"~a\"" (if (eq? kind 'notes) "folder" "note") p)))
                  (when-some (form-words f) (lambda (p) (format "title contains \"~a\"" p))))))
  (string-append (symbol->string kind)
                 (if (null? all) "" (string-append " where " (string-join all " and ")))
                 (when-some (form-group f) (lambda (g) (string-append " group by " g)))
                 (when-some (form-sort f) (lambda (s) (string-append " sort by " s)))
                 (if (regexp-match? #px"^\\s*[1-9]\\d{0,5}\\s*$" (form-limit f)) (string-append " limit " (string-trim (form-limit f))) "")
                 (cond [(string=? (plain (form-columns f)) "") (if (eq? (form-layout f) 'list) "" (format " show as ~a" (form-layout f)))]
                       [else (format " show as ~a with ~a" (form-layout f) (plain (form-columns f)))])
                 ;; a table of time has its sum
                 (if (and (eq? kind 'time) (eq? (form-layout f) 'table)) " total hours" "")))

;; ---- and back ---------------------------------------------------------------------------------------

(define whole #px"^(tasks|notes|sections|time)(?: where (.*?))?(?: group by ([^\"]*?))?(?: sort by ([^\"]*?))?(?: limit (\\d+))?(?: show as (list|table|board|calendar|timeline|habits)(?: with ([^\"]*?))?)?(?: total hours)?$")
(define (question->form question)
  (define q (string-normalize-spaces question))
  (define m (regexp-match whole q))
  (define kind (and m (string->symbol (second m))))
  (define said (and m (or (third m) "")))
  (define (or-none s) (or s ""))
  (and m
       (for/or ([c (in-list (sort (hash-ref conditions kind) > #:key (lambda (c) (string-length (third c)))))])
         (define start (third c))
         (define left (cond [(string=? start "") said] [(string=? said start) ""] [(string-prefix? said (string-append start " and ")) (substring said (+ 5 (string-length start)))] [else #f]))
         (define parts (and left (regexp-match #px"^(?:#(\\S+))?(?:(?:^| and )@(?:\\[\\[([^]]*)\\]\\]|(\\S+)))?(?:(?:^| and )(?:note|folder) is \"([^\"]*)\")?(?:(?:^| and )title contains \"([^\"]*)\")?$" left)))
         (define f (and parts (form kind (first c) (or-none (second parts)) (or-none (or (third parts) (fourth parts))) (or-none (fifth parts)) (or-none (sixth parts))
                                    (or-none (fourth m)) (or-none (fifth m)) (string->symbol (or (seventh m) "list")) (or-none (eighth m)) (or-none (sixth m)))))
         ;; only when the choices say just this
         (and f (equal? f (fitting f)) (let ([again (form->question f)]) (or (string=? again q) (string=? (string-append again " show as list") q))) f))))
