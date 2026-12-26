#lang racket/base
;; Diagrams in a note (rackmac #749), and that the trees of old texts are let go (markdown-parse.rkt).
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/main.rkt" focus! window-content)
         (only-in "../../rally/rally/editor.rkt" selection-cursor text-view?)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-descendants property)
         (only-in "../../rackmac-markdown/flowchart.rkt" flowchart?)
         (only-in "../../rally/rally/draw.rkt" rect-h rect-w)
         (only-in "../../rally/rally/test.rkt" window-run-frame!)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" make-document string->rope)
         "../files.rkt" "../markdown-parse.rkt" "../window.rkt" "../workspace.rkt")

(test-case "the trees of texts that something still keeps, as Undo does, are let go but for the last few"
  (define texts (for/list ([i 12]) (make-document (string->rope (format "# Note ~a\n\nWords.\n" i)))))
  (define trees (for/list ([t texts]) (make-weak-box (parsed t))))
  (check-eq? (parsed (last texts)) (parsed (last texts)))
  (collect-garbage)
  (check-true (<= (count weak-box-value trees) 4))
  (check-equal? (length texts) 12))

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell) (turns))
(define (diagrams)
  (filter (lambda (el) (with-handlers ([exn:fail? (lambda (_) #f)]) (flowchart? (property el 'flowchart))))
          (element-descendants (window-content shell))))
(define source "```mermaid\nflowchart TD\n  A[Write it] --> B{Good?}\n  B -- yes --> C([Send])\n```\n")

(test-case "a flowchart shows as a drawing, and one that is not understood stays as it is typed"
  (define view (open-file! (put! "Steps.md" (string-append "# Steps\n\n" source "\n```mermaid\nsequenceDiagram\n  A->>B: hi\n```\n"))))
  (until "the diagram" (lambda () (frame!) (= 1 (length (diagrams)))))
  (define its (element-absolute-bounds (first (diagrams))))
  (check-true (and (> (rect-w its) 80) (> (rect-h its) 150)) (format "~a" its))
  (run! view 'show-markdown-source)
  (until "its characters" (lambda () (frame!) (null? (diagrams))))
  (close-all!))

(test-case "Diagram puts one in the note"
  (define view (open-file! (put! "Plan.md" "Words.\n")))
  (frame!) (focus! (findf text-view? (element-descendants (window-content shell)))) (frame!)
  (update-view! view #:selection (selection-cursor 2)) (frame!)
  (check-equal? (run! view 'insert-diagram) 'done)
  (check-true (string-prefix? (text-in view) "Words.\n\n```mermaid\nflowchart TD\n"))
  (until "the diagram" (lambda () (frame!) (= 1 (length (diagrams)))))
  (close-all!))
