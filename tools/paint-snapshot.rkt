#lang racket/base
;; Pixel snapshots of the surfaces Rackmac paints itself (docs/TEXT-ENGINE-DESIGN.md §8, Phase 2):
;; each case drawn, never shown, at 1x and 2x in light and dark, written as a PNG and as the SHA-1
;; of its device pixels. Run it before and after a change to how they are drawn, on the same
;; machine, and compare the two listings: a move onto another drawing layer must not change one
;; pixel. Font rasterization differs between machines, so the listing is for comparing two runs
;; here, never a stored golden.
;;
;;   racket tools/paint-snapshot.rkt OUT-DIR        writes OUT-DIR/*.png and OUT-DIR/hashes.txt
;;   diff BEFORE/hashes.txt AFTER/hashes.txt
;;
;; Every public entry point is called the way callers outside the module call it (tests pass a
;; bitmap-dc%), so the same script runs against the code before and after the move.
(require racket/class racket/gui/base racket/file racket/list file/sha1
         "../rackmac/ui/status-bar.rkt" "../rackmac/ext/library/ui/sidebar.rkt" "../rackmac/ui/bench-list.rkt" "../rackmac/ui/bench-table.rkt"
         "../rackmac/ext/library/ui/outline.rkt" "../rackmac/ui/tokens.rkt" "../rackmac/theme.rkt"
         "../rackmac/panel.rkt")

(current-print void)          ; the setup below returns rows and booleans; print none of them
(define out (vector-ref (current-command-line-arguments) 0))
(make-directory* out)

(define (render w h draw scale)
  (define bm (make-bitmap w h #f #:backing-scale scale))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-smoothing 'smoothed)          ; as tests/ui-harness.rkt's render-bitmap
  (draw dc)
  (send dc set-bitmap #f)
  bm)

(define (pixels bm)
  (define s (send bm get-backing-scale))
  (define pw (inexact->exact (ceiling (* s (send bm get-width)))))
  (define ph (inexact->exact (ceiling (* s (send bm get-height)))))
  (define buf (make-bytes (* 4 pw ph)))
  (send bm get-argb-pixels 0 0 pw ph buf #f #f #:unscaled? #t)
  buf)

(define lines '())
(define (case! name w h draw)
  (for* ([a '(light dark)] [s '(1.0 2.0)])
    (define before (current-theme-name))
    (set-theme! a)
    (define bm (render w h draw s))
    (set-theme! before)
    (define tag (format "~a-~a-~ax" name a (inexact->exact s)))
    (send bm save-file (build-path out (string-append tag ".png")) 'png)
    (set! lines (cons (format "~a ~a" tag (sha1 (open-input-bytes (pixels bm)))) lines))))

;; ---- the status bar --------------------------------------------------------------------------
(define segs
  (list (seg-view 'message "Saved Engagement letter.md" #f #f 0)
        (seg-view 'pos "Ln 12, Col 4" 'goto-line "Go to Line" 5)
        (seg-view 'words "1,204 words" 'word-count "Word Count" 3)
        (seg-view 'lang "Markdown" 'set-language "Language" 8)
        (seg-view 'zoom "100%" 'zoom-reset "Actual Size" 1)))
(case! "status-wide" 700 22 (lambda (dc) (render-status dc 700 22 segs #f)))
(case! "status-hover" 700 22 (lambda (dc) (render-status dc 700 22 segs 'words)))
(case! "status-focus" 700 22 (lambda (dc) (render-status dc 700 22 segs #f 'lang)))
(case! "status-narrow" 300 22 (lambda (dc) (render-status dc 300 22 segs 'pos 'zoom)))
(case! "status-long" 420 24
       (lambda (dc) (render-status dc 420 24 (list (seg-view 'message (make-string 90 #\m) #f #f 0)
                                                   (seg-view 'lang "Plain Text" 'x "y" 8)) #f)))
(case! "status-truncate" 200 22
       (lambda (dc)
         (send dc set-font (font-for-width 600))
         (send dc draw-text (truncate-to-width dc "A message far too long for the box it is given" 150) 0 0)))

;; ---- the Library's painted lists (rackmac/ui/sidebar.rkt) ------------------------------------
(define frame (new frame% [label "snapshot"]))   ; never shown
(case! "filter-row" 240 36 (lambda (dc) (draw-filter-row dc 240 36 #:shortcut "⇧⌘O")))
(case! "filter-row-focused" 240 36 (lambda (dc) (draw-filter-row dc 240 36 #:focused? #t #:shortcut "⇧⌘O")))
(case! "filter-row-origin" 200 20
       (lambda (dc) (send dc set-origin -16 -11) (draw-filter-row dc 240 36 #:shortcut "⇧⌘O")))
(case! "section-header" 240 26 (lambda (dc) (draw-section-header dc 240 26 "Folders")))
(case! "section-header-first" 240 26 (lambda (dc) (draw-section-header dc 240 26 "Recent" #:rule? #f #:collapsed? #t)))

(define tree (new bench-list% [parent frame]))
(define clients (add-bench-row! tree "Clients" 'clients #:folder? #t))
(add-bench-row! clients "Acme Corporation — engagement letter and conflicts memo" 'acme)
(add-bench-row! clients "Engagement.md" 'eng)
(define arch (add-bench-row! tree "Archive" 'arch #:folder? #t))
(add-bench-row! arch "old.md" 'old)
(for ([i 14]) (add-bench-row! tree (format "Note ~a.md" i) i))
(add-bench-row! tree "A row that wraps because its label is long enough to need a second line here" 'w #:wrap? #t)
(send clients open)
(send tree select-quietly! (cadr (send clients get-items)))
(case! "tree" 240 200 (lambda (dc) (send tree paint-to-dc dc 240 200 #:focused? #f)))
(case! "tree-focused" 240 200 (lambda (dc) (send tree paint-to-dc dc 240 200 #:focused? #t)))
(case! "tree-hover" 240 200 (lambda (dc) (draw-bench-list dc 240 200 (send tree get-items) #:hover clients
                                                          #:selected clients)))
(case! "tree-scrolled" 240 120 (lambda (dc) (draw-bench-list dc 240 120 (send tree get-items) #:scroll 37
                                                             #:focused? #t #:selected arch)))
(define flat (new bench-list% [parent frame]))
(send flat set-no-sublists #t)
(for ([n '("Agenda.md" "b.txt" "A note with a very long name that must be truncated.md")])
  (add-bench-row! flat n n))
(case! "flat" 240 100 (lambda (dc) (send flat paint-to-dc dc 240 100 #:focused? #f)))
(case! "flat-narrow" 90 100 (lambda (dc) (send flat paint-to-dc dc 90 100 #:focused? #f)))

;; ---- the Outline (shares sidebar.rkt's helpers) -----------------------------------------------
(define ol (new outline-list% [parent frame]))
(define heads (list (heading-row 1 "Introduction" 'a) (heading-row 2 "Details of the engagement and its terms" 'b)
                    (heading-row 3 "Fees" 'c)))
(send ol set-rows! heads)
(send ol select-quietly! (cadr heads))
(case! "outline" 240 100 (lambda (dc) (send ol paint-to-dc dc 240 100 #:focused? #t)))
(define ol2 (new outline-list% [parent frame]))
(send ol2 set-rows! (list (empty-outline-row "No headings yet. Start a line with # to make one.")))
(case! "outline-empty" 200 100 (lambda (dc) (send ol2 paint-to-dc dc 200 100 #:focused? #f)))

;; ---- bench-table% (rackmac/ui/bench-table.rkt) ------------------------------------------------
(case! "cell" 100 40 (lambda (dc) (draw-table-cell dc (make-string 200 #\W) 0 0 100 40 #:ink (make-color 255 255 255))))
(case! "cell-right" 100 40 (lambda (dc) (draw-table-cell dc "12.5" 0 0 100 40 #:align 'right #:indent 6)))
(define entries (vector (list 0 "Mon" "File the brief") (list 1 "Tue" "Call the client about the long matter")
                        (list 2 "Wed" "Draft") (list 0 "Thu" "Review")))
(case! "table" 240 120 (lambda (dc) (draw-bench-table dc 240 120 #:headers '("Due" "Task") #:entries entries
                                                      #:widths '(60 180) #:selected 1 #:focused? #t #:hover 2)))
(case! "table-all" 240 80 (lambda (dc) (draw-bench-table dc 240 80 #:headers '("Due" "Task") #:entries entries
                                                         #:widths '(60 180) #:all? #t #:scroll 10)))
(case! "table-empty" 240 80 (lambda (dc) (draw-bench-table dc 240 80 #:headers #f #:entries (vector)
                                                           #:widths '(240) #:empty "Nothing due")))
(define rows-now (for/list ([i 40]) (row i (list (format "Day ~a" i) (format "Task number ~a" i)) i)))
(define tv (table-view #:columns '("Due" "Task") #:rows (lambda () rows-now)))
(define bt (new bench-table% [parent frame] [view tv] [title "Due"]))
(send bt reload!)
(send bt select-key! 3)
(case! "bench-table" 320 200 (lambda (dc) (send bt paint-to-dc dc 320 200 #:focused? #t)))
(define lv (list-view #:rows (lambda () (take rows-now 5))))
(define bl (new bench-table% [parent frame] [view lv] [title "List"]))
(send bl reload!)
(case! "bench-table-list" 200 120 (lambda (dc) (send bl paint-to-dc dc 200 120 #:focused? #f)))

(with-output-to-file (build-path out "hashes.txt") #:exists 'truncate
  (lambda () (for ([l (in-list (reverse lines))]) (displayln l))))
(printf "~a snapshots in ~a\n" (length lines) out)
