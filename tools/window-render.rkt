#lang racket/base
;; Draws the whole main window, as it would look, without showing it: toolbar, tabs, the document
;; (a note, a Docling page or a .docx view), the right-hand panel and the status bar, into a PNG.
;; The before and after images of a change to the window's layout (docs/RICH-DOCUMENTS-DESIGN.md,
;; "Status and next steps"; #508 draws a Docling page alone).
;;
;;   racket tools/window-render.rkt [--out DIR] [--theme light|dark] [--size WxH] [--comments] [--start] [--settings]
;;                                  [--find QUERY] [--library DIR] [--set NAME[=VALUE]] ...
;;                                  FILE ...
;;
;; Each file is opened as the app opens it (`open-file!`) in the real main window, which is never
;; shown and never takes focus (RACKMAC_NO_FRONT), with every feature module the app loads. The
;; window's content view is drawn into a bitmap by AppKit's own caching display, at 2x, so native
;; controls and the .docx text view draw as they do on screen. Dark draws the window in Dark Aqua
;; and the editor in its dark theme. Named <file>-<theme>[-comments].png. --settings draws the
;; Settings dialog the same way, never shown, as settings-<theme>.png (the chrome's controls, §8).
;; --find QUERY opens the Find and Replace row, with Advanced disclosed, searching for QUERY, as
;; <file>-<theme>-find.png (the chrome, step 2). --library DIR makes DIR the only Library folder, builds the
;; Library index for it and loads the built-in extensions (load-init!) as the app does at launch, so the
;; sidebar's index sections (Tags, Linked From) and extension sections have something to show. Without
;; --library the built-in extensions still load, as at launch, before the first window: Word, Docling,
;; Tables and the rest are extensions now, so a .docx opens only with Word loaded.
;; <file>-<theme>-find.png (the chrome, step 2). --set NAME turns a boolean setting on (NAME=VALUE
;; sets it to VALUE, read as a Racket datum) for this run only, before any file opens: for instance
;; --set docling-show-labels, a Docling page with its structure labels.
;; --zoom N runs View > Zoom In N times (Zoom Out for a negative N) on each file once it is open, as
;; <file>-<theme>-zoomN.png, then Actual Size: the text size a person picks (G1).

;; First, before racket/gui loads: never take keyboard focus (rackmac/no-front.rkt).
(module no-front racket/base
  (require racket/file "../rackmac/no-front.rkt")
  (void (enable-no-front!))
  ;; a throwaway home, read while the settings module loads
  (unless (getenv "RACKMAC_HOME")
    (void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-render~a" 'directory))))))
(require 'no-front)

(require racket/class racket/gui/base racket/path racket/list racket/cmdline racket/string racket/file
         ffi/unsafe ffi/unsafe/objc ffi/unsafe/atomic
         "../rackmac/app.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/theme.rkt"
         "../rackmac/hook.rkt" "../rackmac/command.rkt" "../rackmac/settings.rkt" "../rackmac/appearance.rkt"
         "../rackmac/ui/settings-dialog.rkt" "../rackmac/eval.rkt")
(provide render-window! render-settings!)

;; Find's bar, through the loaded find extension (one instance: no static require of ext/, migration rule 6).
(define (find-ref sym) (extension-ref "find" sym))
(define (show-find-bar! . a) (apply (find-ref 'show-find-bar!) a))
(define (hide-find-bar!) ((find-ref 'hide-find-bar!)))
(define (set-find-options! q #:replace [r #f]) ((find-ref 'set-find-options!) q #:replace r))
(define (main-find-bar) ((find-ref 'main-find-bar)))

;; The built-ins first, as main loads them before the window: Library fills the sidebar and start-screen slots the
;; frame reads. Through the loader, so there is one Library (no ext/ module is required here: a static require
;; next to the loader would make a second one).
(void (load-builtin-extensions!))

;; --library: Library's launch functions run as at launch (the index opens), then the first pass is waited for. The
;; index's own wait is Library's, in its namespace, so this watches what it announces: the first batch on
;; 'library-index-changed (at most 10 s), then until half a second passes with no more.
(define (open-library-index!)
  (define last-at #f)
  (define (note! . _) (set! last-at (current-inexact-milliseconds)))
  (add-hook! 'library-index-changed note!)
  (run-launch-point! 'launch-enable)
  (for ([i (in-range 500)] #:break last-at) (sleep/yield 0.02))
  (let loop () (when (and last-at (< (- (current-inexact-milliseconds) last-at) 500)) (sleep/yield 0.05) (loop)))
  (remove-hook! 'library-index-changed note!))

(define-cstruct _P ([x _double] [y _double]))
(define-cstruct _S ([w _double] [h _double]))
(define-cstruct _R ([o _P] [s _S]))

(define (pump [n 20]) (for ([i n]) (sleep/yield 0.02)))

(define (appearance! theme)
  (start-atomic)
  (tellv (tell (objc_lookUpClass "NSApplication") sharedApplication)
         setAppearance: (tell (objc_lookUpClass "NSAppearance") appearanceNamed:
                              (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string
                                    (if (eq? theme 'dark) "NSAppearanceNameDarkAqua" "NSAppearanceNameAqua"))))
  (end-atomic))

;; One window per process, built in the theme asked for first: the toolbar's icons take the label
;; color of the appearance they were drawn in.
(define frame #f)
(define (the-frame w h theme)
  (unless frame (appearance! theme) (set-theme! theme) (set! frame (make-main-frame)))
  (send frame resize w h)
  frame)

;; Draws the window holding `path` into out-file, or the start screen (no document) for path #f.
;; theme: 'light or 'dark.
(define (render-window! path out-file #:theme [theme 'light] #:width [w 1280] #:height [h 820]
                        #:panel [panel #f] #:setting [setting #f] #:find [query #f] #:zoom [zoom 0])
  (cond
    [setting                              ; as a person would: View > Editor Theme, the app does the rest
     (unless frame (set! frame (make-main-frame)))
     (send frame resize w h)
     (setting-set! 'editor-theme setting)
     (refresh-appearance!)]
    [else
     (the-frame w h theme)
     (appearance! theme)                  ; the window's own colours follow; icons keep the first theme's
     (set-theme! theme)
     (run-hook 'theme-changed)])
  (define f frame)
  (define b (and path (open-file! path)))
  (when b (set-current-buffer! b))
  (for ([i (in-range (abs zoom))]) (run-command/safe (if (> zoom 0) 'zoom-in 'zoom-out)))
  (when panel (run-command/safe panel))
  (when query
    (show-find-bar! #t)
    (set-find-options! query #:replace "")
    (unless (send (main-find-bar) advanced-shown?)
      (send (send (main-find-bar) get-advanced-button) command (new control-event% [event-type 'button]))))
  (pump)
  (send f reflow-container)
  (pump)
  (cache-window! f out-file #:own-appearance? (not setting))
  ;; A .docx page is laid out and painted asynchronously, and a fixed pump is too short under load (#556):
  ;; draw again, with a deadline, until paper shows where the page should be.
  (when (and b path (regexp-match? #rx"(?i:[.]docx)$" (if (path? path) (path->string path) path)))
    (define deadline (+ (current-inexact-milliseconds) 10000))
    (let loop ()
      (unless (or (paper-showing? out-file) (> (current-inexact-milliseconds) deadline))
        (pump 10)
        (send f reflow-container)
        (cache-window! f out-file #:own-appearance? (not setting))
        (loop))))
  (when panel (run-command/safe panel))           ; hide it again for the next file
  (when query (hide-find-bar!))
  (when b (kill-buffer! b))
  out-file)

;; True when the image holds white paper at the middle of the document area (right of the Library).
(define (paper-showing? file)
  (define bm (read-bitmap file))
  (define c (make-object color%))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc get-pixel (inexact->exact (floor (* (send bm get-width) 0.62)))
        (inexact->exact (floor (* (send bm get-height) 0.8))) c)
  (send dc set-bitmap #f)
  (and (> (send c red) 245) (> (send c green) 245) (> (send c blue) 245)))

;; Draws the Settings dialog, never shown, into out-file. theme: 'light or 'dark.
(define (render-settings! out-file #:theme [theme 'light])
  (appearance! theme)
  (set-theme! theme)
  (run-hook 'theme-changed)
  (define-values (dlg control-for) (make-settings-dialog))
  (pump)
  (send dlg reflow-container)
  (pump)
  (cache-window! dlg out-file)
  out-file)

;; Draws a top-level window's frame view (title bar, ground and contents) into a PNG by AppKit's
;; caching display, at the screen's scale.
(define (cache-window! f out-file #:own-appearance? [own? #t])
  (start-atomic)
  (define pool (tell (tell (objc_lookUpClass "NSAutoreleasePool") alloc) init))
  (define win (send f get-handle))
  (when own?
    (tellv win setAppearance: (tell (tell (objc_lookUpClass "NSApplication") sharedApplication) appearance)))
  ;; the frame view: it draws the window's background, which the content view leaves to it
  (define cv (tell (tell win contentView) superview))
  (tellv cv layoutSubtreeIfNeeded)
  (tellv cv displayIfNeeded)
  (define r (tell #:type _R cv bounds))
  (define rep (tell cv bitmapImageRepForCachingDisplayInRect: #:type _R r))
  (tellv cv cacheDisplayInRect: #:type _R r toBitmapImageRep: rep)
  (define data (tell rep representationUsingType: #:type _ulong 4 properties: (tell (objc_lookUpClass "NSDictionary") dictionary)))
  (tellv data writeToFile: (tell (objc_lookUpClass "NSString") stringWithUTF8String: #:type _string (path->string out-file))
         atomically: #:type _BOOL #t)
  (tellv pool release)
  (end-atomic))

(module+ main
  (define out (current-directory))
  (define theme 'light)
  (define size '(1280 . 820))
  (define panel #f)
  (define start? #f)
  (define setting #f)
  (define settings? #f)
  (define query #f)
  (define library #f)
  (define zoom 0)
  (define files
    (command-line
     #:once-each
     [("--out") dir "Folder for the images" (set! out (string->path dir))]
     [("--theme") t "light or dark" (set! theme (string->symbol t))]
     [("--size") s "WxH" (let ([m (regexp-match #rx"^([0-9]+)x([0-9]+)$" s)])
                           (set! size (cons (string->number (cadr m)) (string->number (caddr m)))))]
     [("--comments") "Show the Comments panel" (set! panel 'toggle-comments)]
     [("--start") "Also draw the start screen (no document), as start-screen-<theme>.png" (set! start? #t)]
     [("--settings") "Also draw the Settings dialog, as settings-<theme>.png" (set! settings? #t)]
     [("--find") q "Open the Find and Replace row searching for q" (set! query q)]
     [("--zoom") n "Zoom In n times (Zoom Out for negative n) once each file is open" (set! zoom (string->number n))]
     [("--setting") v "Set View > Editor Theme to system, light or dark, as a person would, instead of forcing --theme"
                    (set! setting (string->symbol v)) (set! theme setting)]
     [("--library") dir "Make dir the Library folder, index it and load the built-in extensions"
                    (set! library (path->string (path->complete-path dir)))]
     #:multi
     [("--set") nv "Set a setting for this run: NAME (on) or NAME=VALUE"
                (define m (regexp-match #rx"^([^=]+)(?:=(.*))?$" nv))
                (setting-set! (string->symbol (cadr m)) (if (caddr m) (read (open-input-string (caddr m))) #t) #:save? #f)]
     #:args fs fs))
  ;; AppKit's writeToFile: fails silently into a missing folder
  (make-directory* out)
  (when library
    (setting-set! 'library-folders (list library))
    (open-library-index!)
    (load-init!))
  (when settings?
    (define file (build-path out (format "settings-~a.png" theme)))
    (render-settings! file #:theme theme)
    (printf "~a\n" file))
  (when start?
    (define file (build-path out (format "start-screen-~a.png" theme)))
    (render-window! #f file #:theme theme #:width (car size) #:height (cdr size) #:setting setting)
    (printf "~a\n" file))
  (for ([p (in-list files)])
    (define name (path->string (file-name-from-path p)))
    (define file (build-path out (format "~a-~a~a~a~a.png" name theme (if panel "-panel" "") (if query "-find" "")
                                         (if (zero? zoom) "" (format "-zoom~a" zoom)))))
    (render-window! (path->complete-path p) file #:theme theme #:width (car size) #:height (cdr size) #:panel panel
                    #:setting setting #:find query #:zoom zoom)
    (unless (zero? zoom) (run-command/safe 'zoom-reset))
    (printf "~a\n" file)))
