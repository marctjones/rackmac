#lang racket/base
;; Rackmac is cross-platform (owner, 2026-12-19): macOS, Windows and Linux are equal targets, and racket/gui runs on
;; all three. A call that only works on macOS (Objective-C, an AppKit or system framework, a
;; program under /usr/bin, AppleScript, racket/gui's Cocoa internals) lives only in the modules listed
;; below. Each of them guards that call, behind (mac?), a #:fail, or an -available? flag, and gives the
;; feature a portable fallback or turns it off cleanly. Everything else goes through those modules.
;;
;; This test reads the source, so it runs on every platform: a new macOS-only call outside the list
;; fails here the day it is written, not when someone first starts Rackmac on Linux. To add a module,
;; give the guard and the fallback in its reason. An entry that no longer makes any such call fails
;; too, so the list stays what it says. Comments are not read: only code counts.
(require rackunit racket/file racket/list racket/path racket/string racket/runtime-path)

(define-runtime-path root "..")

;; What counts as a macOS-only call, by what the code says.
(define patterns
  `(("Objective-C"              #rx"ffi/unsafe/objc")
    ("a native library"         #rx"\\(ffi-lib ")
    ("a macOS framework"        #rx"/System/Library/|\\.framework")
    ("a program by Unix path"   #rx"\"/(usr/)?bin/")
    ("AppleScript"              #rx"osascript")
    ("racket/gui's Cocoa code"  #rx"mred/private/wx/cocoa")))

;; The modules allowed to make such calls, relative to the checkout, with the guard and the fallback.
(define allowed
  (hash
   "rackmac/ext/word/docx-view.rkt" "NSTextView for editing a Word document; off elsewhere (docx-view-available? is (mac?)). Portable fix: F5b, the Word view on the engine."
   "rackmac/ext/spelling/spell-mac.rkt" "NSSpellChecker; AppKit loads with #:fail, so elsewhere no word is marked."
   "rackmac/pasteboard.rkt"        "NSPasteboard's rich types; read only under (mac?), else every rich type is absent."
   "rackmac/appearance.rkt"        "NSApplication's light or dark appearance; set only under (mac?)."
   "rally/host/cocoa/ffi.rkt"      "Rally's macOS host backend: loaded only when RALLY_HOST is cocoa (the default on macOS); other systems load host/gtk or host/headless."
   "rally/host/cocoa/present.rkt"  "Rally's macOS host backend (IOSurface presentation): loaded only with the cocoa host."
   "rally/host/gtk/backend.rkt"    "Rally's GTK host backend (Linux and other Unix): loaded only when RALLY_HOST is gtk; the macOS app loads host/cocoa."
   "rally/host/gtk/ffi.rkt"        "Rally's GTK host backend's libraries, each loaded with a handler that answers #f when missing."
   "rally/host/native/accesskit.rkt" "Rally's optional AccessKit bridge (rally#52): RALLY_ACCESSKIT_LIB or the bundled library; without it no accessibility adapter is attached."
   "rally/host/win32/ffi.rkt"
   "Rally's Windows host backend's libraries: each loaded only when windows? is true; other systems load host/cocoa or host/gtk."
   "rally/rally-platform/rally/platform/private/credentials-macos.rkt"
   "rally-platform's credentials backend for macOS: lazy-required only when the system backend is chosen on macOS (one interface, a backend per OS, owner 2026-12-20); its frameworks load with #:fail, so a missing one answers #f."
   "rally/rally-platform/rally/platform/private/credentials-unix.rkt"
   "rally-platform's credentials backend for Unix: lazy-required only when the system backend is chosen on Unix (one interface, a backend per OS, owner 2026-12-20); libsecret and GLib load with #:fail (answer #f when missing)."
   "rally/rally-platform/rally/platform/private/credentials-windows.rkt"
   "rally-platform's credentials backend for Windows: lazy-required only when the system backend is chosen on Windows (one interface, a backend per OS, owner 2026-12-20); advapi32 loads only when the system is Windows."
   "rally/rally-platform/rally/platform/private/files-macos.rkt"
   "rally-platform's files backend for macOS: lazy-required only when the system backend is chosen on macOS (one interface, a backend per OS, owner 2026-12-20); /usr/bin/open and the frameworks exist on every Mac; the frameworks load with #:fail."
   "rally/rally-platform/rally/platform/private/files-unix.rkt"
   "rally-platform's files backend for Unix: lazy-required only when the system backend is chosen on Unix (one interface, a backend per OS, owner 2026-12-20); xdg-open, gdbus and dbus-send are found on PATH first, the paths are fallbacks; a missing xdg-open raises exn:fail:unsupported."
   "rally/rally-platform/rally/platform/private/files-windows.rkt"
   "rally-platform's files backend for Windows: lazy-required only when the system backend is chosen on Windows (one interface, a backend per OS, owner 2026-12-20); its DLLs load only when windows? is true."
   "rally/rally-platform/rally/platform/private/paper-macos.rkt"
   "rally-platform's paper backend for macOS: lazy-required only when the system backend is chosen on macOS (one interface, a backend per OS, owner 2026-12-20); CoreFoundation loads with #:fail; without it the default paper size is used."
   "rally/rally-platform/rally/platform/private/paper-windows.rkt"
   "rally-platform's paper backend for Windows: lazy-required only when the system backend is chosen on Windows (one interface, a backend per OS, owner 2026-12-20); kernel32 loads only when the system is Windows."
   "rally/rally-platform/rally/platform/private/paths-windows.rkt"
   "rally-platform's paths backend for Windows: lazy-required only when the system backend is chosen on Windows (one interface, a backend per OS, owner 2026-12-20); its DLLs load only when windows? is true."
   "rally/rally-platform/rally/platform/private/processes-macos.rkt"
   "rally-platform's processes backend for macOS: lazy-required only when the system backend is chosen on macOS (one interface, a backend per OS, owner 2026-12-20); libproc loads with #:fail; without it memory reads answer #f."
   "rally/rally-platform/rally/platform/private/processes-unix.rkt"
   "rally-platform's processes backend for Unix: lazy-required only when the system backend is chosen on Unix (one interface, a backend per OS, owner 2026-12-20); /bin/sh exists on every Unix."
   "rally/rally-platform/rally/platform/private/processes-windows.rkt"
   "rally-platform's processes backend for Windows: lazy-required only when the system backend is chosen on Windows (one interface, a backend per OS, owner 2026-12-20); kernel32 loads only when windows? is true."
   "rally/rally-platform/rally/platform/private/spelling-macos.rkt"
   "rally-platform's spelling backend for macOS: lazy-required only when the system backend is chosen on macOS (one interface, a backend per OS, owner 2026-12-20); AppKit loads with #:fail; without it no word is marked."
   "rally/rally-platform/rally/platform/private/spelling-unix.rkt"
   "rally-platform's spelling backend for Unix: lazy-required only when the system backend is chosen on Unix (one interface, a backend per OS, owner 2026-12-20); Enchant loads with #:fail; without it no word is marked."
   "rally/rally-platform/rally/platform/private/spelling-windows.rkt"
   "rally-platform's spelling backend for Windows: lazy-required only when the system backend is chosen on Windows (one interface, a backend per OS, owner 2026-12-20); its DLLs load only when windows? is true."
   "rally/rally-platform/rally/platform/private/sqlite-ffi.rkt"
   "rally-platform search's SQLite: loads the bundled library by its path, only when search is used (rally #90)."
   "rally/fonts.rkt" "registers the bundled Inter for the process: CoreText on macOS, fontconfig on Linux, GDI on Windows, each chosen by (system-type 'os) and each failure answering #f, when the system font is used instead."
   "rally/host/gui/input-method-cocoa.rkt" "inline composition through the canvas view's NSTextInput calls; only when (system-type 'os) is macosx, else attach answers #f and the system's own composition window shows, as before."
   "rackmac/ui/toolbar-panel.rkt"  "the native toolbar's look; only under (mac?)."
   "rackmac/theme.rkt"             "/usr/bin/defaults for dark mode; only when (system-type 'os) is macosx, else the theme setting."
   "rackmac/ext/export/pdf-export.rkt"        "/usr/bin/defaults for the paper size from the locale; only under (mac?), else Letter or A4 from the setting."
   "rackmac/ext/markdown/md-links-open.rkt""/usr/bin/open for a link to a file or URL; under (mac?), with send-url and the other systems' openers elsewhere."
   "rackmac/ext/export/office.rkt"            "/usr/bin/open -R to reveal an export in Finder; only under (mac?), else nothing is revealed."
   "rackmac/ext/export/pandoc.rkt"            "/usr/bin/pandoc, the Linux package's place; only in the (system-type 'os) branch for Linux and BSD, with each system's own places beside it and PATH after."
   "rackmac/smoke.rkt"             "GetGuiResources (user32) and GetCurrentProcess (kernel32) for the Windows handle check; only when (system-type) is windows, else no handles line."
   "rackmac/recovery.rkt"          "/bin/kill or /usr/bin/kill, whichever exists, to check a backup's process is gone; POSIX (macOS and Linux). Windows: platform:windows."
   "rackmac/ext/library/sidebar.rkt"   "osascript to move an item to the Trash through the Finder; only under (mac?) and when osascript is found, else it asks to delete permanently."
   "rackmac/ext/publishing/scribble-build.rkt"    "/bin/ps for a build worker's memory; POSIX (macOS and Linux), inside exn:fail? so elsewhere the memory limit is not checked. Windows: platform:windows."))

;; The code on a line: what comes before a ; that is not inside a string.
(define (code-of line)
  (let loop ([i 0] [in-string? #f])
    (cond
      [(>= i (string-length line)) line]
      [else
       (define c (string-ref line i))
       (cond
         [(and in-string? (char=? c #\\)) (loop (+ i 2) #t)]
         [(char=? c #\") (loop (add1 i) (not in-string?))]
         [(and (not in-string?) (char=? c #\;)) (substring line 0 i)]
         [else (loop (add1 i) in-string?)])])))

;; Every Racket source of the app and its libraries, not tests, tools, docs or compiled files.
(define (sources)
  (define dirs '("rackmac" "rackmac-markdown" "rackmac-text" "rackmac-docx" "rackmac-lens" "rally"))
  (sort
   (append
    (for*/list ([d (in-list dirs)]
                [p (in-directory (build-path root d)
                                 (lambda (dir) (not (member (path->string (file-name-from-path dir))
                                                            '("compiled" "tests" "bench")))))]
                #:when (and (file-exists? p) (regexp-match? #rx"[.]rkt$" (path->string p))))
      p)
    (list (build-path root "main.rkt")))
   string<? #:key path->string))

(define (relative p) (path->string (find-relative-path (simple-form-path root) (simple-form-path p))))

;; (list module pattern-name line-number code) for each macOS-only call.
(define hits
  (for*/list ([p (in-list (sources))]
              [(line n) (in-indexed (file->lines p))]
              [code (in-value (code-of line))]
              [pat (in-list patterns)]
              #:when (regexp-match? (cadr pat) code))
    (list (relative p) (car pat) (add1 n) (string-trim code))))

(test-case "macOS-only calls are made only by the listed platform modules"
  (define outside (filter (lambda (h) (not (hash-has-key? allowed (car h)))) hits))
  (unless (null? outside)
    (fail (string-append
           "A macOS-only call outside the platform modules. Move it into one of them, behind (mac?) with a "
           "fallback, or add the module to `allowed` in tests/platform-lint-test.rkt with its guard and fallback:\n"
           (string-join (for/list ([h (in-list outside)])
                          (format "  ~a:~a  ~a: ~a" (first h) (third h) (second h) (fourth h)))
                        "\n")))))

(test-case "every listed platform module still makes such a call (the list stays honest)"
  (define used (remove-duplicates (map car hits)))
  (define stale (sort (filter (lambda (m) (not (member m used))) (hash-keys allowed)) string<?))
  (unless (null? stale)
    (fail (format "These modules make no macOS-only call any more; take them out of `allowed`: ~a"
                  (string-join stale ", ")))))

(test-case "the scan reads the app: it finds the sources and the known calls"
  (check-true (> (length (sources)) 100) "the source walk found the app's modules")
  (check-not-false (assoc "rackmac/ext/spelling/spell-mac.rkt" hits) "a known call is seen"))
