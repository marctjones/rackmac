#lang racket/base
;; A picture of the whole screen, as a person would see it, in a PNG file. By the system's own program, so that it shows what the window
;; server has and not what Rackmac believes it drew.
(require "only-on-github.rkt" racket/contract/base racket/file racket/system)
(provide (contract-out [picture! (-> path? void?)]))

(define windows-script
  (string-append "Add-Type -AssemblyName System.Windows.Forms, System.Drawing;"
                 "$s = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds;"
                 "$p = New-Object System.Drawing.Bitmap $s.Width, $s.Height;"
                 "[System.Drawing.Graphics]::FromImage($p).CopyFromScreen($s.Location, [System.Drawing.Point]::Empty, $s.Size);"
                 "$p.Save($env:RACKMAC_PICTURE)"))
(define (picture! path)
  (make-parent-directory* path)
  (define (run program . arguments)
    (define found (or (find-executable-path program) (error 'picture! "~a is not installed" program)))
    (unless (apply system* found arguments) (error 'picture! "~a failed" program)))
  (case (system-type 'os)
    [(macosx) (run "screencapture" "-x" path)]
    [(windows)
     (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
       (putenv "RACKMAC_PICTURE" (path->string path))
       (run "powershell.exe" "-NoProfile" "-Command" windows-script))]
    [else (run "import" "-window" "root" path)]))
