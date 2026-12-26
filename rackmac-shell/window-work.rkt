#lang racket/base
;; Window work that a Markdown command of the part does: a dialog, a file the person picked, the notes beside this one.
;; The shell is the window. The procedure that asks runs as the part.
(require racket/date racket/file racket/path
         (only-in "../rally/rally/main.rkt" ask-choice choose-file document-path document-save! document-set-ref)
         (only-in "../rally/rally/draw.rkt" picture?)
         (only-in "../rackmac-kernel/files.rkt" may-be-granted? write-whole-file!)
         (only-in "../rackmac-kernel/main.rkt" presented? workspace-document subject-focus subject-selection presented-value)
         (only-in "date-words.rkt" fixed-task-line)
         (only-in "look.rkt" text-look-font text-look-line-spacing)
         (only-in "files.rkt" files open-file!)
         (only-in "file-names.rkt" good-name)
         (only-in "folders.rkt" all-notes-folders any-notes-folder? call-with-notes! call-with-writing first-notes-folder listed-notes name-of tell! try!)
         (only-in "links.rkt" link-place slug)
         (only-in "typed-address.rkt" typed-address)
         (only-in "note-links.rkt" link-note links-in link-to-heading same-file?)
         (only-in "note-texts.rkt" note-text-links note-text-path note-text-text notes-index open-text with-note-texts!)
         (only-in "note-changes.rkt" change-notes! note-change)
         (only-in "note-rename.rkt" ask-about-links!)
         (only-in "note-views.rkt" answer-view! ask-notes! note-records-signal stem-of-path watch-notes!)
         (only-in "note-tasks.rkt" due-from line-edits moved-to task-moved! task-on)
         (only-in "task-explained.rkt" explained near-miss)
         (only-in "formula-functions.rkt" formula-functions function-named)
         (only-in "view-asking.rkt" view-question-type)
         (only-in "code-approvals.rkt" forget-allowed-code!)
         (only-in "code-question.rkt" ask-to-run)
         (only-in "code-runner.rkt" clean-output code-languages code-runner language-name)
         (only-in "workspace.rkt" active-view chosen-subject)
         (only-in "../rackmac-kernel/main.rkt" address presented workspace-version))
(provide ask-choice choose-file document-path document-save! document-set-ref picture?
         may-be-granted? write-whole-file! workspace-document
         text-look-font text-look-line-spacing
         files open-file! good-name
         all-notes-folders any-notes-folder? call-with-notes! call-with-writing first-notes-folder listed-notes name-of tell! try!
         link-place slug typed-address
         link-note links-in link-to-heading same-file?
         note-text-links note-text-path note-text-text notes-index open-text with-note-texts!
         change-notes! note-change ask-about-links!
         answer-view! ask-notes! note-records-signal stem-of-path watch-notes!
         due-from line-edits moved-to task-moved! task-on
         explained near-miss
         formula-functions function-named view-question-type
         forget-allowed-code! ask-to-run clean-output code-languages code-runner language-name
         active-view chosen-subject address presented workspace-version presented?
         subject-focus subject-selection presented-value fixed-task-line seconds->date
         path? path-only split-path build-path path->string string->path simple-form-path
         find-relative-path relative-path? explode-path path-replace-extension file-name-from-path
         file-exists? link-exists? directory-list file-size file->bytes copy-file make-directory*
         call-with-output-file write-bytes)
