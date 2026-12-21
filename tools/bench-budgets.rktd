;; Budgets for tools/bench.rkt, in its measure names: (NAME LIMIT). Milliseconds or megabytes.
;; For a fixed machine (the owner's Mac); CI reports over/within and does not fail on them.
;; builtins-ms is the owner's (README, "Startup"). The others are provisional, set 2026-12-21: a keystroke within
;; one 60 Hz frame, a large note open within a second, and launch within a second.
((builtins-ms 50)
 (launch-ms 1000)
 (300k-plain:key-ms 16)
 (300k-formatted:key-ms 16)
 (5mb-plain:key-ms 16)
 (5mb-formatted:key-ms 16)
 (300k-formatted:open-ms 250)
 (5mb-plain:open-ms 1000)
 (5mb-formatted:open-ms 1000))
