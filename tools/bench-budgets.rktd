;; Budgets for tools/bench.rkt, in its measure names: (NAME LIMIT) or (NAME LIMIT gate). Milliseconds, megabytes or KB.
;; For a fixed machine (the owner's Mac); CI reports over/within and does not fail on them, except the ones marked
;; `gate`, which `bench.rkt --gate` enforces on CI's Linux job.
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
 (5mb-formatted:open-ms 1000)
 ;; Owner, 2026-12-21: typing in a normal note (up to 512 KB) stays within 16 ms a key, and blocks a merge when it does
 ;; not; huge notes are best effort. Gated as allocation per key (work, not time: #717), Linux and GTK fonts. Calibrated
 ;; 2026-12-21 at 8032e69 on Linux: 512k plain allocates 1185 KB a key at about 4 ms, formatted 6470 KB at about 10 ms;
 ;; at those rates 16 ms is about 4700 and 10000 KB. The budgets sit a little below that.
 (512k-plain:key-ms 16)
 (512k-formatted:key-ms 16)
 (512k-plain:key-alloc-kb 4000 gate)
 (512k-formatted:key-alloc-kb 9000 gate))
