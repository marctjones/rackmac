# Focus: an independent review of the design and its research

_2026-12-16. A fresh read of [../FOCUS-NOTES-DESIGN.md](../FOCUS-NOTES-DESIGN.md), [FOCUS-EVIDENCE.md](FOCUS-EVIDENCE.md),
[FOCUS-PROFILE-ANALYSIS.md](FOCUS-PROFILE-ANALYSIS.md) and the eight notes in `focus-notes/`. Nothing outside `docs/`
was read. The design, the two reports and two notes (`mechanisms-of-difficulty.md`, `ai-assistance-evidence.md`) were
read in full. For the other six notes I read the takeaways, inferences and gaps, and searched their cited findings
for the sources discussed here. The intended user is described here only in general terms: adults with ADHD, possibly alongside depression
or anxiety, doing professional work._

_Trimmed on 2026-12-16 at the owner's request: a section on court rulings about AI and legal privilege, and
most of the model-benchmark material, were removed so the review stays on how AI can make the work easier for the
person. Employer policy on AI is the owner's decision and is not weighed here._

_Revised later on 2026-12-16 after reading the papers themselves. Seventeen papers were read in full and one in part
(listed in §2.0). The first version worked mostly from abstracts. The full texts changed several verdicts, and
weakened one of my own: see §0 item 1, C1 and C2. They also produced five new ideas (N14–N18)._

**Labels.** Each claim that is new in this review carries one of five labels: **[meta-analytic]**, **[replicated]**,
**[single study]**, **[theory]** or **[my inference]**. "Read in full", "read in part", "abstract only" or
"secondary" after a label says how much of the source was read. Preprints and small samples are flagged where they
occur. None of the full-text studies of interruption, planning or writing help used an ADHD sample unless the text
says so. Every step from such a study to this design is **[my inference]**.

## 0. Summary

The core of the design is sound: save the place and the next step when work stops, show one step, and add no shame
cues. The review finds five things that matter more than the rest.

1. **The lab evidence on ADHD memory is weaker than the design says, in both directions.** §5.1 calls the
   time-versus-event split "the strongest finding". It rests on one study of 50 adults. The largest adult study found
   neither kind impaired, but I now give that null less weight than my first version did: its ADHD group excluded
   people with more than moderate depression or anxiety, and its tasks were short. Two full-text studies show the same
   thing from the other side: lab scores were normal while everyday problems were large. The safest reading is that
   lab tasks do not capture the everyday problem, so neither the split nor its absence should carry the four kinds.
2. **Every cue is quiet and off to the side, and every cue needs the person to look at Rackmac.** In the one
   experiment that varied this (47 children), the ADHD group did as well as controls with one cue in the centre, and
   worse with a cue at the edge of the screen or with four things to watch for. In the one study that asked adults
   with ADHD to rate ideas (a preprint, 20 raters), ambient cues scored 2 of 5. A sidebar shelf and a dim top bar are
   edge cues. Looking at the app without a prompt is itself the kind of remembering that is hard. In rehabilitation
   research, the trials of memory aids that exist are for pushed prompts; quiet cues have never been tested.
3. **The design makes avoidance free.** Items that are avoided go quiet after 21 days. That removes shame, but
   it also removes the commitment, including commitments to other people. Behavioural activation treats relief
   from avoidance as what keeps avoidance going.
4. **The main capture path does not work on the stated machines.** Pasting a Webex message needs Webex and Rackmac
   on the same machine. They are not.
5. **The design has grown large.** It has about 26 model features, four kinds, three marks and nine or so views.
   The notes warn that organising the tool can replace doing the work. Nothing in the design measures whether any
   feature helps.

Reading the papers in full added three points that the abstracts hid. All three come from studies of students or
general volunteers, so their use here is **[my inference]**.

- **The largest effects on resuming were at the end of the interruption, not the start.** In one experiment with 24
  students, a plain marker at the end raised resumption from about half to about nine in ten. The evidence report
  cites this paper for its theory, but the design shows nothing at that moment (idea N14).
- **A plan the person makes and then holds alone did nothing** in a careful experiment with 177 students. The
  authors list the lack of any record or reminder as one of three possible reasons. The tool can be the one that
  holds the plan (idea N16).
- **People kept up the light, person-led part more than the heavy programme.** In the one adult ADHD trial, the
  whole package did not beat usual care. Within it, small self-set goals with a five-minute call every two weeks
  had better uptake than the group training. That is uptake, not proven benefit. Self-help that adds homework
  becomes "another task on the list" (ideas N17, N18).

The new ideas in §3 mostly need no model at all. Where a model helps, a small local one covers most of it; a large
hosted model adds the most where many notes must be read together.

## 1. Where I see it differently

### 1.1 Claims that go beyond the cited evidence

| # | Claim (where) | What the sources support | Consequence |
|---|---|---|---|
| C1 | Time-based remembering is "reliably impaired" and event-based "much less so"; this is "the strongest finding" (design §5.1). Time-based was impaired "in every study" (design §10). | `mechanisms-of-difficulty.md` Q1: one adult study of 50 shows the split (Altgassen 2014). The largest adult study, preregistered, found neither impaired (Jylkkä 2023: time-based d = 0.11, event-based d = 0.15, n = 112 vs 255; read in full). But that study kept only people with at most moderate depression and anxiety, relied on self-reported diagnosis, and its time task was near ceiling with a clock on demand. It cannot speak for people who have ADHD together with depression or anxiety. In both groups about 40% of event cues were missed. The note's own words: "event-based PM is fine in ADHD" is "not supported". There is no adult meta-analysis. | The kinds in §5.1 are a reasonable bet, but they are not "supported in principle". The row in §10 should read "mixed; lab tasks may not capture it". An event trigger is not safe by itself: most people miss many event cues. |
| C2 | "The adult ADHD evidence makes one point repeatedly: the weak link is forming the plan" (FOCUS-EVIDENCE). | One study of 45 unmedicated adults with ADHD and 45 controls (Fuermaier 2013; read in full). "Planning" there is how detailed a spoken plan was for a set of lab errands, scored by raters (d = 1.60). It is not a measure of turning a vague work commitment into a next step. People with current depression were excluded. Remembering the plan and carrying it out also differed. Acting on a cue was 40% vs 56%, not significant. | The finding is real but narrow. "Starting is a planning problem" is one reading. A direct test of teaching people to plan better found no effect on procrastination (§2.4). |
| C3 | Automatic cues "worked better than notes alone" (design §3.2); they "roughly doubled resumption success" (FOCUS-EVIDENCE). | Parnin & DeLine 2010 had 15 professional programmers. The authors' slides give the completion difference as "chi, p < 0.1" and say resumption speed showed "no significance". (Slides and abstract read; the paper itself was not.) | Automatic breadcrumbs are still sensible. The claim should be "one small study, not significant at the usual level". |
| C4 | Park and resume is "Supported" by a meta-analysis (design §10). | The 2021 meta-analysis pools 33 lab experiments with seven kinds of intervention. Neither the notes nor this review could establish which kinds carry the effect. The lab interruptions last seconds to minutes. | The step from "seconds in a lab" to "a memo picked up the next day" is an extrapolation. The evidence report says so; the design's table does not. The primary studies I read in full also say where the help comes from, and it is not where the design puts it (§2.1a). |
| C5 | Showing only the first step, the ten-minute limit, the 21-day set-down, three shelf rows and the three-minute idle trigger. | No source is cited for any of the numbers. The ten-minute limit is popular advice (the "five-minute rule" family) with no trial in the notes. | These are settings to tune, not findings. Say so in the design. |
| C6 | "Shame leads to withdrawal when a failure looks beyond repair" is used to justify R2, R5 and R10. | Leach & Cidam 2015 pooled studies of shame as a felt emotion after moral and performance failures. No study in it is about interface labels. This review could not check which kinds of failure were coded. | The reports label this "indirect". R10 in the design reads as if it were established. |
| C7 | R1's "Why" and §10's "Supported": no notifications. | The cited studies show that alerts from communication channels cost attention in students and volunteers. None compares a pushed reminder with a quiet one for remembering to do something. Trials of memory aids in clinical groups mostly test pushed prompts (§2.2). | R1 rests on the person's stated preference. That is a good enough reason. The evidence does not add to it: quiet cues are untested. |
| C8 | The Later jot is "the ADHD therapies' distractibility delay and anxiety therapy's worry postponement in one gesture" (design §4.1). | The clinical note says the details of distractibility delay were "not verified from primary text". Worry postponement has small effects, and its tested form includes a set time to return to the worries. The design drops the set time. In the study the design cites for capture (Masicampo & Baumeister 2011; read in full), writing unfinished tasks down without a plan did not quiet them; only a plan saying when and where did, and the plan did not lower anxiety. | The jot is cheap and harmless. It is an adaptation, not the tested technique. A jot with no "when" should not be expected to quiet the thought. |
| C9 | "A few scheduled check windows fit the evidence better" for Webex (FOCUS-EVIDENCE). | One trial (Fitz 2019), in which some authors had ties to the app. Non-clinical sample. | Fine as a suggestion. It is one study. |

### 1.2 Contradictions between sections and rules

| # | Contradiction | Where |
|---|---|---|
| X1 | R3 says "+N more" is "the one count this mode shows". The daily card shows "2 jots from yesterday", and Just one may offer "three admin items, about ten minutes each". | R3; §4.3; §5.1 |
| X2 | "The app does not rank the person's work." But the home view "prefers substantive work", Just one offers "the smallest parked item", and M9 prepares "the most likely next task". Each is a ranking. | §4; §5.1; §6; §7.2.2 |
| X3 | The app must not detect a bad day (§7.1), and offers no check-ins (§6). But it acts differently "on a low-capacity day", after "a bad stretch", and never "in the middle of a productive run". Either the person declares the state or the app infers it. The design says neither. | §4; §5.1; §6; §7.1 |
| X4 | Start Clean is offered on a Monday or the first of a month, but "never" to someone "in the middle of a productive run". So the app must decide what a productive run is. That is the same unstated judgement as X3, and it is a judgement about the person. | §4 |
| X5 | "Saving, closing or ticking the task clears" an automatic breadcrumb. People save by habit when they are interrupted, and Park itself saves. Saving is not finishing. | §3.1; §3.2 |
| X6 | An automatic breadcrumb is made whenever a document edited in the last few minutes is left: by a tab switch, a loss of focus or three idle minutes. The shelf shows three. Work that moves between a few documents will make several breadcrumbs an hour, so the shelf becomes a list of what was recently touched. | §3.2; §3.3; R3 |
| X7 | The evidence report says the tool should draft if-then plans tied to the person's own events ("after the 10:00 meeting"). The design's §10 row says "M4 drafts the plan". M4 drafts steps, not if-then plans. Nothing in the design ties a task to a meeting ending. | FOCUS-EVIDENCE; §7.2; §10 |
| X8 | The evidence report closes by recommending a personal experiment: track whether parked items get resumed. The design keeps no such record, and R2 forbids counts. | FOCUS-EVIDENCE conclusion; R2; §7.4 |
| X9 | "No model in Focus … infers a state from their writing." M14 rewrites a title because it reads as self-critical. M12 reads everything the person drafts, looking for promises. M1 reads the last 2,000 characters every few minutes. | §7.1; §7.6 |
| X10 | Waiting must not become a checking loop. M19 drafts a holding reply that creates a new dated promise each time. For someone who struggles to start, this converts one open item into a second deadline. | §5; §7.6 |
| X11 | Stale references. F-0 says "R1–R9" (there are 13). §7.4 says "M1–M7" (there are 20, plus L1–L6). The Waiting row cites M19 for a chaser message; M19 is a holding reply. | §5.1; §7.4; §8 |
| X12 | Capture by pasting a Webex message is a headline feature. Webex runs on the Windows machine; Rackmac was then macOS-first (now fully cross-platform, owner 2026-12-19, so Windows can run it). §9 Q7 asks which machine runs Rackmac but the phases do not depend on the answer. | §0; §5; §7.3; §9 |
| X13 | "It does not try to organize everything" (§0). The design then defines four kinds, three marks, a team list, matters, an inbox, Later, Parked, Set down, I owe, Waiting on, a done log and a daily card. | §0; §4–§5 |

### 1.3 Design choices I would make differently

**D1. Make cues salient, and say plainly that this is a trade.** The design chose quiet in every case: dim lines, a
card that any keystroke dismisses, a bar that goes away when typing starts. The mechanism note reports that cues which
are low in salience or outside the focus of attention fail in ADHD (Costanzo 2021, children). Read in full, that
study is more specific. With one target in the centre of the screen the ADHD group matched controls. With the target
in a corner, or with four targets to watch for, it did worse. Only in the ADHD group did merely holding the intention
lower accuracy on the main task. The interview study in the AI note (Chen 2026, a preprint) had 20 adults with ADHD
rate ideas: ambient transition cues got a median of 2 of 5, as "too subtle to notice". Another participant is quoted
as hoping "the system comes to me instead of me opening it". A person who opens the app and starts typing never
reads the daily card. Both sources are weak (47 children; 20 raters, self-report), so this is a caution,
not a finding. I would keep "no push", and change "quiet" to "one thing, in the centre, hard to miss": the card
stays until one deliberate key, and it sits where the cursor is. The Parked shelf is a sidebar list of up to three,
which is both the edge case and the several-targets case. **[single study]** each; both read in full.
**[my inference]** for the change.

**D2. Do not rely on the person looking at Rackmac.** Every cue assumes this. §9 Q1 asks whether it is true and
nothing waits for the answer. On a low-capacity day the person looks at Webex on the other machine and at meeting
notes. The meeting note is the one place the design can count on (§6). So the meeting note should carry the cue:
see idea N3. **[my inference]**

**D3. Hard deadlines should not depend on this mode at all.** A real legal date is shown only on a card that one
keystroke dismisses, in an app that may not be opened, with no alert by rule. The design should say that Focus is not
the system of record for deadlines, and name what is. If the owner wants deadlines here, R1 needs a stated exception
for them. **[my inference]**

**D4. Set down should not swallow commitments to other people.** R5 exempts only `due` dates. An item that came from
someone's message has a person waiting. After 21 days it vanishes without a word to them. Behavioural activation
describes avoidance as kept alive by the relief it gives; a tool that makes the avoided item disappear gives that
relief automatically. I would let items with no requester set themselves down as designed. Items with a requester
would instead come back once with a drafted hand-back or renegotiation line ("I can't get to this before X; who
else can?"). See idea N7. **[theory]** for the avoidance model; **[my inference]** for the rule.

**D5. One breadcrumb per document, and saving does not clear it.** A breadcrumb should be replaced, not added, when
the same document is left again. It should clear when the person parks something else on purpose, ticks the task, or
closes the document after a stretch with no edits. Tab switches inside Rackmac should not make one at all unless the
person stays away for some minutes. This fixes X5 and X6.

**D6. Let the person say what kind of day it is, once, with one key.** That resolves X3 without inference. "Light day"
is a mode the person turns on. It changes what Just one offers. It is not stored. Start Clean is offered only on
return after several days away, which the app can observe without judging the person (X4).

**D7. Say that the app ranks, and publish the rule.** A fixed, visible order is still a ranking. I would replace "the
app does not rank" with "the app orders by a simple rule the person can read and change". I would also question
"most recently parked first": it starves older items, which then set themselves down. Oldest parked first, or
round-robin, is as simple and does not hide the avoided item. **[my inference]**

**D8. Cut the first version to three things, and measure.** Park and resume, capture with a first step, and one next
step. Everything else waits until a private record shows the first three are used. The AI note quotes a participant:
"I sometimes spend more time organizing the to-do app than doing the task." The design has no way to learn that a
feature is not working. See idea N10.

**D9. Add something for finishing and sending.** The mechanism note rates "finishing/sending" as high cost in anxiety
when others judge the result. The design covers starting and resuming and has nothing for the last step. See idea N6.

**D10. Do not build Tier 3 drafting inside Focus.** L2 (memos, issue-spotting) is a different product with a
different risk. It also sits badly with "does not try to organize everything". Leave it to the Assistant design.

**D11. M1 should not run all day by default.** A model reading the last 2,000 characters every few minutes is the
continuous reading that can feel like being watched, and it costs battery. Draft the line when Park is pressed, from the
edit history, and accept a second of delay. Better: show the last edits themselves (idea N1) and need no model.

## 2. My own research

Method. I checked the claims the design leans on hardest against primary pages where they could be opened. I then
searched three literatures the notes did not use: rehabilitation trials of memory aids, procrastination treatment
trials, occupational studies of unfinished work, and how people use AI drafts. Searches were run by me and
by three search assistants with narrow briefs; I did not re-open every page they report. What could not be opened
is marked. Sources are given as author, year and journal so they can be looked up.

### 2.0 What was read in full

In the second pass I fetched every paper with an open copy and read it myself.

- **Read in full (17):** Fuermaier et al. 2013 (*PLoS ONE*); Jylkkä et al. 2023 (*Scientific Reports*); Costanzo et
  al. 2021 (*IJERPH*); Hanssen et al. 2023 (*Frontiers in Psychology*); Trafton et al. 2003 (*Int. J. Human-Computer
  Studies*); Dodhia & Dismukes 2009 (*Applied Cognitive Psychology*); Altmann, Trafton & Hambrick 2014 (*JEP:
  General*); Mark, Gudith & Klocke 2008 (CHI); Katidioti et al. 2016 (*Computers in Human Behavior*); Iqbal & Bailey
  2010 (*ACM TOCHI*); Masicampo & Baumeister 2011 (*JPSP*); Scullin et al. 2018 (*JEP: General*; text only, not the
  tables); Rozental et al. 2018 (*Frontiers in Psychology*); Gustavson & Miyake 2017 (*Learning and Individual
  Differences*); Valton et al. 2025 (*Psychological Medicine*); Gero et al. 2026 (DIS; main text, not the
  appendices); Chen, Meng & Nie 2026 (arXiv **preprint**).
- **Read in part (1):** Draxler et al. 2024 (abstract, method outline, discussion and limits; not the results
  tables).
- **Not open to me, so still abstract-level:** Parnin & DeLine 2010; Altgassen 2014 and 2019; Guo 2021; Leach &
  Cidam 2015; Blunt & Pychyl 2000; Wilson 2001; and the others marked "abstract" below.

### 2.1 Checks on the claims the design leans on hardest

| Claim | What I found | Label and how read |
|---|---|---|
| Time-based remembering is impaired in adult ADHD; event-based is spared | No adult meta-analysis exists (searched 2019–2026). Altgassen, Kretschmer & Kliegel 2014: 25 vs 25 adults, large time-based deficit, no event-based difference. Jylkkä et al. 2023 (*Scientific Reports*): preregistered, online, 112 vs 255; no deficit on time-based (d = 0.11) or event-based (d = 0.15) tasks, and no difference in clock checks. The group difference was more task-irrelevant actions (d = 0.34), and it did not survive a control for gaming hours. In the same study, a five-day diary of everyday memory slips differed a great deal (d = 1.39, self-report). About a fifth of the ADHD group had taken stimulant medication. **Limits I missed the first time:** the ADHD group was screened to at most moderate depression and anxiety (the authors call this a minority of the ADHD population), diagnosis was self-reported, the time task was near ceiling with a clock on demand, and both groups missed about two in five event cues. Using a strategy predicted the score in both groups, and people used one in under half the blocks. | [single study] each way; small sample for the positive one. Jylkkä read in full; Altgassen abstract only. The null does not cover ADHD with depression or anxiety. |
| Lab tests capture the everyday problem | Two full-text studies say they do not. Jylkkä 2023: no lab deficit, large diary difference. Hanssen 2023 (81 adults with ADHD, about a quarter with a depression or anxiety diagnosis): every neuropsychological test mean was in the normal range, while self-rated everyday executive problems were 2 to 2.5 standard deviations above the norm. | [replicated] across two samples, as a pattern; both read in full. **[my inference]:** design from the everyday reports, not from lab scores. |
| Cue position and number matter in ADHD | Costanzo et al. 2021: 24 unmedicated children with ADHD vs 23. One central target: no group difference. Four targets, or one target in a screen corner: ADHD worse (p = .02, p = .01). A large reward removed the difference. Holding an intention lowered main-task accuracy in the ADHD group only. | [single study], children, small; read in full |
| Poor everyday remembering explains part of ADHD procrastination | Altgassen, Scheres & Edel 2019: 29 vs 24 adults. Everyday prospective memory mediated the link between symptoms and procrastination. | [single study], small; abstract only |
| Resumption aids help (the 2021 meta-analysis) | Guo, Chen, Xie & Or 2021, *Applied Ergonomics*: 33 lab experiments, 49 interventions, seven types. Accuracy SMD = 1.03; resumption lag SMD = −0.51. The abstract says effects varied by type of intervention and type of task. I could not get the per-type results. | [meta-analytic]; search summary of the abstract only |
| Automatic cues beat notes for resuming | Parnin & DeLine 2010: 15 professional developers, a two-hour session. Completion about 2 to 1 for either cue over notes, "chi, p < 0.1". Resumption speed: "no significance". People rated the timeline cue highest. | [single study], small; authors' slides and abstract, not the paper |
| Shame leads to withdrawal only when failure looks beyond repair | Leach & Cidam 2015: when failure was more reparable, shame went with constructive approach (g = .47); when less reparable, the link was negative (g = −.34). These are the main analysis; the existing reports quote the supplementary one (.44 and −.08). The studies are about felt shame after failures, not about interfaces. I could not check what kinds of failure were coded. | [meta-analytic]; search summary of the abstract only |
| Writing a plan for an unfinished task quiets it (Masicampo & Baumeister 2011) | Read in full: six small studies from one lab, several tests near p = .05. The condition with the most intrusive thoughts was the one where people wrote their undone tasks down and why they mattered. Only a plan that said how, when and where removed the intrusions; listing options without choosing did not. The relief went with plans that were later carried out. Planners were as anxious as non-planners. A second study points the other way on plain listing: writing a thorough to-do list at bedtime shortened the time to fall asleep in 57 healthy students on one lab night (Scullin 2018, d = .63), while listing completed tasks tended to lengthen it (p = .07). No replication of either found. Field studies at work are mixed. Smit 2016 (103 employees): making plans for unfinished goals helped detachment only in a subgroup. van Eerde et al. 2023 (two-week field experiment): goal setting with or without if-then plans did not help detachment, and hurt habitual planners. Uhlig et al. 2023 (N = 208): weekly planning reduced unfinished tasks and rumination. | Mixed [single study] results. Masicampo and Scullin read in full; the field studies are abstracts. **[my inference]:** capture is not closure, and the design should not claim that capture lowers anxiety. |
| Timing matters when a prompt is shown | Iqbal & Bailey 2010, which summarises the authors' own 2008 user study (16 students, two-hour open tasks): holding a prompt until the next task boundary cut self-rated frustration by about 20% and reaction time by 25%, for a mean delay of about 90 seconds. People wanted task-related items at small boundaries, while still in the task, and unrelated items at large ones. Automatic boundary detection was poor: system and users agreed on about 40%. Okoshi et al. 2015 (lab 37, field 30): lower workload at boundaries, but only in a post-hoc subgroup. | [replicated] in direction; small samples, self-report. Iqbal & Bailey read in full; Okoshi abstract only |
| Choosing when to look at a waiting item is free | It is not. Katidioti et al. 2016 (28 and 21 students): people picked good moments for a waiting chat (95% at low-load points). The same interruptions pushed at those same moments were still cheaper, by about one second each. Pupil data put the cost in the decision to switch. Time to resume was the same. | [replicated] within one paper; small, healthy, a one-second effect; read in full |
| The cost of interruption is stress, not 23 lost minutes (a point the design and its notes already make) | Confirmed. Mark, Gudith & Klocke 2008 (48 people, mostly students, simulated email work): interrupted work was finished faster, with shorter emails and the same errors. The cost was self-rated: stress, frustration, time pressure and effort all rose within about 20 minutes. | [single study]; read in full. The design has this right. |

### 2.1a What the interruption experiments say, read in full

The design cites this literature for park and resume. Three of its primary studies are open, and I read them. All
used students or lab staff, artificial tasks, and interruptions of seconds to two minutes.

- **People rarely prepare by themselves, and what they note is what they can see.** Trafton et al. 2003 (n = 17):
  given eight free seconds before an interruption, people prepared on fewer than half of the occasions (13.5 of 30),
  and on 3 of 30 without the pause. 62% of what they noted looked forward ("when I come back, adjust…"). 79% referred
  to things visible on the screen. The pause helped resumption only in the first of three sessions, and cost more
  time than it saved. A rich alert at the moment of leaving crowded out the preparation. **[single study]**, small.
- **The strongest effects are at the end of the interruption.** Dodhia & Dismukes 2009 (n = 88 and 24): after an
  interruption of under two minutes, students went back to the interrupted task only 48% of the time. A four-second
  pause before the interruption raised this to 65%. A written reminder at that point did no better than the blank
  pause. A pause of 8 to 12 seconds after the interruption gave 88%. The plain words "End of interruption" on the
  screen gave 90% against 52%. The authors' account: the end of an interruption is not a distinct event, and the next
  demand arrives at once. The two experiments tested different things (pauses in the first, the label in the
  second, n = 24), so each result is a **[single study]**; they agree only on where the effect sits. One lab.
- **People come back to the wrong place without noticing.** Altmann, Trafton & Hambrick 2014 (n = 300): an
  interruption of 2.8 seconds doubled, and 4.4 seconds tripled, errors of place on the first step back. There was
  little or no slowing. The errors were near misses: one step back or one step forward. A sheet with the procedure
  stayed in view and did not prevent them. **[single study]**, large.

What this means for the design, **[my inference]**:

- The design puts its effort at the moment of leaving (the breadcrumb) and shows "nothing at the moment of leaving",
  which fits Trafton. But it shows a return cue only after more than an hour away, as a quiet top line. Dodhia's
  result says the end of the interruption is where a marker pays most. See idea N14.
- Automatic capture matters more than the manual line, because people mostly do not prepare. What to capture is what
  was visible. That supports N1.
- A five-minute threshold for a breadcrumb misses the short glance away, which is enough to lose the place. A cheap
  place mark that is always there covers it. See idea N15.
- None of this was tested in ADHD, depression or anxiety, or over hours. It remains an extrapolation, as C4 says.

### 2.2 Memory aids in rehabilitation: a literature the notes did not use

The notes mention this field once (a 2012 review). It is the largest body of trials on technology that helps people
remember to act. Populations are brain injury, multiple sclerosis and schizophrenia, not ADHD.

- **Pager and phone prompts work in these groups.** NeuroPage (Wilson et al. 2001): randomised crossover, 143 people
  with brain injury; over 80% of completers achieved more everyday tasks with a pager. **[single study]**, large;
  abstract only. Jamieson et al. 2014: seven group studies, n = 147, technology versus control d = 1.27, study quality
  low. **[meta-analytic]**; abstract only. A trial in multiple sclerosis (Goodwin et al. 2020, n = 38) found fewer
  forgotten diary items with reminder texts (9% vs 31%), and no change on a memory questionnaire. **[single study]**
- **No trial isolates the push.** Every "electronic beats paper" comparison changes the device and the training along
  with the alert. One small trial (McDonald et al. 2011, n = 12) credits active reminders for a calendar beating a
  diary. One trial of a device found no advantage over paper (De Joode et al. 2013, n = 34). I found no trial of an
  ambient or always-visible cue at all. **[my inference]** from the above: the evidence that exists is for pushed
  prompts; quiet cues are untested, not disproven.
- **In adult ADHD, reminder results are mixed.** Text reminders did not change use of an online programme (Nordby et
  al. 2022, n = 109) and an app did not improve medication adherence (Carvalho et al. 2023, n = 73). A text-message
  programme went with more timely refills, without randomisation (Biederman et al. 2019, 2020). **[single study]**
  each; abstracts. No trial of wearable prompts in adult ADHD was found.
- **Goal Management Training in adult ADHD:** the one randomised trial (Hanssen et al. 2023, n = 81, preregistered)
  was null on its main outcome. Sixteen hours of group training plus goal setting did not beat usual care on
  self-rated everyday executive function at eight months (p = .29). Anxiety fell more in the trained group
  (p = .014), in an analysis the authors call exploratory; depression did not differ. Only 49% of the trained group
  returned the last questionnaires; people in both groups often said they had lost the paper forms or forgotten
  to return them. **[single study]**; read in full.
- **The light part of that trial held up better than the heavy part.** Each person set one to three small, countable
  goals of their own (for example, "out of bed before nine o'clock 5 days per week"). For each goal, five levels of outcome were written
  down in advance, from "much less than expected" to "much more". A five-minute phone call every two weeks asked
  which level had been reached. 87% of goal-setters kept answering, against 78% attending the group. Goal attainment
  rose by about two standard deviations, with no control group for that measure. These calls were part of the arm
  that did not beat usual care on the main outcome, so the figures show that people kept it up, not that it worked.
  **[single study]**, uncontrolled for this part; read in full. **[my inference]:** a small goal, a miss that is
  defined in advance as a level and not a failure, and a short regular check by a person are worth trying because
  people stayed with them. Software can supply the first two and prepare the third (ideas N17, N18).

What this means for the design, **[my inference]**: R1 cannot claim that quiet cues are the evidence-based form of reminding. The honest
statement is that the person finds alerts stressful, that no one has tested quiet cues, and that the design is
betting on them.

### 2.3 Drifting off the task, and cues with no content

- Periodic tones or "STOP" texts that carry no content improved goal-directed performance in brain injury (Manly et
  al. 2002, n = 10; Fish et al. 2007, n = 20). A larger trial replicated this only in the per-protocol analysis
  (Gracey et al. 2017, n = 74). **[replicated]** weakly; small samples; abstracts.
- No trial of such cueing in ADHD or depression was found. Adults with ADHD do show goal-neglect errors on a
  multi-task test (Torralva et al. 2013, 117 vs 21). **[single study]**; abstract only.
- For the design: a tone is ruled out by R1. A line that stays in view (idea N2) is the quiet version, and it is
  untested. **[my inference]**

### 2.4 Procrastination treatment trials, and what makes a task feel bad

- **Treatment effects are real but uncertain in size.** Three meta-analyses disagree: g = 0.34 from 12 randomised
  trials (Rozental et al. 2018; read in full), "large" (van Eerde & Klingsieck 2018), and g = 1.18 (Malouff & Schutte
  2019). Samples are mostly students who referred themselves. None is clinical. **[meta-analytic]**
- **Inside the one I read in full, the picture is thinner than g = 0.34 suggests** (Rozental 2018). The largest arm
  had 50 people and the smallest 6. Five of the 21 comparisons favoured the untreated group. For cognitive behaviour
  therapy the pooled effect was g = 0.35 and not significant (p = .06); the often-quoted 0.55 appears only after one
  study that went the wrong way is dropped, and the authors call it "tentative at best". Brief goal-setting and
  self-control methods ranged from g = −0.40 to 1.42. No trial screened for a diagnosis, and none was in ADHD. In one
  trial self-esteem was lower after group treatment than on the waiting list. The authors report that many
  participants could not keep up, because the treatment "became yet another task on their long list", and that in
  one later trial people using unguided self-help got worse again afterwards while those in a group did not. **[meta-analytic]**, small and
  biased trials. **[my inference]:** anything the tool adds must not be homework; and a screen that makes someone
  look at their own postponing may do harm.
- **Feelings are a tested lever.** Training emotion-regulation skills reduced procrastination in one randomised trial
  (Eckert et al. 2016, wait-list control). **[single study]**; abstract only. The abstract-level summary I had gave
  N = 148 students; the meta-analysis I read in full lists this trial as 44 treated and 39 waiting, from the general
  population. I could not open the paper to settle it. This supports the
  mood-repair account in the notes. **[my inference]:** under "no therapy", the tool cannot train this. It can only
  avoid making the feeling worse.
- **What makes a task aversive changes by stage.** In a study of students' own projects (Blunt & Pychyl 2000,
  n = 161, correlational), boredom, frustration and resentment mattered at every stage. Low personal meaning marked
  the early stage. Lack of structure marked the stage of doing, not of starting. **[single study]**; secondary. **[my inference]:**
  "add structure to help starting" has less support than the design assumes; structure may matter more for keeping
  going.
- **Plans and deadlines are weaker than the headline number.** The design's reports cite d = 0.65 for if-then plans.
  In later tests, neither specific goals nor if-then plans reduced academic procrastination (Gustavson & Miyake 2017,
  n = 177; read in full). Scheduling prompts gave a precise null for a repeated behaviour (Carrera et al. 2018,
  n = 877). A 2026 replication of the classic study on self-imposed deadlines failed (Hyndman & Bisin 2026; abstract).
  **[single study]** each. **[my inference]:** if-then plans seem to work for one-off acts more than for habits.
- **What the Gustavson & Miyake experiment shows in detail.** Students made goals for their three worst areas. Half
  shaped them into specific, measurable, time-bound goals. Half wrote if-then plans against named temptations. An
  experimenter checked each one. About two and a half weeks later nothing differed: not procrastination, not goals
  met, not temptations resisted, and no subgroup beyond chance. The people who did the exercises had expected them to
  help more (p = .033 and p < .001). What did predict outcomes was baseline procrastination, motivation for the
  specific goal, and (weakly) how well people still remembered their own goals. The authors name three limits that
  might explain the null: the exercise was short, they did not give "any records or reminders" of the goals and
  plans, and the outcomes were self-report. Two more limits: the plans were for resisting temptation,
  not for starting; and everything was self-report in students. **[single study]**; read in full.
  **[my inference]:** a plan that only the person holds is weak. Shaping a goal is not a help by itself. And liking a
  planning screen is not evidence that it works.
- **Easy tasks first has a cost.** In six years of hospital data, doctors under load chose easier cases; throughput
  looked better and performance was worse once difficulty was counted (KC, Staats, Kouchaki & Gino 2020).
  **[single study]**, large, not about office work; abstract only. **[my inference]:** this bears on the design's "three admin
  items" offer for light days: fine as a floor, risky as a habit.
- **People underestimate how long their own tasks take, and recalling similar past tasks removes the bias** (Buehler,
  Griffin & Ross 1994, five studies). **[replicated]** in general samples. No such study in adults with ADHD was
  found. This is the basis for idea N9.

### 2.5 Defaults, blank pages and who owns the draft

- **Defaults shift choices.** A meta-analysis of 58 studies found d = 0.68, with very large variation between studies
  (Jachimowicz et al. 2019). **[meta-analytic]**; search summary only. None is about starting work. Using it for
  idea N4 is **[my inference]**.
- **No experiment shows that a provided draft makes people start sooner than a blank page.** I looked and found none.
  The well-known writing experiment measured total time, not starting. **[my inference]:** the design's M9 and M18
  rest on a plausible idea with no direct test.
- **AI drafts reduce the sense of ownership; help with planning reduces it least.** Gero et al. 2026 (peer-reviewed
  conference, n = 253 paid online writers, a 300-word essay; read in full). Ownership on a 7-point item: 6.74 with no
  AI, 6.30 with idea help while planning, 5.57 with revision suggestions, 4.29 with an AI draft built from the
  writer's own outline. With that draft, people credited 27% of the ideas to the AI, more than with idea help (11%).
  Fluent text carries the sense of whose ideas they are. One participant: "The outline was mine, but the voice, the
  writing style, was not." **[single study]**
- **The same study shows what the draft buys.** Only the AI draft raised quality (7.27 of 9, against 5.69 to 5.85),
  and it cut time from about 25 minutes to 14. Quality was graded by a model calibrated on 30 human-graded essays and checked on 20 more, with a rubric
  that favours fluency. Idea help was ignored by 35% of people and often found redundant by the rest. In every
  condition about 90% of the draft's wording survived into the final text: whoever writes the first draft has mostly
  written the last one. **[single study]**
- **Felt control is what carries ownership.** Draxler et al. 2024 (n = 30 and 96, invented postcards; read in part):
  ownership rose with how much the person felt they led, not with the method as such. Few people named the AI as an
  author in a free-text field; most did when a menu offered it. **[single study]** A widely reported brain-imaging
  study on this topic is a **preprint** with 54 participants and published criticism; I give it no weight.
- For the design, **[my inference]**: there is a real trade, and the person should choose per document. For work
  they will sign and defend, help before the draft (questions, an outline from their own notes; idea N5) and after it
  (marked suggestions). If a draft is given, give it as rough points that must be rewritten, as the Gero authors
  suggest. For low-stakes text a full draft (M18, L2) is the faster path, and the design should say what it costs.
  Because the first draft anchors the last, a later "review the AI's draft" step is a weak safeguard.

### 2.6 AI help, what people ask for, and effort in depression

- **No controlled trial of an AI assistant for task support in ADHD, depression or anxiety was found.** The work so
  far is interviews and design concepts.
- **What adults with ADHD said they want from AI** (Chen, Meng & Nie 2026; arXiv **preprint**; 22 interviews and 20
  other adults rating 13 concepts; self-report, no working system; read in full). Rated highest: a plan with two
  levels, an ideal one and a baseline one, where meeting the baseline counts (median 4.5 of 5); a quiet presence
  while working (4.5); and two ideas that need the tool to read the person's state, which this design rules out.
  Rated lowest: ambient cues at transitions (2), a check on feelings before accepting a task (2), and a debrief after
  an abandoned task (2.5). Views split on nudges based on patterns ("feels like it's watching me"). Quotes that bear
  on this design: "I hope the system comes to me instead of me opening it." "Every time I write a plan, I get anxious
  because I know I won't follow it." "I want it to suggest, not decide." **[single study]**, preprint, preferences
  only. **[my inference]:** the two-level plan is the permitted form of what people asked for, if the person declares
  the level. Planning screens are themselves a source of anxiety and a place to hide from the work.
- **In depression, what differs may be the decision to accept effort, not how effort is priced** (Valton et al.
  2025, *Psychological Medicine*; 41 currently depressed, 46 remitted, 36 relatives, 57 controls, all unmedicated;
  read in full). People accepted or refused offers of reward for squeezing a grip. Depressed and remitted groups
  accepted fewer offers overall. In the model, only the general tendency to accept differed; sensitivity to reward
  (p = .81) and to effort (p = .94) did not. Limits: the effort was physical; the clearest contrasts were with
  relatives, and currently depressed against plain controls is not reported as significant alone; no parameter tracked symptom
  scores; the authors call the result "not entirely straightforward to interpret". They point to acting on
  "pre-planned commitments rather than internal states". **[single study]** **[my inference]:** if this holds for
  mental work, making a step smaller acts on the part that is not different. Removing the moment of deciding acts on
  the part that is. This is the reasoning behind N4, and it is a weak base for it.
- **Making people decide before they see the AI's answer** reduced over-reliance on one measure, did not improve
  accuracy, and was disliked (Buçinca et al. 2021, n = 199). **[single study]** It is not a free fix.

### 2.7 What I could not find or check

- Any adult meta-analysis of prospective memory in ADHD.
- Any trial of ambient or always-visible reminders, in any group.
- Any study of interruption and resumption in people with ADHD, depression or anxiety.
- Any test of "draft versus blank page" on starting.
- The full text of the papers not listed in §2.0. Publisher pages blocked them, so those claims rest on abstracts.
- Any full-text study above, other than Fuermaier, Jylkkä, Costanzo, Hanssen and Chen, that used an ADHD sample. The
  interruption, planning and writing studies are of students and general volunteers.
- I searched the open web and PubMed. I did not search PsycINFO, Embase or the ACM library directly.

## 3. New design ideas, starting from the mechanisms

### 3.1 Why each thing is hard

"Start", "resume" and "track" mean starting a task, coming back to an interrupted one, and keeping track of
commitments. The strength label is for the mechanism, not for any software fix.

| # | Mechanism | Condition | Hurts | Strength |
|---|---|---|---|---|
| K1 | Forming a concrete plan from a vague commitment | ADHD; also depression through weaker executive function | Start | [single study] in adult ADHD (n = 90), and what it measured is how detailed a spoken lab plan was; [meta-analytic] for executive function in depression |
| K2 | Noticing, unprompted, that now is the time | ADHD; but also everyone: controls missed about two in five event cues in two studies | Track, resume | Mixed in the lab: [single study] for (n = 50), larger [single study] against (n = 367) in a sample without much depression or anxiety. Large in everyday self-report in both |
| K3 | The goal fades during an interruption | Everyone; costlier with weak working memory | Resume | [replicated] in lab tasks; [meta-analytic] for aids |
| K4 | Drifting into task-irrelevant actions (goal neglect) | ADHD | Resume, start | [single study] (Jylkkä 2023), and the effect did not survive one control |
| K5 | A far-off payoff is worth little now | ADHD | Start | [meta-analytic] (delay discounting) |
| K6 | Poor sense of how long things take and have taken | ADHD | Start, track | [meta-analytic] overall; adult evidence mixed |
| K7 | The task feels bad, and delay repairs mood now | All three | Start | [meta-analytic] for task aversiveness as a predictor; [theory] for mood repair |
| K8 | A default of "no" to effort: the decision to accept differs, the pricing of effort does not | Depression, current and remitted | Start | [single study], physical effort only (Valton 2025; read in full) |
| K9 | Low belief that acting will work | Depression; ADHD after repeated lapses | Start | [meta-analytic] as a predictor of procrastination |
| K10 | Unclear what "done" or "good enough" means | Anxiety; also depression | Start, finish | [meta-analytic], correlational (intolerance of uncertainty) |
| K11 | Worry takes up working memory | Anxiety | Resume, track | [meta-analytic], correlational |
| K12 | Checking and reassurance keep anxiety going | Anxiety | Track | [theory]; clinical standard, not sourced in the notes |
| K13 | A visible backlog reads as failure, and avoiding it brings relief | Depression, anxiety | Start, track | [theory] plus indirect meta-analytic work on shame |
| K14 | Re-orienting after a switch is slow | ADHD | Resume | [single study] |
| K15 | Coming back to the wrong place without noticing | Everyone, after even a few seconds away | Resume | [single study], large, students (Altmann 2014) |
| K16 | The end of an interruption is not marked, and the next demand arrives at once | Everyone | Resume | [single study], two experiments with different manipulations, students (Dodhia & Dismukes 2009) |
| K17 | Holding an intention in mind taxes the current task | ADHD | Track, resume | [single study], children (Costanzo 2021) |
| K18 | Deciding when to look at a waiting item costs something each time | Everyone | Track | [replicated] within one paper, about one second per switch (Katidioti 2016) |

**How they combine.** **[theory]**, as the notes also say; no study measures it. ADHD supplies the lapses (K1–K6).
Depression makes each restart cost more (K8, K9). Anxiety makes what has piled up threatening to look at (K10–K13).
Each lapse adds to the pile, so the three feed one loop.

The combination also creates one conflict the existing reports settle too quickly. ADHD needs cues that are **salient**
(K2, K4). Anxiety is hurt by cues that are **unpredictable and uncontrolled**. The reports resolve this as "quiet".
But salient and predictable can go together: a cue can be large and plain, and still appear only at moments the
person chose and expects. The ideas below use that.

### 3.2 What software can take over, make cheaper, or change

"Take over" means the person no longer does it. "Cheaper" means less effort for the same act. "Change" means a
different, easier act replaces it.

| # | Take over | Make cheaper | Change the problem | Small local model (4–20B) | Frontier hosted model |
|---|---|---|---|---|---|
| K1 | Draft the next physical action | One-key accept | From "plan" to "pick one of three" | Three steps from the task and its source text | A whole plan across the matter's notes, with owners and order (F1) |
| K2 | The clock. The computer never forgets a date | — | From "remember at a time" to "meet it at something I already do" | Not needed. Spots "by Friday" in a paste; code does the date | Finds commitments and dates scattered across many notes (F2) |
| K3 | Record place, last edits and next line | — | From "recall" to "read" | One line from the last edits; optional | "Where this stands" for work untouched for weeks, across documents (F3) |
| K4 | — | Keep the current intent in view | From "hold the goal" to "glance at the goal" | Not needed | Not needed |
| K5 | — | Make the first step produce something visible at once | From "finish the memo" to "one sentence exists" | Not needed | A rough full draft exists in a minute (F4); see the ownership cost in §2.5 |
| K6 | Measure elapsed time; estimate from the person's own history | — | From "guess" to "read a range" | Not needed | Not needed |
| K7 | Nothing. Software should not manage feelings (constraint) | Avoid adding to the bad feeling; give structure once work is under way (§2.4) | From "write" to "answer" | Three questions from one message (N5) | Better questions that use the whole matter; can keep a short exchange going (F5) |
| K8 | — | Remove the decision to start | From "start?" to "already open; continue?" | Not needed | Prepares the workspace with the relevant earlier passages pulled in (F6) |
| K9 | — | Smaller steps | — | Not needed | Not needed |
| K10 | Extract what was asked for | Show it beside the draft | From "is this good enough?" to "does it cover these three asks?" | Picks the asks as quotes from one message (N6) | Checks a draft against the asks and names what is missing (F7); a reassurance risk |
| K11 | Hold the thought | One key | Already in the design (Later) | Not needed | Not needed |
| K12 | — | No status to refresh | Already in the design | Not needed | Not needed |
| K13 | — | Show one item | From "avoid or face it all" to "hand it back in one line" | One hand-back sentence (N7) | A weekly pass over everything set down, proposing drop, hand back or keep (F8) |
| K14 | Reopen the place | — | Already in the design (Park) | Not needed | Not needed |
| K15 | Mark the last place edited, always | — | From "where was I?" to "there" | Not needed (N15) | Not needed |
| K16 | Mark the end of the interruption | — | From "remember to go back" to "read one line" | Not needed (N14) | Not needed |
| K17 | Hold the "when" as well as the "what" | One field at capture | From "watch for the moment" to "the tool shows it at the moment" | Not needed; may turn "after the call with X" into a trigger the tool can see (N16) | Not needed |
| K18 | Choose the moment: the tool raises the item at a boundary | — | From "decide when to check" to "it comes to me at a break" | Not needed (N14) | Not needed |

Half the rows need no model in either tier. Those can be built first, and they keep working on a day when the
model is off.

### 3.3 The ideas

Each idea is marked **new**, or names the design feature it changes. All are **[my inference]** unless a source is
given in §2.

**N1. Replay the last edits on resume (K3, K14). New; replaces M5 and most of M1.** On resume, the last few edited
sentences are tinted in the document and listed in order beside it. This is the "chronological, concrete" cue from
the programming study, built from the text engine's edit history. It needs no model, so it works on both machines
and keeps working with the model off.
- *Small local model:* optional one-line summary of those edits. Never required.
- *Frontier model:* adds little here.

**N2. A pinned intent line (K4). New.** When a task is started, one line stays at the top of the document: the first
step, in the person's words. It does not go away on typing. It changes only when the person changes it or ticks the
step. It answers "what was I doing?" at a glance after a drift. No model. It is untested: the cueing trials in §2.3 used
tones, in brain injury. It is one item, in the line of sight, which is the condition where the children with ADHD in
Costanzo 2021 did as well as controls.

**N3. The meeting note carries the cue (K2). New; builds what X7 says is missing.** Meetings are attended even on the
lightest days, so a meeting note is opened. Two additions:
- At the top of a new meeting note: at most one line, "After this meeting: …", holding the parked item or next step.
  The end of a meeting is a boundary the person meets anyway, so the cue is an event, not a time.
- When a meeting note is left: Find Action Items (M3) runs, and the person's own items from that meeting are offered
  once.
- *Small local model:* M3 only. *Frontier:* not needed.

**N4. Open in place (K8). New; changes R12's home view.** When the window comes forward, Rackmac is already in the
parked document, at the place, with the intent line showing. No home card and no Start button stand between the
person and the work. Doing nothing means continuing; leaving takes a key. Defaults shift choices on average
(§2.5), and this removes the yes-or-no moment where a default of "no" bites. The depression study in §2.6 found
that the yes-or-no decision is what differed, not the weighing of effort; that was physical effort in a lab, so it
supports this idea only loosely. A Start button is an offer that can be refused. It must be predictable: always the
same rule, shown in settings, so it does not surprise. No model.

**N5. Three questions instead of a blank page (K1, K7, K10). Changes L6 and M18; moves the idea from hosted to
local.** For a task with a source message, the model asks three short questions drawn from that message ("Which of
his two changes do you accept?"). The person answers in fragments. The answers become the headings and first lines.
Answering is easier than composing, and the person's words, not the model's, become the draft. Help with planning
costs the least sense of ownership, and AI-written drafts the most (§2.5). A wrong question costs
a second to skip, so this is safe work for a small model in a way that drafting text is not. Two cautions from the
full text of that study. A third of people ignored idea help, and it did not raise quality; the gain here is
getting started, not a better text. And where the person does want a draft, give rough points to rewrite, not
finished sentences.
- *Small local model (9B class):* questions from one source text. Needs its own invented evaluation set, since no
  benchmark covers this.
- *Frontier model:* better questions across several documents.

**N6. "What was asked" beside the draft (K10). New; fills the finishing gap in D9.** When a task came from a pasted
message, the asks in it are listed beside the draft as short quotes from the message. Before sending, the person
ticks them. The tool never says whether the draft is good. It runs once and has no "check again" button, so it cannot
become a reassurance loop (K12).
- *Small local model:* picks spans from the source; see N11.
- *Frontier model:* not needed.

**N7. Hand it back instead of setting it down (K13). Changes R5 and M19.** An item with a requester, untouched for the
set-down period, comes back once with a drafted line the person can copy into a reply: a hand-back, a later date, or a
request for someone else to take it. Sending it closes the item honestly. This replaces avoidance with a small act
that ends the commitment, which is what behavioural activation asks for.
- *Small local model:* drafts one sentence from the task title and requester. *Frontier:* not needed.
- With no integrations, the person copies the line into Webex or email by hand.

**N8. Capture on the other machine with a plain file (K2; fixes X12). New.** The inbox is a Markdown file. On the
Windows machine, any editor can append a line to it if the folder is shared. No Rackmac on Windows is needed, and no
integration. The open question is where the shared folder lives.

**N9. Time from the person's own history (K6). New.** While a task's document is in front, the tool records minutes.
When a similar task is started, it shows a range: "tasks tagged redline took 20–45 minutes". No model. It is a record
of work behaviour on a work machine, so it is off by default and stored with the notes.

**N10. A private record to test the tool (X8). New.** Two numbers, kept locally and shown only on command: the share
of parked items resumed within a day, and the share of first steps started. Features are turned on one at a time for a
week or two. If a number does not move, the feature goes. This needs an exception to R2 for a view the person opens
on purpose. Without it, the design cannot learn. Three conditions from the full texts. The record must cost the
person nothing: the ADHD trial in §2.2 lost half its follow-up data because forms were forgotten, so the tool counts
from its own events and never asks. It must count acts, not postponements (§2.4). And how much the person likes a
feature is not the test: in Gustavson & Miyake 2017 people expected the exercises to help and they did not.

**N11. Small models select; they do not write (engineering rule). Changes M2, M3, M10, M11, N6.** For every extraction
feature, the model's output must be a list of character spans in the source. Code checks that each span exists in the
text and discards anything else. The model can then pick the wrong sentence, but it cannot invent a name or a date.
This turns "trust the small model's wording" into "trust a substring check".

**N12. Use a frontier model to build the small helpers. New.** A frontier model can help without ever seeing a work
note:
- it writes the invented messages, notes and task lists for the evaluation sets (§7.5 of the design);
- it grades the small model's outputs on those sets;
- it drafts and refines the small model's prompts and the skeleton templates per task type (reply to a redline,
  status update, memo).

This makes the small model's help better before any of it reaches the person.

**N13. One declared "light day" key (K8, K9; fixes X3). Changes §6.** As in D6. The preprint in §2.6 found that a
plan with an ideal level and a baseline level was among the ideas adults with ADHD rated highest. The light-day key
is the day-wide form of that; N17 is the per-task form.

**N14. "Before that:" at the end of an interruption (K16, K18, K2). New; changes §3.2–§3.3 of the design.** When an
interruption that was captured in Rackmac ends, one line appears in the centre of the window: "Before that: …",
naming the parked item, with one key to go there and one to dismiss. The ends the tool can see without any
integration are: a meeting note is closed or left; a Later jot is finished; a pasted message has been filed. A
fourth is weaker: the window comes forward after the person has been away for some minutes. A plain switch between
applications is not an ending, or the line would fire all day, which is the fault X6 names. Where N4 is in use, the
return to the window is already handled by opening the parked document, and N14 does not fire for it.
- *Why here.* In Dodhia & Dismukes 2009 a plain marker at the end of an interruption raised resumption from 52% to
  90% (24 students, one experiment), and in their other experiment a reminder at the start added nothing beyond a
  short pause. In Iqbal & Bailey 2010 people preferred task-related prompts at a
  boundary while still in the task. In Katidioti 2016 an item raised for the person at a good moment cost less than
  one they had to decide to look at. All three are students in short lab tasks: **[my inference]** for this use.
- *How it differs from the design.* The design's return cue appears only after more than an hour away, as a quiet top
  line. This one appears once at each of the endings listed above, in the centre, and it is a single item (D1). It
  appears only when something is parked.
- *What it does not cover.* Interruptions on the other machine that never touch Rackmac. For those, the return to
  the window after some minutes away is the only ending the tool can see, and the number of minutes is a setting
  to tune, not a finding.
- No model.

**N15. A place mark that is always there (K15). New.** The last place edited in each document carries a faint mark in
the margin, and the last sentence touched is tinted for a few seconds when the document regains focus. It needs no
threshold and no breadcrumb. It covers the short glance away, which in Altmann 2014 was enough to double errors of
place, and which the design's five-minute rule does not cover. It is the small sibling of N1: N1 is for a return
after hours, N15 for a return after seconds. No model. The step from a lab sequence task to prose is **[my
inference]**.

**N16. The tool holds the "when" (K17, K2, K1). Changes the "first step?" field in §5 and the When kind in §5.1;
builds what X7 says is missing.** At capture, the optional field asks "when?" and offers three or four moments the
tool can observe by itself: when I next open a named note; at the start of my next meeting note with a named
person; when I tick or park what I am on now (saving does not count; see X5); first thing tomorrow. The person picks one with a key. The tool then keeps
the "if" and shows the "then" at that moment, as one line in the centre (as in N14).
- *Why.* In Masicampo & Baumeister 2011 only a plan with a when and where quieted an unfinished task. In Gustavson &
  Miyake 2017 a plan held by the person alone, with no record and no reminder, did nothing (the missing reminder is
  one of three reasons the authors offer). In Costanzo 2021 holding
  an intention cost the ADHD group on the main task. Together they suggest the plan should be made in one keystroke
  and then carried by the tool. **[my inference]**; no study has tested a tool-held plan in this group, and the
  Gustavson null is a warning that if-then plans can simply fail.
- *Limits.* Most people miss many event cues (C1), so the cue must be shown, not left to be noticed. Keep it to
  events the tool sees; "after lunch" becomes "first return after 12:30".
- *Small local model:* optional. It can turn typed words ("after the call with X") into one of the observable
  triggers, as a span-and-choice task (N11). *Frontier:* not needed.

**N17. Say in advance what "a little" looks like (K9, K10, K13). New; refines N13.** When a task is started, the
intent line (N2) can hold two levels in the person's words: the baseline ("open it and write the heading") and the
expected ("first section drafted"). Reaching the baseline closes the session as done at that level. Nothing is
recorded as missed.
- *Why.* In the ADHD trial in §2.2, the part that people kept up was small self-set goals with outcome levels written
  down beforehand, so a partial result was a named level and not a failure. In the preprint in §2.6 the
  ideal-and-baseline plan was among the highest-rated ideas. Both are weak: one uncontrolled arm, one preference
  study. **[my inference]**
- *Guard.* The second level is optional and one line. If it turns into a planning form it becomes the thing §2.4
  and §2.6 warn about.
- No model.

**N18. A sheet for a five-minute check with a person (K9; the accountability gap). New.** On command, the tool makes
one short page from its own records: what was parked, what was resumed, what was handed back, and the one to three
goals in play with the level reached. The person takes it to a call with whoever they choose: a coach, a clinician,
a colleague, a friend. The tool sends nothing and names no one.
- *Why.* Two full-text treatment sources point at the person in the loop, and neither proves it. In Hanssen 2023
  the five-minute fortnightly call was the part with the best uptake, inside an arm that did not beat usual care.
  In Rozental 2018 the authors describe one trial, outside their pooled set, where unguided self-help users slipped
  back and group members did not. Software cannot be that person. It can make the call cheap
  to prepare. **[my inference]**
- *Guards.* Made only when asked. It lists acts, not postponements and not mood. Nothing leaves the machine unless
  the person copies it.
- *Small local model:* not needed. *Frontier:* not needed.

**Which of these to try first.** D8 says to cut the first version to three things, and this review now lists
eighteen ideas, so an order is owed. Of the new five I would try N15 first: it is the cheapest, it needs no ruling,
and it cannot annoy. Then N14, which the owner has allowed, because it has the largest effect in the studies I read and
is one line of interface. N16, N17 and N18 wait until the private record (N10) shows that parking and resuming are
in use.

**A caution that is not an idea.** The design's done log and daily card show what was finished. In the one sleep-lab
study (§2.1), listing completed tasks late in the day tended to go with slower sleep onset, and listing tasks still
to do went with faster. It is one night, healthy students, and the first of those is a trend (p = .07). I would not
change the design on it. I would not present a done list as certainly kind either.

**Frontier-only ideas (F1–F8).** These are what a hosted model could do that a small one cannot,
because they need many documents at once, long context or sustained reasoning.
- **F1 Plan from the matter** (K1): steps, order and owners from all notes on a matter. The design's L3.
- **F2 Commitment sweep** (K2): reads all notes and lists promises made and received, each with its quote. Extends the
  design's M11 and M12 from one text to the whole Library.
- **F3 Where this stands** (K3): a half page for work untouched for weeks. The design's L4.
- **F4 Rough full draft** (K5): the design's L2. It gives the fastest visible product and the largest loss of
  ownership.
- **F5 Question-led start across the matter** (K7): the hosted form of N5; the design's L6.
- **F6 Prepared workspace with earlier passages** (K8): M9 plus retrieval of what was said before on the point.
- **F7 Coverage check** (K10): compares the draft with the asks and names gaps. New. It must run once per draft, or it
  becomes the tone check the design rightly left out.
- **F8 Weekly set-down pass** (K13): for each set-down item, one proposed disposition with a reason. New.

**Considered and rejected.**
- *Showing past successes at the moment of starting* (K9). It is praise by another route, and R6 is right to ban it.
- *A model that says whether a draft is good enough* (K10). It would be a reassurance machine (K12).
- *A companion or body-double chat* (K7). The interview studies show people want it. It breaks "no therapy", and
  heavy chatbot use tracked with loneliness and dependence in the one large trial the notes cite.
- *Detecting drift or mood from typing* (K4, K7). Breaks "no mood reading", and feels like being watched.

### 3.4 What each tier of model is good for

**Small local models (4–20B).** On the Mac they answer in about a second for short jobs; on the Windows laptop without
a GPU they are background-only. The notes' own figures say they are as faithful as large models on short single
documents, and collapse on long contexts. So:
- good: picking spans (N6, N11), one-sentence drafts (N7), three questions from one message (N5), a kind suggestion
  (M20), a title (M2);
- poor: anything across many notes, any merge decision (the design's own test: 64% found with false merges at 4B;
  32% found at 9B), dates, and anything needing knowledge of law.

**Frontier hosted models.** They are better at reasoning across documents, long context, and writing: F1–F8 above.
Whether they may be used on work notes is the owner's decision; N12 needs no work notes at all.

### 3.5 Check against the fixed constraints

"Pass" means no conflict. "Cond." means it passes only if the stated condition holds.

| Idea | No integrations | Webex on Windows; Rackmac on Mac | No therapy, no mood reading | No notifications |
|---|---|---|---|---|
| N1 edit replay | Pass | Pass (Mac work only) | Pass | Pass |
| N2 intent line | Pass | Pass | Pass | Pass |
| N3 meeting-note cue | Pass | Cond.: meeting notes are taken in Rackmac (design §9 Q2) | Pass | Pass: appears in a note the person opened |
| N4 open in place | Pass | Pass | Pass | Cond.: the owner accepts a window that changes what it shows on return |
| N5 three questions, local | Pass | Background-only on Windows | Cond.: questions about the work only, never about the person | Pass |
| N5 hosted | Pass | Pass | Cond. as above | Pass |
| N6 what was asked | Pass | Cond.: the message reached the Mac (N8) | Pass | Pass |
| N7 hand it back | Pass; sent by hand | Pass | Pass | Cond.: shown once on the daily card, not pushed |
| N8 plain-file capture | Pass | Cond.: a shared folder exists | Pass | Pass |
| N9 own-history time | Pass | Pass | Pass | Pass |
| N10 private record | Pass | Pass | Pass: counts acts, never mood | Pass |
| N11 span selection | Pass | Pass | Pass | Pass |
| N12 hosted on invented data | Pass | Pass | Pass | Pass |
| N13 light-day key | Pass | Pass | Pass: declared, not inferred | Pass |
| N14 "Before that:" line | Pass: uses only Rackmac's own events | Cond.: the interruption passed through Rackmac, or the window came forward | Pass | Pass, by the owner's ruling of 2026-12-16, with the guards below |
| N15 place mark | Pass | Pass | Pass | Pass: a mark in the text, nothing appears unasked |
| N16 tool-held "when" | Pass: triggers are Rackmac's own events, not calendar or mail | Cond.: the trigger note or meeting note is opened in Rackmac | Pass | Pass, by the same ruling; here the person also set the cue up |
| N17 two levels | Pass | Pass | Cond.: the person writes both levels; the tool never proposes a lower one from how the day looks | Pass |
| N18 check-in sheet | Pass: copied by hand | Pass | Cond.: acts only; a support for a conversation the person arranges, not a substitute for one | Pass: made on command |
| F1 plan from the matter | Pass | Pass | Pass | Pass |
| F2 commitment sweep | Pass | Cond.: only sees what reached the Library | Cond.: reads all the person's writing; promises only, never state | Pass |
| F3 where this stands | Pass | Pass | Pass | Pass |
| F4 rough full draft | Pass | Pass | Pass | Pass |
| F6 prepared workspace | Pass | Pass | Pass | Pass |
| F7 coverage check | Pass | Cond.: the message reached the Mac | Cond.: once per draft; never comments on the person | Pass |
| F8 weekly set-down pass | Pass | Pass | Cond.: reasons about the work only | Cond.: shown when the person opens Set down |

**Are N14 and N16 notifications?** This has to be argued, not assumed, because "no notifications" is fixed.
- *Against calling them notifications:* nothing arrives from outside; nothing sounds, bounces or badges; nothing
  appears while the person is typing or while Rackmac is in the background. The line appears only in answer to the
  person's own act (closing a note, finishing a jot, bringing the window forward), inside the window they are
  already looking at. For N16 the person asked for it at capture.
- *For calling them notifications:* the line is unasked at that moment, it sits in the centre, and it names work
  the person may be avoiding. R1's purpose is to spare the person alerts they find stressful. A central line about
  an avoided task could be felt as exactly that.
- *My reading:* they fit the letter of R1 as the design states it and may strain its purpose, so I put the
  question to the owner.
- *The owner's ruling (2026-12-16):* allowed; one centred line that answers the person's own act is not a
  notification. R1 in the design should say so in these words, so the line between the two stays clear.
- *Guards, which the ruling depends on:* one line; one at a time; at most once per ending; never mid-typing; dismissed by any single
  key and not shown again for that ending; a setting turns it off.

Three things follow.
- **Most ideas pass every constraint.** The ones that need no model (N1, N2, N3 without M3, N4, N8, N9, N10, N13,
  N14, N15, N16, N17, N18) can be built now; N14 and N16 pass by the owner's ruling above. Model features also wait on the owner's decision about AI at work, which this review does not
  weigh.
- **Two constraints pull against the mechanisms.** "No notifications" removes the only kind of cue that has trial
  evidence, in other groups (§2.2). "Rackmac on the Mac, Webex on Windows" removes the cue from the machine where
  interruptions arrive. N3 and N8 are the cheapest ways I can see to narrow both gaps without breaking either
  constraint.
- **The line between "quiet" and "notification" is where the best-supported ideas sit.** The evidence I read in
  full favours one plain cue, in the centre, at a boundary. The design's rule favours nothing unasked. N14 and N16
  are an attempt to stand exactly on that line. The owner has ruled that they fall on the allowed side. That
  ruling is a preference, not evidence that the line will help; N10 is how to find out.

## 4. How this review differs

**In method.**
- I read the design against its own notes first. Several of the main problems (C1, D1, X7, X8) are disagreements
  between the design and the notes written for it, and need no new source.
- I checked sample sizes and tests for the most leaned-on sources. The first version read one paper in full. This
  version read seventeen in full and one in part (§2.0); the rest are abstracts, slides or search summaries, as
  marked.
- Reading in full changed my own conclusions as well as my view of the design's. I had used one large null study
  against the design; its sample left out the people this tool is for. I had cited a pooled treatment effect that
  depends on dropping a study. Both are corrected (C1, §2.4).
- The full texts gave the details that abstracts leave out and that design depends on: where on the screen a cue
  was, when in the interruption it came, who held the plan, and which part of a programme people kept up.
- I looked for evidence that would count against the design's rules, not only for it. The rehabilitation literature
  on pushed prompts is the main example.
- I checked rules against each other, not only rules against research.
- I worked from mechanisms to software to constraints, and marked every idea that fails a constraint as failing.

**In conclusions.**
- The existing reports conclude that quiet cues are supported by evidence. I conclude they are supported by the
  person's preference, that quiet cues are untested while pushed and salient ones have some support, and that the
  design should say this is a trade.
- The existing reports treat "starting is a planning problem" as settled. I think the evidence is one study of how
  detailed a spoken lab plan was, that teaching people to plan better failed in a direct test, and that the feeling
  about the task, the unclear finish line and the decision to begin deserve equal design effort.
- The existing design puts its resumption help at the moment of leaving and after an hour away. The experiments I
  read put the largest effects at the end of the interruption and at the first step back.
- The existing design treats capture as relief. The study it cites found relief only from a plan with a when, and
  no drop in anxiety.
- The existing design is a tool for one person alone. In the treatment sources I read, a short regular check by
  another person is the part people kept up; whether it is the part that helps is not shown. The tool can prepare
  such a check; it cannot replace it.
- The existing reports treat silent expiry as kind. I think it is kind for items nobody is waiting on and a risk for
  the rest.
- The existing design adds model features in three tiers. I think most of the useful ideas need no model, and that
  a large model can help most by building and testing the small helpers.
- The existing design has no way to find out whether it works. I think that is its largest gap.

**Limits of this review.** It is one reader's judgement. I read seventeen papers in full; the others cited here I know only from abstracts or summaries, and I read six of the eight notes only in part. The studies behind the new ideas N14 to N18 are of students, children or general volunteers in short tasks, and each is a single study or one lab. I hold them to the same standard I applied to the design: they are reasons to try something and measure it (N10), not findings about this user. I did not see
the app or talk to the person it is for, and several of my changes (D1, D4, N4) trade against preferences only that
person can weigh.
