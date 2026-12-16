# Focus, rethought: what changes when ADHD, depression and anxiety come together

_2026-12-16. A companion to [FOCUS-EVIDENCE.md](FOCUS-EVIDENCE.md) and the design in
[../FOCUS-NOTES-DESIGN.md](../FOCUS-NOTES-DESIGN.md). Sources are in `focus-notes/`, chiefly
[`clinical-guidelines-and-practice.md`](focus-notes/clinical-guidelines-and-practice.md) and
[`popular-advice-vs-evidence.md`](focus-notes/popular-advice-vs-evidence.md). Two limits apply throughout: **no study
tested a task tool for this combination**, and much of the evidence is from general or student samples. Where this
page says "consensus" it means guideline-endorsed or meta-analytic; "therapist practice" means what the manualized
treatments teach; "inference" means a design conclusion drawn from those._

## 1. The short answer

A normal task app is built for a person whose problem is **volume**: too many things to remember. It answers with
capture, lists, priorities, due dates, reminders and a sense of progress (counts, streaks, scores).

This combination's problem is not volume. It is **two junctures and one loop**:

- **Starting**, where planning is the weakest step in adult ADHD and depression lowers the willingness to spend effort;
- **Coming back** after an interruption, where remembering an unprompted intention is the most impaired memory in
  adult ADHD;
- **The demoralization loop**: lapses become visible failures, failures feed shame and low mood, low mood and
  anxiety drive avoidance, avoidance makes more lapses. Clinicians treat this loop as the bridge between the
  three conditions; a lifetime of undiagnosed ADHD often means years of it, and of abandoned tools.

So the design spends almost everything on those junctures, and removes every feature whose job is to measure the
person. Most of a normal app's machinery (priority flags, overdue badges, counts, streaks, scores, push reminders)
either has no evidence behind it or plausibly harms exactly this person.

## 2. Different from a normal task or note app

| A normal app | Focus | Why |
|---|---|---|
| Lists are the home screen | **One next step** is the home screen; the full list is one deliberate action away | Capture everything (ADHD practice), but an unbounded list overwhelms anxious and depressed users (guidelines note) |
| Push reminders and due alerts | **No push at all**; cues appear where the work is (the parked shelf, the document) | Alerts cost attention (Stothart 2015; Kushlev 2016) and feed anxious checking; external cues still help ADHD when they are in view |
| Priority flags P1–P4, red overdue, counts | None | No evidence base; shame leads to withdrawal when failure looks irreparable (Leach & Cidam 2015) |
| Streaks, karma, scores | None, ever | Broken streaks reduce persistence (Silverman & Barasch 2023); gamification evidence is short-term and not in ADHD |
| Capture asks for project, date, priority | Capture asks for nothing; a light "first step?" comes later | Planning is the weak step; relief comes from a concrete plan, not from storage (Masicampo & Baumeister 2011) |
| Interruptions are the user's problem | **Parking** is the center: manual, on focus loss, on idle | Resumption cues: a lab meta-analysis (2021) and DeLine & Parnin 2010 |
| Weekly review is a ritual the user must keep | A daily card the tool **assembles itself**; skipping it costs nothing | Daily review is core ADHD practice, but adherence and low energy make rituals fail |
| Backlog grows forever | Items set themselves down; a clean slate after a bad stretch | Demoralization; fresh-start effect (Dai et al. 2014), with its cautions |
| "Productivity" feedback | A done log, in the workday, never scored | Progress principle (correlational); bedtime review hurt sleep in one small study |
| Mood tracking (in wellness apps) | Never | Adverse events in self-guided mood apps (meta-analysis of 77 studies); work data only |

## 3. Different from designing for one condition alone

| | ADHD alone | Depression alone | Anxiety alone | All three (Focus) |
|---|---|---|---|---|
| **Reminders** | Frequent external reminders and alarms are standard and fairly well tolerated | Few; each is a demand | Alarms raise arousal and feed checking | Pull cues only: visible where work happens, never pushed |
| **Lists** | One complete list, reviewed daily | Short lists; a long one reads as failure | A complete list can calm ("it's written down"); counts and overdue feed rumination | Capture everything, show one step; no counts |
| **Urgency** | Artificial deadlines and urgency help many start | Urgency adds pressure without energy | Urgency is the problem | No manufactured urgency; real deadlines stay visible and never set down |
| **Order of work** | Whatever gets momentum; novelty helps | Easiest first (graded tasks) | Approach the avoided thing in small steps | Smallest step of whatever is parked or dreaded; never "hardest first" by default |
| **Engagement tricks** | Gamification and novelty plausibly help short-term | Streaks risk shame | Scores add evaluation worry | None; novelty only through a cheap clean slate |
| **Review** | Daily planner review (core of ADHD CBT) | Activity scheduling and monitoring (core of BA) | Worry time at a set hour | One tool-assembled card, under a minute, skippable |
| **Stray thoughts** | "Distractibility delay": write it down, return to the task | — | "Worry postponement": write it down, deal with it later | One **Later** jot that serves both |
| **Tone** | Neutral; ADHD adults tire of pep | Avoid any judgment; self-compassion helps | Calm, predictable, no surprises | Neutral and plain; no praise, no scolding, no "be kind to yourself" |
| **Failure handling** | Re-start quickly | Returning after a gap is the hardest moment | Fear of what piled up | Coming back costs nothing: parked items waiting, old items set down, a clean slate offered |

The combination is not the sum of the three. Where the advice conflicts, the tool takes the option that does not
make any of the three worse (the guidelines' own logic: do not aggravate the most impairing condition):

1. **External cues (ADHD) vs. alarms and checking (anxiety)** → cues that sit where the work is, never interrupt.
2. **Capture everything (ADHD) vs. facing an unbounded list (depression, anxiety)** → capture all, show one.
3. **Daily review (ADHD CBT, BA) vs. low energy and adherence** → the tool assembles the review; missing it is free.
4. **Urgency and "hardest first" (popular ADHD advice) vs. graded starts (BA) and arousal (anxiety)** → smallest
   first step, by default.

## 4. Popular advice: where Focus agrees and where it parts

| Popular advice | Evidence (see `popular-advice-vs-evidence.md`) | Focus |
|---|---|---|
| Break tasks down (e.g. "magic to-do" tools) | Taught in every adult ADHD therapy; no app trial | **Agrees**: first step `→`, M4 drafts steps |
| "Just do one small thing" | Behavioural activation's graded tasks; strong for depression as therapy | **Agrees**: Just one, smallest parked item |
| Write worries down / worry time | Worry postponement: small effects (7 RCTs) | **Agrees, lightly**: the Later jot; no scheduled worry hour |
| Pomodoro / timeboxing | Mixed, students only; fixed breaks raised fatigue in one study | **Parts**: no built-in timer cycle; an optional "10 minutes, then you may stop" on a dreaded task only |
| Visual timers for time blindness | The timing deficit is well documented; no trial shows timers fix it | **Parts, mostly**: elapsed time shown quietly while a task is open; no countdown alarm |
| Body doubling | No controlled trials in ADHD adults | **Not included**; nothing stops using it alongside |
| "Eat the frog" (hardest first) | Some workplace evidence for not doing easy tasks first; conflicts with graded starts | **Parts**: never the default; the person may pick it |
| Gamification, streaks, rewards | Short-term effects in physical activity; broken streaks backfire | **Parts**: none |
| Frequent reminders and alarms | Attention cost of notifications | **Parts**: none from the tool |
| "Dopamine menu", "interest-based nervous system" | Not research constructs; dopamine story oversimplified | **Not used** as a design basis |
| Mood tracking | Adverse events in self-guided mood apps | **Parts**: never |
| Gratitude / "three good things" | Small effects, little beyond neutral activities | **Not included**; the done log is a record, not an exercise |
| Inbox capture, weekly review (GTD) | No trial | **Agrees on capture**; review assembled by the tool |
| ADHD coaching, accountability partners | Thin evidence | Out of scope for a tool |
| Exercise for depression | Strong (BMJ network meta-analysis 2024) | Out of scope; not a work-tool job |

## 5. What has strong scientific consensus

Strong here means guideline-endorsed or backed by meta-analyses of trials. None of it is about apps.

- **Adult ADHD:** medication first line after environmental changes; structured psychological support focused on
  ADHD, often CBT, as an addition (NICE NG87; European Consensus 2019). CBT's effect is moderate, the evidence low to
  moderate in quality (Cochrane 2018).
- **Depression:** behavioural activation and CBT are equally first line; guided self-help first for less severe
  depression (NICE NG222). BA matched CBT at lower cost (COBRA, *Lancet* 2016). Exercise helps (BMJ 2024).
- **Generalized anxiety:** stepped care, from education and monitoring to CBT-based self-help to CBT or applied
  relaxation (NICE CG113). CBT aimed at intolerance of uncertainty reduces worry.
- **The combination:** common (around a third to a half of adults with ADHD also have an anxiety or mood
  disorder). Guidelines agree: **treat the most impairing condition first; severe depression or suicide risk
  always first**. Milder mood and anxiety problems may improve with ADHD treatment.
- **Attention and interruption** (not clinical, but replicated in the lab): resumption cues help; notifications
  cost attention.

The consequence for Focus: **a work tool is not treatment**, and should not try to be. Its job is to avoid
aggravating any of the three, and to make the junctures cheaper. Treatment belongs with clinicians.

## 6. What experienced therapists commonly teach

From the manualized treatments (Safren's CBT for adult ADHD, Solanto's meta-cognitive therapy, behavioural
activation after Martell and Dimidjian, CBT for GAD after Dugas). Some specifics come from the manuals as summarized
in the notes and are flagged there as not checked against the books.

- **ADHD:** one calendar and one task list, reviewed every day; break overwhelming tasks into first steps; rate
  priorities; "distractibility delay" (write the distraction down, return to the task); adjust the environment;
  question self-critical thoughts.
- **Depression:** schedule activities and act **before** motivation arrives ("outside-in"); graded tasks; notice
  avoidance patterns (Trigger, Response, Avoidance, and the alternative coping that replaces it); self-compassion.
- **Anxiety:** approach rather than avoid, in steps; tolerate uncertainty; drop safety behaviours such as checking
  and reassurance-seeking; postpone worry to a set time; applied relaxation.
- **For the combination:** decide what to work on together with the person; separate lifelong demoralization from an
  episode of depression ("since when?"); expect grief and anger over "lost time" after a late ADHD diagnosis.

Where Focus maps onto this:

| Therapist practice | In Focus |
|---|---|
| One task list, reviewed daily | One inbox; the daily card, assembled by the tool |
| Break into first steps | First step `→`; M4 suggestions |
| Distractibility delay / worry postponement | **Later** jot (new) |
| Act before motivation; graded tasks | Just one, smallest step; Start opens the work |
| Notice and name avoidance | **Dreaded** mark (new): the first step and an optional ten-minute limit |
| Drop checking | No counts, no status to refresh; Waiting on is shown on request, not on the home screen |
| The person decides | No inferred states; the person chooses everything, including whether the model is used |

## 7. What this changes in the design

The rethink keeps the core (park and resume, no push, no shame cues) and changes or adds five things, now in
FOCUS-NOTES-DESIGN:

1. **Home is one next step**, not a list (new rule R12). Lists stay one action away.
2. **Later**: a one-key jot for a stray thought or worry that keeps you in the task (new §4.1). It serves ADHD
   distractibility and anxious worry with one gesture, and it addresses self-interruptions, which slowed work more
   than outside interruptions in one study (Katidioti et al. 2016).
3. **Dreaded**: a mark for a task you are avoiding. It shows only the first step and offers a ten-minute limit
   (new §4.2). This is BA's graded approach and anxiety's stepwise approach, never "hardest first".
4. **The daily card**: one card the tool assembles from parked items, the inbox and the Later jots, under a minute,
   shown when the window first comes forward each day and dismissed by any keystroke (new §4.3). It stands in for
   the daily review the therapies teach, without being a ritual to keep.
5. **Waiting on** moves off any default view, so it cannot become a checking loop (anxiety).

And it confirms three exclusions with evidence behind them: no mood tracking, no timer cycles, no gamification.
