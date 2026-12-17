# Focus design review: what makes the work hard, and how AI can help

_2026-12-16. A review of [../FOCUS-NOTES-DESIGN.md](../FOCUS-NOTES-DESIGN.md) as of commit a780a24. It asks one
question: **for someone with ADHD, depression and anxiety, what makes starting, resuming and keeping track hard, and
how can AI take over, ease or reshape those hard parts?** It draws on two new sets of notes,
[focus-notes/mechanisms-of-difficulty.md](focus-notes/mechanisms-of-difficulty.md) and
[focus-notes/ai-assistance-evidence.md](focus-notes/ai-assistance-evidence.md), on an independent critique, and on
the separate review written by Claude Fable 5.2, [FOCUS-FABLE-REVIEW.md](FOCUS-FABLE-REVIEW.md). The design itself
is not changed yet._

## 1. Verdict

The core of the design holds:

- save the place and the next step when work stops;
- show one step instead of a list;
- no shame cues and no notifications;
- capture that asks for nothing.

Two things need to change:

- **Size.** The design has grown into a full task system: 4 kinds, 3 marks, about 10 views and 26 model features.
  People with these difficulties are the ones who abandon full task systems.
- **The AI work.** It should go first to the few places where the hard part can be taken over or turned into an
  easier act. Most of the bookkeeping features can wait.

## 2. What makes it hard

Labels say how strong the evidence is: **meta-analysis**, **replicated**, **one study**, or **theory**.

### ADHD

- **Forming the plan.** Turning "deal with the DPA" into a concrete first action is hard. One study of 90 adults
  found plan-making heavily impaired while remembering a plan already made was not (one study). The Fable review
  points out that this rests on that one study, so it is one cause among several, not the cause.
- **Losing hold of the goal.** After a distraction, people drift into unrelated actions (one large study).
  Interruptions cost everyone. They cost more with weaker working memory (replicated in the lab).
- **Remembering at a time.** "Check back on Friday" fails more easily than "check when I open Lee's note". In adults
  this is mixed: one small study for it, one larger study against. Cues work best when they are hard to miss and
  sit where the person already looks.
- **A far-off payoff is worth little now** (delay discounting, meta-analysis). Starting pays off only later.
- **A poor sense of how long things take** (meta-analysis overall; mixed in adults).

### Depression

- **A default of "no" to effort.** Willingness to exert effort is lower, and one study found it is a general lean
  toward declining effort, not a different weighing of reward. So "ask for less effort" works better than "make it
  more rewarding".
- **Low belief that acting will work**, one of the strongest predictors of putting things off (meta-analysis).
- **Avoidance brings relief, so it keeps going** (theory behind behavioural activation).

### Anxiety

- **Worry uses up working memory** (meta-analysis, correlational).
- **Not knowing what "done" or "good enough" means** makes starting and finishing hard (intolerance of
  uncertainty, meta-analysis, correlational).
- **Checking and reassurance-seeking** give relief and keep the anxiety going (theory; standard clinical view).

### All three together

- **The first minute feels bad, and delaying repairs the mood now.** Task aversiveness is among the strongest
  predictors of putting things off (meta-analysis of 691 correlations). This is the main thing to design against:
  how unpleasant the first minute is, not how long the list is.
- **The loop:** ADHD supplies the lapses. Depression makes every restart cost more. Anxiety makes the pile
  frightening to look at. Each lapse adds to the pile (theory; no study measures the loop).
- **One conflict:** ADHD needs cues that are hard to miss. Anxiety is hurt by cues that are sudden and
  uncontrolled. Both can be met at once: a cue can be large and plain, yet appear only at moments the person
  chose and expects.

## 3. How AI can help

For each hard part, AI can do one of three things:

- **take it over:** the person no longer does it;
- **make it cheaper:** the same act takes less effort;
- **change the problem:** an easier act replaces a hard one. This is where the most value is.

"Small model" means one that runs on the person's own machine; "large model" means a hosted frontier model.

| Hard part | What AI does | How | Which model |
|---|---|---|---|
| Forming the plan | **Change:** from *make a plan* to *accept or skip one proposed step* | Proposes one small physical next step from the task and its source text. The next step comes only after this one is done. | Small for everyday tasks; large for a plan across a whole matter |
| The blank page; the bad first minute | **Change:** from *write* to *answer* | Asks three short questions drawn from the request ("Which of his two changes do you accept?"). The person answers in fragments, and the answers become the headings and first lines. | Small, from one message |
| The effort to begin | **Make cheaper:** nothing stands between deciding and typing | Start opens a note already named, with the request quoted at the top and the cursor on the first line. Returning to the app reopens the parked document at the place. | Little or no model |
| Losing hold of the goal | **Make cheaper:** from *hold the goal* to *glance at it* | A pinned line at the top of the document says what the person is doing, in their own words, and stays while they type. | None |
| Getting back after an interruption | **Take over:** from *recall* to *read* | The tool records where the person was and highlights the last few edits on return. An optional three-line recap. | None; recap small |
| Remembering at a time | **Change:** from *remember on Friday* to *meet it at something I do anyway* | The cue rides on something the person opens anyway, above all the next meeting note ("After this meeting: …"). Dates are worked out by ordinary code, never by the model. | None, or small to spot "by Friday" |
| Action items lost after meetings | **Take over** | On leaving a meeting note, the person's own action items are offered once. | Small |
| Worry taking up the mind | **Take over:** the tool holds the thought | One key jots the worry and puts the person back where they were (Later). | None |
| Checking ("Is it already on my list? Did Sam reply?") | **Take over the checking** | A quiet "already captured" line while typing. An offer to close an item when the person pastes the other side's reply. | Search only for the first; small for the second |
| Not knowing what "done" means | **Change:** from *is this good enough?* to *does it cover these three asks?* | The asks are listed beside the draft as quotes from the request, ticked once before sending, with no "check again". | Small, by picking quotes from the request |
| Avoided items piling up | **Change:** from *face it or avoid it* to *hand it back in one line* | An avoided item that someone is waiting on comes back once with a ready line: "I can't get to this before Friday; can someone else take it?" Sending it closes the item. | Small for one sentence, or a fixed template |
| Low belief that acting works | **Make cheaper:** see real progress | A done log, shown during the day, of what actually happened, unplanned work included. Modest evidence; keep it modest. | None |
| Not knowing how long things take | **Take over** | Times from the person's own past work ("redlines took 20–45 minutes"). Off unless the person turns it on. | None |
| Complex matters with a long history | **Change:** from *rebuild the picture* to *read it* | "Where this stands" for work untouched for weeks; a plan with steps and owners. | Large |

**What follows:**

1. **The most valuable AI work changes the problem.** Making a plan becomes accepting a step. Writing becomes
   answering. Recalling becomes reading. Remembering at a time becomes meeting a cue where the person already looks.
2. **Much of the help needs no model at all.** The pinned line, the edit highlight, the prepared note, the meeting
   cue, the jot and the "already captured" hint work with no AI. They can be built first, and they keep working on
   a day when the model is off.
3. **Questions beat drafts.** People feel the least ownership of AI-written drafts and the most of help with
   planning (one study, 253 people). A tool that asks and lets the person answer keeps the work theirs. That is
   also better for belief in one's own ability than a tool that writes for them.
4. **Small models should pick, not write.** Where a small model takes something from a message (the asks, the
   action items, a date), it should point to the exact words, and ordinary code should check those words are
   really there. It can then pick the wrong sentence, but it cannot invent one.
5. **Large models add the most where many notes must be read together:** where a matter stands, a plan across it,
   promises made across many notes. Whether they may be used on work notes is the owner's decision, not this
   review's.
6. **A large model can help build the tool without seeing work notes.** It can write invented test messages,
   grade the small model's answers, and refine the small model's prompts and note templates.

## 4. What AI should not do

- **Say whether the work is good enough.** On demand, that becomes a reassurance loop, and models tend to agree
  with the person they are talking to.
- **Read mood, or infer a bad day,** from typing or absence. It feels like being watched. A **"light day" key** the
  person presses is better: declared, not inferred.
- **Act as a companion or body-double chat.** People in interview studies want it, but it crosses into therapy, and
  heavy chatbot use went with more loneliness and dependence in the one large trial.
- **Rewrite how the person talks about themselves** (M14 turning "STILL haven't done…" into a neutral title)
  unless they ask. It acts on feelings.
- **Show past successes at the moment of starting.** It is praise by another route.
- **Create commitments on its own.** Holding replies (M19) add a new promise each time. Keep them strictly on
  request.

## 5. Does the ADHD, depression and anxiety advice still hold?

Mostly yes. Corrections:

- **The four item kinds rest on an overstated claim.** §5.1 calls remembering-at-a-time versus
  remembering-at-an-event "the strongest finding". In adults it is mixed (§2). Keep the kinds as a reasonable bet,
  and say why accurately: cues must be hard to miss and placed where the person looks.
- **Starting is not only a planning problem.** The feeling about the task, and not knowing where it ends, deserve
  as much design effort as the plan.
- **Quiet cues are a preference, not a finding.** Trials of memory aids (mostly after brain injury) tested pushed
  prompts, and those work. No study has tested quiet, always-visible cues. "No notifications" stays, because the
  person finds them stressful, but cues should become **hard to miss without pushing**:
  - a card that stays until a deliberate key, placed where the cursor is;
  - the pinned intent line;
  - the meeting-note cue.
- **Silent set-down makes avoidance free.** That is kind for items nobody is waiting on. For items with a person
  waiting, use the hand-back line (§3).
- **R6's reason should be narrower.** Self-compassion helps in depression. What many people dislike is reassurance
  *voiced by an app*.
- **Things the tool does in the background can start checking loops:**
  - Messages that vanish on a keystroke make people check whether they missed one. Let the daily card be reopened
    from a menu.
  - "This keeps coming up" shows the tool was counting. Drop it.
  - Clean Slate after a stretch away shows the tool noticed the absence. Offer it on request or with the light-day
    key.

## 6. Contradictions inside the design

| Where | Conflict | Fix |
|---|---|---|
| §5, Q7 | Work arrives in Webex on the Windows laptop; capture is by pasting on the Mac. | Answer Q1 and Q7 first. A plain inbox file that any editor on the laptop can add a line to needs no Rackmac on Windows. |
| §5.1 | "A document arriving" or "Sam's reply" can be seen only if pasted in. | Keep Do and Agenda; merge Waiting and When into one "check back" with a date until integrations exist. |
| §3.2, R3 | Three idle minutes also happen while reading or on a call. The shelf fills with things that were never interrupted. | One automatic breadcrumb per document, replaced rather than added; saving does not clear it; no age column. |
| R2/R3, §4.3 | "+N more" is called the only count; the daily card shows "2 jots". | No number on the card. |
| R12, §3.3, §4.3 | Home is "one next step", but the shelf and daily card sit beside it. | Name one home. |
| §4 vs §5.1, §6, §7.2.2 | "The app does not rank", yet it prefers substantive work, offers "the smallest" item, and prepares "the most likely next". | Say the app orders by one simple rule the person can read and change. Consider oldest-parked-first, so avoided items are not starved. |
| §4, §6, §7.1 | The app must not infer a bad day, but behaves differently on one. | The light-day key. |
| §5.1, M11 | A pasted reply "closes" a Waiting item; elsewhere nothing is ticked without a keypress. | "Suggests closing" everywhere. |
| §5 `@name` filter | `for @Lee:` has an `@name`, so it lands in Waiting on. | Exclude `for @name`. |
| §7.1, L6 | "Not a chat window", but L6 is a conversation. | Replace L6 with the three-questions start (§3). |
| F-0 | Says R1–R9; there are 13. | R1–R13. |

## 7. Smallest first version, and how to learn from it

1. **Answer Q1 and Q7** (is Rackmac open all day, and on which machine).
2. **Build only these, with no model:**
   - Park with the "next" line;
   - one automatic breadcrumb per document;
   - the edit highlight and pinned intent line on return;
   - a shelf of three, with no ages;
   - Paste as Task, plus the plain inbox file for the laptop;
   - Start opens a prepared note;
   - the meeting-note cue;
   - Later;
   - set-down, with hand-back for items someone is waiting on.
3. **Learn whether it helps.** Two private counts, kept on the machine and shown only on command: parked items
   resumed within a day, and first steps started. Add one feature at a time for a week or two. If a count does not
   move, the feature goes. This needs one exception to R2, for a view the person opens on purpose. Without it, the
   design cannot learn.
4. **Then add AI in this order:**
   - the three-questions start;
   - one next step at a time;
   - action items when leaving a meeting note;
   - the asks beside the draft;
   - the recap.

   Bookkeeping features (M10–M20) come after, and only where the trial shows a need.

## 8. Other ways to find research

- **Computer-science venues** (ACM CHI, CSCW, ASSETS, and arXiv). This is where studies of adults with ADHD using
  AI appear. They are small and qualitative. People valued task breakdown and a non-judging presence, and worried
  about organizing the tool instead of the task, feeling watched, and over-reliance. Their principle was
  "suggest, don't decide".
- **Rehabilitation research on memory aids** after brain injury and in MS. It has the most trials of technology
  that helps people remember to act. It was missed in the first round and changed the view of quiet cues.
- **Procrastination treatment trials.** They show that working on the feelings around a task reduces putting it
  off. A tool cannot train that, but it can avoid making the feelings worse.
- **Expert consensus statements,** such as the 2026 World Federation of ADHD update. It finds that cognitive
  training does not reliably work, which favours tools that compensate over tools that train.
- **Trial registries,** to check whether "no trial exists" is really true.
- **The person's own clinician or coach,** and a few days of noting real interruptions before building.
- **A single-case trial of the first version** (§7), which is the most direct evidence available.

## 9. What using Fable added

This review was written on Claude Opus 5.5. A second, independent review ran on Claude Fable 5.2, Anthropic's most
capable widely released model, which costs about twice as much. Compared with this review, Fable:

- read the design against its own research notes first, and found that several problems were the design
  disagreeing with notes written for it;
- searched for evidence **against** the rules, not only for them. The memory-aid trials are the main example;
- checked sample sizes behind the most-cited claims, and found several resting on one small study;
- produced the strongest new ideas used in §3: questions instead of drafts, the pinned intent line, the meeting-note
  cue and the hand-back line.

An independent second reader catches different things whichever model is used. Fable's extra depth showed mostly
in challenging the design's premises rather than tidying them.

## 10. Before any push

The repository is public. Design §1 describes the owner by role, while other sections justify features by ADHD,
anxiety and depression. Before pushing, make §1 generic or keep the Focus documents out of the public repository.
