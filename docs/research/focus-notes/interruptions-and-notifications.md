# Interruptions, resumption and notifications: evidence for a work note and task tool (ADHD, depression, anxiety)

Scope: three design ideas. (a) When you are interrupted, save a cue that says "where I was / what I was about to do next" (typed by hand or captured automatically). (b) Show the interrupted task again when you come back, as a visible on-screen item rather than a push alert. (c) Avoid push notifications or keep them to a minimum.

Overall verdicts (details below):
- **(a) Saving a resumption cue: SUPPORTED.** The best evidence is lab work. It shows that cues and preparation shorten resumption and reduce errors, and a meta-analysis pools the effect. A few applied studies (programmers, workplace field data) point the same way. There is no direct test in adults with ADHD.
- **(b) An ambient, visible reminder on return: SUPPORTED in principle, but the specific comparison is barely tested.** Evidence that visible cues and external reminders help is reasonable. I found no study that directly compares an ambient on-screen reminder with a pop-up for resumption.
- **(c) Minimise push notifications: MOSTLY SUPPORTED, with real trade-offs.** Notifications measurably cost attention and are linked to inattention and stress. Turning them off completely brings anxiety about responsiveness, while batching them a few times a day did best in one randomised trial. Samples were nonclinical (students or general users), and I found no notification study run on adults diagnosed with ADHD or anxiety.

Caveat on sourcing: some details below come from search-result summaries of abstracts and press releases, not full texts. Those items are marked "(abstract/summary)".

## (a) Memory for goals: resumption lag and cues

### Takeaway
Altmann and Trafton's memory-for-goals model holds that a suspended goal decays and must be actively retrieved when you return. Retrieval is faster when cues are present or when the person rehearsed or encoded the goal before switching away. Interruptions as short as about 3 seconds can double sequence errors in lab tasks. External cues and other interventions reduce resumption lag and errors (pooled effect in a 2021 meta-analysis of lab studies). In a work-like setting, automatic "what I was doing" cues roughly doubled successful resumption for programmers.

### Cited Findings
- The memory-for-goals model says processing a task requires retrieving its goal from memory, and residual activation of old goals interferes when a new goal is retrieved. The time to resume after an interruption is called the "resumption lag". — [Altmann & Trafton, Cognitive Science Society proceedings (eScholarship)](https://escholarship.org/content/qt18b4r661/qt18b4r661.pdf) (abstract/summary)
- Trafton, Altmann, Brock & Mintz (2003), International Journal of Human-Computer Studies 58:583–603, tested "preparing to resume". The interruption lag is the moment between a warning and the interruption itself. Using it to encode future goals and rehearse where you were reduced resumption lag on a simulated tank-allocation task. — [Trafton et al. 2003 PDF](https://interruptions.net/literature/Trafton-IJHCS03.pdf) (abstract/summary; effect sizes not verified)
- Keeping the primary-task display visible (a cue) during the lag reduced resumption lag. Resumption lag rose significantly in a no-cue condition, and the authors argue people spontaneously use perceptual and memory preparation. One later study found the visual-cue effect disappeared once a confound was removed, so this is not uniformly replicated. — [Altmann & Trafton cue study (eScholarship)](https://escholarship.org/content/qt18b4r661/qt18b4r661.pdf); [core.ac.uk replication paper](https://core.ac.uk/download/83983968.pdf) (abstract/summary)
- Monk, Trafton & Boehm-Davis (2008), Journal of Experimental Psychology: Applied: resumption time grew with the duration and the cognitive demand of the interruption, as the memory-for-goals model predicts. — [Monk et al. 2008 PDF](https://www.interruptions.net/literature/Monk-JEPA08.pdf)
- Altmann, Trafton & Hambrick (2014), J Exp Psychol Gen 143(1):215–226: interruptions averaging 2.8 s (typing two letters) roughly doubled sequence errors in a procedural computer task. Errors that were not about sequence did not increase, so the loss is in "where was I", not in global attention. Participants were a university sample in a lab task. Press coverage gave about 3x errors at about 4.4 s, which is secondary. — [Altmann et al. 2014 PDF](https://www.interruptions.net/literature/Altmann-JExpPsycholGen14.pdf); [MSU press release](https://msutoday.msu.edu/news/2013/brief-interruptions-spawn-errors)
- Increasing the cost of accessing the goal state (pushing people to rely on memory) made an interruption lag more useful for preparing. — [Morgan, Patrick & Tiley 2013 (Cardiff ORCA)](https://orca.cardiff.ac.uk/id/eprint/46275/) (abstract/summary)
- Meta-analysis, Applied Ergonomics 97:103506 (2021): 33 lab experiments containing 49 interventions in 7 categories. Interventions significantly increased primary-task accuracy (SMD = 1.03, p = .001) and reduced resumption lag (SMD = −0.51, p < .001). All studies were lab studies, not field studies. — [MEDLINE record 34273814](https://pesquisa.bvsalud.org/bvsiec/resource/pt/mdl-34273814) (abstract/summary; per-category results not verified)
- DeLine & Parnin (CHI 2010), "Evaluating cues for resuming interrupted programming tasks": a survey of 371 programmers plus a lab study. Two automatically generated cues showing recent activity roughly doubled resumption success compared with note-taking alone. Developers preferred a chronological cue made of code snippets, which suggests concrete "what I was looking at" context works better than abstract summaries. — [Microsoft Research page](https://www.microsoft.com/en-us/research/publication/evaluating-cues-for-resuming-interrupted-programming-tasks/)
- Iqbal & Horvitz (CHI 2007) instrumented real Microsoft workers' computers (the DART tool) to study how alerts cause tasks to be suspended and resumed. They proposed recovery tools for resuming suspended tasks. — [Microsoft Research page](https://microsoft.com/en-us/research/publication/disruption-recovery-computing-tasks-field-study-analysis-directions); [PDF](https://www.erichorvitz.com/CHI_2007_Iqbal_Horvitz.pdf) (abstract/summary; quantitative results not verified)

### Inferences
- The mechanism is directly relevant to the user's stated failure mode ("interrupted in a task and not remembering to go back"). Under the memory-for-goals model, the goal decays during the interruption, and a cue in the environment is what restores it quickly.
- The cue should capture the next intended action and the concrete context (document, position, last item worked on), not only the task title. Two lines of work support this: prospective goal encoding (Trafton 2003) and concrete chronological cues working best (DeLine & Parnin 2010).
- A one-keystroke "park this" with an optional "next step" field matches "preparing to resume". An automatic capture of context (open file, cursor, time) covers cases where there is no warning before the interruption. Automatic capture matters because a 2.8 s interruption costs something, and a heavy manual capture step would itself be an interruption.

### Gaps
- I found no study of resumption cues in adults with ADHD, depression or anxiety. All core evidence comes from general samples, mostly students in lab tasks.
- I could not verify which of the 7 intervention categories in the 2021 meta-analysis worked best (for example, cue versus rehearsal versus lag).
- Most effects are measured in seconds of resumption lag on lab tasks. Whether they scale to resuming a legal memo hours later is extrapolation.

## (a, continued) Gloria Mark: the cost of interrupted work and the "23 minutes" figure

### Takeaway
Mark, Gudith & Klocke (2008) found that interrupted people finished an email task in the same or less time, but reported significantly more stress, frustration, time pressure and effort. The popular "23 minutes to refocus" figure is a distortion. In Mark's field observation (2005, a small sample of information workers), interrupted work that was resumed the same day came back after about 23–25 minutes on average. That is the gap before returning to the project, usually with other tasks in between, not time spent "regaining focus". Mark's 2023 book uses about 25 minutes for the return and reports about 47 seconds average on one screen.

### Cited Findings
- Mark, Gudith & Klocke (2008), CHI pp. 107–110, "The Cost of Interrupted Work: More Speed and Stress": 48 participants, 81% German university students (mean age 26), doing a lab email-answering task with interruptions by phone or IM about every 2 minutes. Interrupted participants compensated by working faster (and writing less). After only 20 minutes of interrupted work they reported significantly higher stress, frustration, workload, effort and time pressure on NASA-TLX items. Example statistic: stress, F(1,46) = 14.94, p < .001 for interruption versus baseline. — [Mark et al. 2008 PDF (full text read)](https://www.ics.uci.edu/~gmark/chi08-mark.pdf)
- Mark, Gonzalez & Harris (2005), CHI, "No Task Left Behind? Examining the Nature of Fragmented Work": field observation of information workers. Mark's own slides report that 81.9% of interrupted work was resumed the same day, after an average of 23 min 15 s (counting only same-day resumptions and excluding the last hour of work). — [Mark KM Forum 2008 slides](https://isr.uci.edu/events/KM-Forum-2008/presentations/Mark-KM-Forum08.pdf); [Gallup interview](https://news.gallup.com/businessjournal/23146/too-many-interruptions-work.aspx); [paper PDF](https://www.interruptions.net/literature/Mark-CHI05-p321-mark.pdf)
- Conflicting numbers circulate: one secondary account gives 77% resumed the same day, with an average of 25 min 26 s. It splits this into 22:37 for external interruptions versus 29:01 for self-interruptions, and says the figure 23 does not appear in the 2005 paper. — [ScienceBlog](https://scienceblog.com/23-minutes-return-focus-interruption/) (secondary; treat with caution)
- Mark's 2023 book *Attention Span* and her interviews: about 25.5 minutes to return to an interrupted project, with about 10.5 minutes spent on a project before switching. Average time on one screen fell from about 2.5 min (2004) to 75 s (2012) to about 47 s (median about 40 s) in recent years. — [University of California news](https://www.universityofcalifornia.edu/news/cant-pay-attention-youre-not-alone); [TED podcast transcript](https://www.ted.com/podcasts/why-a-digital-detox-wont-reset-your-attention-span-with-gloria-mark-transcript)
- Mark's later work also studies self-interruption ("Why do I keep interrupting myself?", CHI 2011). — [CHI 2011 PDF](https://www.ics.uci.edu/~gmark/Home_page/Publications_files/CHI%202011%20Self-interruption.pdf) (not read in full)

### Inferences
- The accurate design claim is that interrupted work often stays parked for tens of minutes, usually with intervening tasks, and some is not resumed the same day. That is exactly the window in which a visible "parked" list earns its keep. The claim is not that every interruption costs 23 minutes of lost focus.
- The 2008 stress finding matters for users with anxiety or depression. The cost of interruption shows up as stress and effort even when output speed is maintained. This supports reducing interruptions the tool itself generates.

### Gaps
- The 2005 field sample is small and from about 20 years ago. I could not reconcile the exact 23:15 versus 25:26 figures from primary text.
- The 2008 study is a lab study of mostly students over 20 minutes, not lawyers doing real work.

## Prospective memory: forgotten intentions after interruption, and external reminders (including ADHD)

### Takeaway
Resuming an interrupted task is itself a prospective memory task, meaning remembering to do something in the future (Dodhia & Dismukes 2009). External reminders improve prospective memory performance, and people offload intentions more when they doubt their own memory. In adults with ADHD, time-based prospective memory (remembering at a certain time without a cue) is consistently impaired. Event-based prospective memory (triggered by a cue in the environment) is less affected. This favours designs where the reminder is an environmental event, such as the parked task appearing where you look, over relying on self-initiated checking.

### Cited Findings
- Dodhia & Dismukes (2009), Applied Cognitive Psychology 23:73–89, "Interruptions create prospective memory tasks". They argue that an interruption intrinsically creates a prospective memory task, which is the intention to resume. Earlier posters tested reminders against no reminder and found that interruptions similar to the main task worsened prospective memory. — [Dodhia & Dismukes 2009 PDF](https://interruptions.net/literature/Dodhia-ApplCognitPsychol09.pdf); [APS 2003 poster](https://hsi.arc.nasa.gov/flightcognition/Publications/Dodhia_Dismukes_APS03.pdf) (abstract/summary; final reminder effect sizes not verified)
- Gilbert (2022), Psychonomic Bulletin & Review, reviews "intention offloading". Setting external reminders improves prospective memory performance (Gilbert 2015). People offload more when they are less confident in their memory, whatever their actual ability (Boldt & Gilbert 2019). Reminders of when or where to act may be more effective than reminders of what to do. — [Gilbert 2022 review (PubMed)](https://pubmed.ncbi.nlm.nih.gov/35789477/); [UCL full text](https://discovery.ucl.ac.uk/id/eprint/10151884/1/Gilbert2022_Article_OutsourcingMemoryToExternalToo.pdf) (abstract/summary)
- Adults with ADHD: one study found no group difference in event-based prospective memory but a large impairment in time-based prospective memory. A review notes that every study of time-based prospective memory in ADHD (children and adults) found poor performance, while event-based results are inconsistent and depend on how demanding the task is. — [ADHD Attention Deficit and Hyperactivity Disorders, 2018 article s12402-018-0273-x, citing a 2014 adult study (Springer)](https://link.springer.com/article/10.1007/s12402-018-0273-x); [PMC review](https://pmc.ncbi.nlm.nih.gov/articles/PMC3590133) (abstract/summary; check which article each claim comes from)
- In a study of 29 adults with ADHD, participants recalled and carried out fewer of their own real-life intentions. Complex prospective memory deficits in adult ADHD mainly stemmed from poor planning. — [Fuermaier et al. 2013, "Complex prospective memory in adults with ADHD" (PubMed)](https://pubmed.ncbi.nlm.nih.gov/23484020/) (abstract/summary)

### Inferences
- "I'll come back to that" is a time-based or self-initiated intention, which is the type most impaired in ADHD. Turning it into an event-based cue (the parked item is visible whenever you look at the tool or return to your desk) is the theory-consistent fix.
- Depression and anxiety reduce confidence. Offloading research suggests low-confidence users will rely heavily on external stores, so the store must be trustworthy and low-friction.

### Gaps
- I did not find a meta-analysis of prospective memory in adult ADHD. I found no study of prospective memory or interruption-resumption in people with depression or anxiety as a clinical group.
- I found no study measuring how often interrupted tasks are permanently forgotten in real knowledge work. Mark's same-day resumption figure (about 77–82%) suggests roughly a fifth are not resumed that day, but whether they are forgotten or deliberately deferred is unknown.

## (b) Visible on-screen reminders versus pop-ups

### Takeaway
I found no direct comparison of an ambient visible reminder with a pop-up for resuming tasks. The indirect evidence favours visible cues: lab evidence that visible task context speeds resumption, the event-based advantage in ADHD, and evidence that external interruptions and alerts themselves cost attention and add stress. Note that one lab study found self-interruptions more disruptive than external ones.

### Cited Findings
- A visible primary-task display during the interruption lag reduced resumption lag (Altmann & Trafton). — [eScholarship](https://escholarship.org/content/qt18b4r661/qt18b4r661.pdf)
- Katidioti et al. (2016), Computers in Human Behavior, "Interrupt me: External interruptions are less disruptive than self-interruptions". Self-interruptions slowed the main task more than external ones, attributed to the decision phase before switching. People chose to self-interrupt at low-workload moments. There was no significant difference in resumption lag. — [Katidioti 2016 PDF](https://www.interruptions.net/literature/Katidioti-ComputHumBehav16.pdf) (abstract/summary)
- Mark's field data, as reported secondarily, shows self-interrupted work taking longer to resume (about 29 min versus about 23 min for external interruptions). — [ScienceBlog](https://scienceblog.com/23-minutes-return-focus-interruption/) (secondary)
- Iqbal & Horvitz (CSCW 2010) logged desktop use for two weeks and disabled email notifications in the second week to study their effect. — [CSCW 2010 PDF](https://www.erichorvitz.com/shamsi_iqbal-eric_horvitz_cscw_2010.pdf) (results not verified)

### Inferences
- Self-interruption (checking WebEx or email by choice) is a major source of switches, and it costs as much as or more than external interruption. A parked-task cue therefore needs to work for self-initiated switches too, which argues for automatic or one-key capture.
- A pop-up "resume X?" would itself be an external interruption. A persistent, quiet item shown when the user returns to the tool fits the evidence better and matches the user's report that notifications add stress.

### Gaps
- I found no controlled study of ambient or peripheral reminders versus modal alerts for task resumption.
- I did not find the Applied Ergonomics meta-analysis's per-category results, which might separate cue-based interventions.

## (c) Notifications: attention, stress and anxiety

### Takeaway
Merely receiving a phone notification impaired sustained attention in a lab study. Keeping alerts on for a week raised self-reported inattention and hyperactivity symptoms in a within-person experiment. In a randomised field trial, batching notifications 3 times a day improved attention, well-being and stress, while hourly batching did little. Turning notifications off entirely made people feel more productive but also anxious about responsiveness. All samples were nonclinical, so the effect on adults diagnosed with ADHD or anxiety is untested.

### Cited Findings
- Stothart, Mitchum & Yehnert (2015), J Exp Psychol: Human Perception & Performance 41(4):893–897: 166 college students doing a sustained attention task were randomised to receive a call notification, a text notification or none. Notifications impaired performance even when not answered, comparably to actively using a phone. Calls hurt more than texts. The proposed mechanism is mind-wandering. The press claim of "3x errors" is secondary. — [Ovid/APA record](https://www.ovid.com/journals/jephp/pdf/10.1037/xhp0000100~the-attentional-cost-of-receiving-a-cell-phone-notification); [ScienceDaily](https://www.sciencedaily.com/releases/2015/07/150709133044.htm)
- Kushlev, Proulx & Dunn (2016), CHI, "Silence your phones": a two-week within-subject experiment in a university participant pool. One week had alerts on and the phone nearby, the other had do-not-disturb and the phone out of reach, with order counterbalanced. Self-reported inattention and hyperactivity, measured with DSM-5 adult ADHD items, were higher with alerts on. Inattention predicted lower productivity and well-being. The authors explicitly do not claim that phones cause ADHD. — [Kushlev 2016 PDF](https://www.interruptions.net/literature/Kushlev-CHI16.pdf); [UVA release](https://news.virginia.edu/node/213646)
- Fitz, Kushlev, Jagannathan, Lewis, Paliwal & Ariely (2019), Computers in Human Behavior 101:84–94: a randomised field experiment with 237 participants, who received notifications as usual, batched 3 times a day, or never. The 3-times-a-day group reported more attention, productivity, control and well-being and less stress. The no-notifications group reported more fear of missing out and anxiety. Hourly batching had few benefits. Gains were mediated by better subjective attention. Note that some co-authors have financial ties to the app used (later called Daywise). Dunn is not an author. — [Fitz 2019 PDF](https://static1.squarespace.com/static/57a40c19414fb54f51f8095f/t/614a55faa7b89e25f4e48ad1/1632261627146/2019+Fitz+Batching.pdf); [Duke Scholars](https://scholars.duke.edu/publication/1402953); [Springer Nature community post](https://communities.springernature.com/posts/batching-notifications-can-improve-attention-well-being-and-productivity)
- Pielot & Rello (2017), MobileHCI, "Productive, Anxious, Lonely: 24 Hours Without Push Notifications": 30 volunteers turned off notifications on all devices for 24 hours. They felt less distracted and more productive, but some became anxious about not being as responsive as expected and felt less connected. Afterwards, about a third planned to manage notifications more consciously. — [arXiv 1612.02314](https://arxiv.org/pdf/1612.02314); [Telefonica write-up](https://en.blogthinkbig.com/productive-anxious-lonely-24-hours-without-push-notifications)

### Inferences
- For these users, the tool's own notifications are pure cost: the attention cost (Stothart), extra stress (Mark 2008) and the "one more thing to track" burden the user described. A notification-free design is well supported for the note tool itself.
- The responsiveness anxiety in Pielot & Rello concerns silencing communication channels (WebEx, email), not a personal note tool. Still, if the tool ever suggests muting other apps, batched checks (Fitz 2019: about 3 times a day, not hourly) are better supported than all-off, which carried anxiety and fear of missing out. For a manager who must catch high-priority WebEx messages, a few scheduled check windows fit the evidence better than total silence.

### Gaps
- Replication: I found no direct replication of Stothart 2015, and Kushlev 2016 relied on self-report and short exposures. I could not confirm independent replications within the research budget.
- Populations: all studies used students or general volunteers. I found no notification experiment in diagnosed adult ADHD, clinical anxiety or depression, so claims that notifications are worse for these groups are plausible but untested.
- The Iqbal & Horvitz (2010) email-notification-off results were not verified.
