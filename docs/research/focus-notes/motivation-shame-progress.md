# Motivation, shame, backlog visibility and progress tracking: evidence for a work notes/task tool (adults with depression, anxiety or ADHD)

Scope note: Almost all of the evidence below comes from general-population samples, often students. Where a finding comes from clinical depression samples it says so. None of the studies tested a task-management UI directly. Applying them to app design is inference, and is marked as such. Searches ran December 2026.

Verdict summary (details in each section):

| Idea | Verdict | Strongest support | Main caveat |
|---|---|---|---|
| (a) Avoid shame cues (red overdue labels, undone counts, broken streaks) | Mixed-to-supported (indirect) | Shame and depression meta-analysis; Leach & Cidam 2015; broken-streak experiments | No study tested overdue labels or undone counts themselves |
| (b) Self-compassion helps people resume tasks | Supported, mostly correlational, modest effects | Sirois 2014; Wohl et al. 2010; Breines & Chen 2012 | Few independent direct replications; mostly student samples |
| (c) Streaks and gamification can backfire after a break | Supported, narrowly | Silverman & Barasch 2023, JCR (7 studies) | Short streaks in lab settings; essentially one research line |
| (d) A "done log" helps mood and motivation | Mixed | Amabile & Kramer progress principle (correlational diary data); positive-psychology exercises | Three Good Things often does not beat control on depression; a bedtime done-list slowed sleep onset vs a to-do list |
| (e) Small activity steps on low days (behavioural activation) | Strongly supported, clinical | COBRA trial (Lancet 2016, n=440); Ekers 2014 meta-analysis (26 RCTs) | That evidence is for therapist-guided BA, not a work app |
| (f) Fresh start / archiving the backlog | Mixed | Dai, Milkman & Riis 2014; Beshears et al. 2021 field RCT (n=6,082) | Resets demotivate people already doing well; future fresh starts can cause slacking |
| (g) Writing a plan or capturing tasks reduces intrusive thoughts and worry | Mixed / promising but thin | Masicampo & Baumeister 2011; Scullin et al. 2018 (n=57) | No independent replication of Masicampo found; the Zeigarnik memory effect failed meta-analysis (2025) |
| (h) Stale tasks quietly expire ("set down") | Unsupported directly; plausible by inference | Leach & Cidam reparability finding; Ovsiankina resumption tendency | No study found on task expiry |

---

## (a) Do shame cues (red "overdue" labels, undone counts, broken streaks) increase avoidance? Shame vs guilt (Tangney)

### Takeaway
The evidence is indirect but points one way. Shame (a global "I am bad" judgement) is more strongly tied to depression than guilt ("I did a bad thing"). Shame leads to withdrawal mainly when a failure feels irreparable. Highlighting a broken streak reduces persistence. No study tested red overdue labels or undone-item counts in a task tool. Verdict: **mixed-to-supported (indirect)**.

### Cited Findings
- Kim, Thibodeau & Jorgensen (2011), a *Psychological Bulletin* meta-analysis, found shame more strongly associated with depressive symptoms (r = .43) than guilt (r = .28). — [PubMed 21219057](https://pubmed.ncbi.nlm.nih.gov/21219057/)
- A separate meta-analysis covers shame-proneness, guilt-proneness and anxiety symptoms (2018). — [PubMed 30075356](https://pubmed.ncbi.nlm.nih.gov/30075356/)
- Leach & Cidam (2015, *JPSP* 109(6):983-1002) meta-analysed 90 samples (N = 12,364):
  - When failure was more reparable, shame and guilt had similar positive links to constructive approach (g = .44 and .43).
  - When failure was less reparable, the link vanished for shame (g = -.08) and weakened for guilt (g = .27).
  - So shame's avoidance link depends on whether repair seems possible. — [PubMed 26641074](https://pubmed.ncbi.nlm.nih.gov/26641074/)
- A 2025 experimental study framed the contrast as "Shame Withdraws, Guilt Corrects" in goal pursuit. Internalized shame was expected to drive avoidance motivation. — [PMC12189037](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC12189037/)
- In Silverman & Barasch (2023), people whose broken streak was highlighted were less likely to persist than people whose broken streak was not highlighted. — [Psychology Today summary](https://www.psychologytoday.com/us/blog/ulterior-motives/202306/how-broken-streaks-sap-motivation); [CU Boulder](https://www.colorado.edu/business/news/2023/04/20/research-streaks-marketing-tech-barasch)
- A 2026 qualitative interview study of 22 adults with ADHD reports that task demands often provoke frustration or anxiety, which reinforces cycles of avoidance and reduced self-efficacy. It is an arXiv preprint and its venue is unconfirmed. — [arXiv 2603.17258](https://arxiv.org/abs/2603.17258)

### Inferences
- What matters for design is reparability. A red overdue label or a growing undone count tells the user the failure has already happened and is piling up. On Leach & Cidam's account, that is the condition in which shame produces withdrawal rather than repair. A cue that offers a concrete next step ("pick this up: 10 min") keeps the failure feeling reparable.
- Shame is more tightly linked to depression than guilt is. So for users with depression, a tool should avoid global self-judgement cues ("you're behind", "12 overdue") more carefully than it would for the general population.

### Gaps
- I found no experimental or HCI study that tests overdue badges, red colouring or undone-count displays on procrastination or avoidance.
- I found no primary data from Tangney's own work in this pass. Tangney & Dearing's shame/guilt framework is the basis of the meta-analyses above, but I did not fetch it.

---

## (b) Does self-compassion rather than self-criticism help people resume tasks?

### Takeaway
**Supported, with modest correlational effects and some experimental support, mostly from student samples.**
- Self-compassion is moderately and negatively associated with procrastination, partly through lower stress.
- Self-forgiveness after procrastinating predicted less procrastination next time.
- Brief self-compassion inductions increased effort after failure.
- I found no direct independent replications of the key experiments.

### Cited Findings
- Sirois (2014, *Self and Identity*) studied four samples:
  - Procrastination was associated with lower self-compassion and higher stress.
  - Self-compassion partly explained the stress-procrastination link.
  - Pooled across the four samples, the association was moderate and negative.
  - [White Rose eprint](https://eprints.whiterose.ac.uk/91791/1/Procrastination%20and%20self%20compassion%20rev2%20FINAL.pdf); [text copy](https://is.muni.cz/el/phil/podzim2017/PS_BB001/um/clanky_na_porovnanie/PR_2014_Sirois.txt)
- Secondary reports describe a later meta-analysis (Zhang et al. 2023; 25 studies, ~7,500 participants; r ≈ -.25), but I have not verified it against the paper. Most of its included studies used self-report. — [Wikiversity (secondary, unverified)](https://en.wikiversity.org/wiki/Motivation_and_emotion/Book/2025/Self-compassion_and_academic_procrastination)
- Wohl, Pychyl & Bennett (2010, *Personality and Individual Differences* 48:803-808) studied about 119 first-year students over two midterms:
  - Self-forgiveness for procrastinating before exam 1 predicted less procrastination before exam 2.
  - The effect ran through reduced negative affect.
  - It held only among heavy procrastinators.
  - All measures were self-report.
  - [BPS Research Digest](https://bps.org.uk/research-digest/cure-procrastination-forgive-yourself); [Pychyl, Psychology Today](https://psychologytoday.com/blog/dont-delay/201002/forgive-yourself-stop-procrastinating)
- Breines & Chen (2012, *PSPB* 38:1133-1143) ran four experiments. Self-compassion inductions after failure increased self-improvement motivation. In one experiment the self-compassion group studied about 33% longer for a retest than a self-esteem-boost group. — [PDF](https://static1.squarespace.com/static/50f6f441e4b08191027c661d/t/51663d46e4b060cd9194ed75/1365654854068/Breines+&+Chen+2012+PSPB.pdf); [PubMed 22645164](https://pubmed.ncbi.nlm.nih.gov/22645164/); [Scientific American](https://www.scientificamerican.com/article/the-self-compassion-solution/)
- Chwyl, Chen & Zaki (2021) reviewed this line of research. They report that self-compassion is associated with more adaptive coping and greater self-improvement intentions. They also found that many people believe self-compassion will make them complacent, which is a barrier to adopting it. — [PDF](https://self-compassion.org/wp-content/uploads/2021/11/Chwyl-et-al.-2021-Beliefs-About-Self-Compassion-Implications-for-Co.pdf)

### Inferences
- The Wohl result is the most relevant one. The benefit showed up when someone resumed a task after a lapse, and it was largest in heavy procrastinators. So the tool's wording at the moment of return matters most: re-opening an interrupted item after days away.
- The finding that people expect self-compassion to make them complacent suggests the tool should model a neutral or kind tone, not lecture the user about self-compassion. Professional users may resist "be kind to yourself" copy.

### Gaps
- I found no independent direct replication of Breines & Chen or of Wohl et al.
- I found no trials in clinically depressed or ADHD adults testing self-compassion specifically for task resumption.

---

## (c) Do streaks and gamification backfire, especially after a break?

### Takeaway
**Supported, but narrowly.**
- Silverman & Barasch (2023, *JCR*, 7 studies) show intact streaks increase engagement.
- Highlighting a broken streak reduces persistence relative to not highlighting it.
- Streak repair options reduce the motivating power of streaks.
- The evidence is essentially one research programme using short streaks in experimental settings.

### Cited Findings
- Silverman & Barasch, "On or Off Track: How (Broken) Streaks Affect Consumer Decisions," *JCR* 49(6):1095-1117 (2023), doi:10.1093/jcr/ucac029:
  - Across seven studies, intact streaks highlighted in behavioural logs increased subsequent engagement relative to broken streaks.
  - A streak was defined as three or more consecutive repetitions.
  - [CU Boulder](https://www.colorado.edu/business/faculty-research/2023/04/19/or-track-how-broken-streaks-affect-consumer-decisions); [UDel UDaily](https://udel.edu/udaily/2024/march/power-of-streaks-motivation-jackie-silverman)
- Follow-up work in the same programme:
  - Almost half of participants were willing to do something undesirable, such as watching an ad, to keep or repair a streak.
  - People were less motivated by streaks they knew could be repaired.
  - The authors advise against highlighting broken streaks, for example in notifications.
  - [INSEAD Knowledge](https://knowledge.insead.edu/marketing/consumer-streaks-are-motivating-key-keeping-them-alive); [Phys.org](https://phys.org/news/2024-03-streaks.pdf)
- Limitation: the studies used very short streaks in simple lab experiments. Effects over long streaks are unknown. — [Psychology Today](https://www.psychologytoday.com/us/blog/ulterior-motives/202306/how-broken-streaks-sap-motivation)
- Commentary on Duolingo-style "streak creep" argues that users come to value extending the streak over the underlying activity. This is opinion, not data. — [The Decision Lab](https://thedecisionlab.com/insights/consumer-insights/streak-creep-the-perils-of-too-much-gamification)

### Inferences
- A user with depression will have periodic multi-day low-function stretches, so streaks are guaranteed to break. The research says the break is the moment of harm. The safest design is no streaks. If anything is counted, count cumulative totals ("47 things done this month") that cannot break.

### Gaps
- I did not retrieve systematic reviews of gamification in health or productivity apps. One example is Johnson et al. 2016, *Internet Interventions*, which I did not verify.
- I did not retrieve primary sources on the "what-the-hell effect" or Marlatt's abstinence violation effect. Both are commonly cited mechanisms but are not confirmed in these notes.
- I found no study of streaks in depressed or ADHD populations.

---

## (d) Does a "done log" (recording what was accomplished, including unplanned work) help mood and motivation?

### Takeaway
**Mixed.**
- Amabile & Kramer's progress principle is a large but correlational diary study: on days of perceived progress, knowledge workers reported better mood and motivation.
- Gratitude and "three good things" journaling show small well-being gains. Several replications found no effect on depression versus placebo.
- One sleep-lab study found that writing a completed-activities list at bedtime led to slower sleep onset than writing a to-do list.

### Cited Findings
- Amabile & Kramer ("The Progress Principle," 2011 book; HBR "The Power of Small Wins," May 2011):
  - Daily electronic diaries were collected from 238 knowledge workers on 26 project teams, about 12,000 entries.
  - Of all workday events, making progress in meaningful work was the one most associated with positive inner work life.
  - Even small wins counted, and setbacks had a disproportionately large negative effect.
  - The data are observational. — [HBR](https://hbr.org/2011/05/the-power-of-small-wins)
- Seligman et al. (2005) originally reported that "three good things" increased happiness and reduced depression. — [Springer review](https://link.springer.com/article/10.1007/s10879-021-09522-7)
- Mongrain & Anselmo-Matthews (2012, *J Clin Psychol*, N = 344) replicated the happiness effects. The exercises did not beat a control on depressive symptoms. The authors concluded that effects on depression "may be more modest than previously assumed." — [PubMed 24469930 / replication record](https://pubmed.ncbi.nlm.nih.gov/24469930/)
- Meta-analyses of positive psychology interventions:
  - Sin & Lyubomirsky (2009) reported r ≈ .29 to .31 for well-being and depression.
  - Bolier et al. (2013) found smaller but significant effects.
  - White, Uttl & Holder (2019) reanalysed and concluded the effects are much smaller than reported.
  - [Bolier et al. 2013, PMC3599475](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC3599475/); [PMC8220852 summary](https://pmc.ncbi.nlm.nih.gov/articles/PMC8220852/)
- Scullin et al. (2018, *J Exp Psychol Gen*, N = 57 healthy young adults, polysomnography):
  - People who wrote a to-do list before bed fell asleep about 9 minutes faster than people who wrote a list of completed activities.
  - There was no no-writing control, so the done-list may have slowed sleep rather than the to-do list speeding it.
  - [PubMed 29058942](https://pubmed.ncbi.nlm.nih.gov/29058942/); [PMC5758411](https://pmc.ncbi.nlm.nih.gov/articles/PMC5758411)

### Inferences
- The progress principle has the closest fit to a work tool: knowledge workers, daily, meaningful work. It supports making progress visible, including unplanned work such as handling an urgent Webex request. It does not prove that logging causes better mood, only that perceived progress co-occurs with it.
- For the depression-specific claim, a done log should be framed as a motivation and orientation aid ("here is where you left off and what you did"), not as an antidepressant. The gratitude-style evidence on depression is weak.
- The Scullin result suggests reviewing the done log is better placed during the workday or at day's end at work, not as a bedtime ritual.

### Gaps
- I found no study of "done lists" or "ta-da lists" as a work-tool feature, and none in ADHD or depressed samples.
- I found no independent replication of Amabile & Kramer's diary findings.

---

## (e) Do small activity steps on low-energy days (behavioural activation) help with depression?

### Takeaway
**Strongly supported for clinical depression.** This is the only idea here backed by large clinical RCTs and meta-analyses. Behavioural activation was non-inferior to CBT at lower cost (COBRA, Lancet 2016). It outperforms controls with a moderate-to-large pooled effect. The evidence is for structured, guided BA, not for a task app.

### Cited Findings
- COBRA trial (Richards et al., *Lancet* 2016; 388:871-80; n = 440 adults with depression):
  - BA delivered by junior mental health workers with five days' training was non-inferior to CBT at 12 months.
  - PHQ-9 fell from 17.7 to 8.4 with BA and from 17.4 to 8.4 with CBT; mean difference 0.1 (95% CI -1.3 to 1.5).
  - BA cost about 20% less (£975 vs £1,235 per participant).
  - Many participants were also taking antidepressants.
  - [NIHR Evidence](https://evidence.nihr.ac.uk/alert/simpler-cheaper-therapy-behavioural-activation-can-be-as-good-as-cbt-for-treating-depression/); [Exeter repository](https://ore.exeter.ac.uk/repository/handle/10871/22750); [PMC5592435](https://pmc.ncbi.nlm.nih.gov/articles/PMC5592435)
- Ekers et al. (2014, *PLOS ONE*) meta-analysed 26 RCTs (N = 1,524):
  - BA vs controls: SMD -0.74 (95% CI -0.91 to -0.56).
  - BA vs medication: SMD -0.42 (95% CI -0.83 to -0.00), an imprecise result.
  - Most studies were of low quality with short follow-up. No publication bias was detected.
  - [PubMed 24936656](https://pubmed.ncbi.nlm.nih.gov/24936656/); [PMC4061095](https://pmc.ncbi.nlm.nih.gov/articles/PMC4061095)

### Inferences
- BA's core mechanics are activity scheduling, breaking activities into graded small steps, and monitoring how activity relates to mood. These map directly onto a "low day" mode that offers one small, concrete work step, such as "reply to one Webex thread," instead of the whole list.
- COBRA participants often also took antidepressant medication, so the trial population resembles medicated users.
- A work tool is not therapy. It can borrow the structure (small graded steps; credit for doing something) but should not claim treatment effects.

### Gaps
- I did not retrieve meta-analyses of digital or self-guided BA apps in this pass, such as Cuijpers' or Huguet et al. on app-based BA. The efficacy of unguided app-delivered BA is a gap here.
- I found no BA evidence specific to ADHD with comorbid depression.

---

## (f) Does a "clean slate" / fresh start (archiving the backlog) boost motivation?

### Takeaway
**Mixed.**
- Temporal landmarks (new week, month, birthday) increase aspirational behaviour, and a large field RCT showed fresh-start framing raised retirement savings.
- Resets help people who were doing poorly but demotivate people who were doing well.
- A salient upcoming fresh start can make people slack off now ("I'll start Monday").
- I found no failed direct replication.

### Cited Findings
- Dai, Milkman & Riis (2014, *Management Science* 60(10):2563-2582) found that Google searches for "diet," gym visits and goal commitments rose after temporal landmarks such as new weeks, months, years and birthdays. — [doi:10.1287/mnsc.2014.1901](https://doi.org/10.1287/mnsc.2014.1901); [Wharton Knowledge](https://knowledge.wharton.upenn.edu/article/need-fresh-start-heres-begin/)
- Dai, Milkman & Riis (2015, *Psychological Science*) found that framing a date as a landmark increased intention to start goals. — [PDF](https://anderson-review.ucla.edu/wp-content/uploads/2021/03/Dai-Milkman-Riis_2015_TemporalLandmarks_APS_0956797615605818.pdf)
- Beshears, Dai, Milkman & Benartzi (2021, *OBHDP* 167:72-87) ran a field RCT with 6,082 university employees:
  - Framing a future date as a fresh start (birthday, start of spring) raised commitments to increase savings at that date, without reducing immediate increases.
  - Secondary summaries report about 50% higher future-date enrolment.
  - New Year's did not produce the predicted effect.
  - [PubMed 34366557](https://www.pubmed.gov/34366557/); [UCLA Anderson Review](https://anderson-review.ucla.edu/fresh-start-framing-boosts-retirement-plan-participation/)
- Dai (OBHDP; baseball trades 1974-2014 plus experiments) found that performance resets improved below-average performers but reduced motivation and performance of above-average performers. She calls the fresh start a "double-edged sword." — [UCLA Anderson Review "Reset"](https://anderson-review.ucla.edu/reset/)
- Dai & Li (2019, *Current Opinion in Psychology* 26) reviewed the fresh start effect and attribute it to psychological disconnection from a past self. Related work (Koo, Dai, Mai & Song) found that a salient future fresh start can cause "intrapersonal loafing" now. — [Dai & Li review PDF](https://anderson-review.ucla.edu/wp-content/uploads/2021/03/Dai-Li_2018_TemporalLandmarks_CurrentOpinioninPsychology.pdf); [UCLA Anderson Review](https://www.anderson-review.ucla.edu/fresh-start)

### Inferences
- For these users, the clean slate is most likely to help after a bad stretch: a "disconnection from past failures" moment, offered on a natural landmark such as Monday morning or after time off. It should not be imposed automatically during good stretches, because resets demotivate people who are doing well.
- The "intrapersonal loafing" finding argues against advertising an upcoming reset ("fresh start next Monday!"). Offer it only when the user arrives at the landmark.
- Archiving should be reversible, with nothing deleted. That keeps the backlog reparable (see (a)) while removing it from view.

### Gaps
- I found no failed direct replication. I also did not locate a megastudy result isolating fresh-start messaging, so I cannot report one.
- I found no fresh-start research on task-list archiving specifically, or in depressed or ADHD samples.

---

## (g) Does writing down a plan for unfinished tasks relieve intrusive thoughts, so that capturing tasks reduces anxiety?

### Takeaway
**Mixed / promising but thin.**
- The classic Zeigarnik memory effect, that unfinished tasks are better remembered, did not hold up in a 2025 meta-analysis.
- The Ovsiankina tendency to resume interrupted tasks did hold up.
- Masicampo & Baumeister (2011) found that making specific plans eliminated intrusive thoughts from unfulfilled goals. I found no independent replication.
- Scullin et al. (2018) found that a bedtime to-do list sped sleep onset, consistent with "off-loading," in a small sample.

### Cited Findings
- Ghibellini & Meier (2025, *Humanities and Social Sciences Communications* 12) meta-analysed the Zeigarnik and Ovsiankina effects:
  - They found "no memory advantage for unfinished tasks but found a general tendency to resume tasks."
  - They propose that the Zeigarnik effect depends on situational factors, such as experimenter authority and task involvement, that are rarer today.
  - A secondary source reports a weighted ratio of about 0.99 across 37 studies. Unverified.
  - [IDEAS/RePEc abstract](https://ideas.repec.org/a/pal/palcom/v12y2025i1d10.1057_s41599-025-05000-w.html); [Uni Bern PDF](https://www.kog.psy.unibe.ch/e48276/e1785865/s41599-025-05000-w1_ger.pdf)
- Masicampo & Baumeister (2011, *JPSP* 101(4):667-683):
  - Unfulfilled goals produced intrusive thoughts during an unrelated reading task.
  - Writing specific plans for those goals eliminated the activation and interference effects, even before the goal was pursued.
  - The studies were not preregistered. I found no replication, successful or failed.
  - [PubMed 21688924](https://pubmed.ncbi.nlm.nih.gov/21688924/)
- Scullin et al. (2018): see (d). The to-do list group fell asleep about 9 minutes faster, interpreted as off-loading unfinished-task thoughts. N = 57, healthy young adults, no no-writing control. — [PubMed 29058942](https://pubmed.ncbi.nlm.nih.gov/29058942/); [BPS](https://bps.org.uk/node/2257)
- Related work from the University of Groningen links unfinished work tasks to work-related thoughts during off-job time. I did not fetch the details. — [RUG record](https://research.rug.nl/en/publications/unfinished-work-tasks-and-work-related-thoughts-during-off-job-ti/)

### Inferences
- The Ovsiankina result supports the user's stated main failure point: getting interrupted and not returning. People have a natural pull to resume an interrupted task, but it needs a cue. A "where I left off" breadcrumb captured at the moment of interruption works with that tendency.
- Masicampo & Baumeister suggest the capture should include a specific next step and when or where it will happen, not just a title. Unreplicated status means this should be treated as a plausible design principle, not an established effect.
- Capture lowers anxiety only if the list is trusted and does not become a new source of shame (see (a) and (h)).

### Gaps
- I found no replication of Masicampo & Baumeister.
- I found no RCT evidence that keeping to-do lists reduces daytime worry or anxiety in clinical samples.
- I did not retrieve worry postponement trials in this pass.

---

## (h) Is letting stale tasks quietly expire ("set down") better than an ever-growing list? Plus HCI on task-list overwhelm

### Takeaway
**Unsupported directly; plausible by inference.** I found no study that tests task expiry. The supporting logic is indirect:
- Shame produces withdrawal when failures feel irreparable (Leach & Cidam).
- Highlighted failures reduce persistence (Silverman & Barasch).
- Resets help those who are behind (Dai).

HCI work on personal task management confirms that lists grow and individuals differ, but I found no study measuring list-induced anxiety.

### Cited Findings
- Bellotti et al. (CHI 2004), "What a To-Do," studied how people manage tasks in order to design a task list manager. It is foundational, but it is not about anxiety. — [CHI 2004 PDF](https://hci.rwth-aachen.de/materials/conferences/CHI2004/1p735.pdf)
- Haraty et al. (GI 2012) found large individual differences in personal task management practices. — [PDF](https://www.cs.ubc.ca/~joanna/papers/GI2012_Haraty.pdf)
- "Not Just Me and My To-Do List" (arXiv, 2026; 22 adults with ADHD) found that people relied on socially and emotionally scaffolded task-management strategies. Task demands provoked anxiety and avoidance cycles. — [arXiv HTML](https://arxiv.org/html/2603.17258v1)
- Leach & Cidam (2015): shame's link to constructive approach disappears when failure is less reparable (g = -.08). — [PubMed 26641074](https://pubmed.ncbi.nlm.nih.gov/26641074/)

### Inferences
- An ever-growing list makes accumulated failure permanent and visible, which is the irreparable-failure condition. Quietly moving stale items to a retrievable "set down" area is a fresh start at the level of individual items. Because those items can still be picked up, the user keeps the option to repair.
- Expiry should not notify. Notifying would recreate the "broken streak highlighted" cue. The user also reported that notifications add stress.
- Real legal obligations with external deadlines should be exempt from silent expiry. This is a domain inference, not evidence.

### Gaps
- I found no experimental or field study on automatic task expiry, list size versus procrastination, or "to-do list overwhelm" as a measured construct.
- I found no HCI study of overdue indicators and user affect.
