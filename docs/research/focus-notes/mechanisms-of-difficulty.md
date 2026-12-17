# Mechanisms of difficulty: why starting, resuming and tracking commitments are hard in adult ADHD, depression and anxiety

Scope: the mechanisms (cognitive, motivational, affective) behind three work-task problems: starting a task, resuming after an interruption, and keeping track of commitments. The goal is to help a designer ask which mechanism a feature acts on, and whether software or AI could take over, shrink or reshape the hard part. This is not treatment advice. Current as of December 2026.

Strength tags used inline:
- **[META]** meta-analysis
- **[REPL]** replicated across several independent studies
- **[SINGLE]** single study (n given where known)
- **[THEORY]** theoretical or conceptual model; empirical support is noted separately
- **[ABSTRACT-LEVEL]** the figure was read from an abstract or a secondary report, not checked against the full text

## Q1. ADHD: working memory, goal maintenance and prospective memory (including whether event-based PM is reliably spared)

### Takeaway
In adult ADHD, the strongest lab signal for remembering intentions is not forgetting the intention. It is weak formation of the intention (planning) and a time-based deficit: acting at the right time without an external cue. Event-based prospective memory (acting when a cue appears) is **often, but not reliably**, less impaired. There is no adult meta-analysis. One adult study shows the clean dissociation (Altgassen 2014). The largest preregistered adult study found neither type impaired (Jylkkä 2023). Child data show event-based deficits when cues are low-salience or attention is loaded. The defensible design claim is narrower: a salient external cue at the moment of action removes most of the self-initiated, time-monitoring demand where the deficit is most consistent. The claim that "event-based PM is fine in ADHD" is not supported.

### Cited Findings
- **Altgassen, Kretschmer & Kliegel (2014), J Attention Disorders 18(7):617-624.** 25 adults with ADHD vs 25 controls on a computerized Dresden Breakfast Task. Event-based and time-based PM were measured in one paradigm under parallel constraints. The groups did not differ in event-based PM, but there was a "large-sized impairment" in time-based PM. The abstract gives no numeric d. [SINGLE, n=50] — [UNIGE archive](https://archive-ouverte.unige.ch/unige:98251); [SAGE](https://journals.sagepub.com/doi/full/10.1177/1087054713518236)
- **Fuermaier et al. (2013), PLoS ONE 8(3):e58338.** 45 unmedicated adults with ADHD vs 45 controls on a complex PM task (Kliegel paradigm):
  - Planning, i.e. intention formation, was the central deficit: d = 1.60. Task switching was also impaired (d = 0.94).
  - Plan recall after about 40 minutes was intact (d = 0.03; about 86% recalled in both groups).
  - Self-initiation at an event cue was not significantly different (40% vs 56% initiated). With this n, that is underpowered, not evidence of sparing.
  - Plan fidelity: d = 0.43, not significant after correction.
  - Stroop inhibition predicted planning (13% of variance).
  - [SINGLE, n=90] — [PMC3590133](https://pmc.ncbi.nlm.nih.gov/articles/PMC3590133)
- **Jylkkä et al. (2023), Scientific Reports 13:9299.** Preregistered, online, 112 adults with ADHD vs 255 controls, using the EPELI 3D game, which simulates everyday chores:
  - Time-based PM: d = 0.11, BF10 = 0.19. Event-based PM: d = 0.15, BF10 = 0.27. Both are evidence against a group difference.
  - Event-based variants of other tasks were borderline (d ≈ −0.30, p ≈ .05, BF10 ≈ 0.9), so the evidence there is inconclusive.
  - The main group difference was more task-irrelevant actions, a goal-neglect or distraction signature, not forgetting.
  - [SINGLE, largest adult sample found] — [PMC10248336](https://pmc.ncbi.nlm.nih.gov/articles/PMC10248336/)
- **Talbot, Müller & Kerns (2018), Clinical Neuropsychologist 32(5):783-815.** A review of PM in children with ADHD. As described by citing papers, it concludes that time-based deficits are consistently reported and event-based findings are inconsistent. [REVIEW, children; full text not read] — described in [Costanzo et al. 2021, PMC8199111](https://pmc.ncbi.nlm.nih.gov/articles/PMC8199111)
- **Conflicting secondary reports on event-based deficits.** One 2018 paper lists studies that found event-based impairment (Altgassen et al. 2014; Talbot & Kerns 2014) and studies that did not (Altgassen et al. 2014b; Brandimonte et al. 2011; Kerns & Price 2001). Another summary says Talbot & Kerns 2014 found symptom severity related to time-based but not event-based performance. These secondary accounts conflict and were not resolved against the primaries. — search summaries pointing to [Springer s12402-018-0273-x](https://link.springer.com/article/10.1007/s12402-018-0273-x) (full text paywalled, not read)
- **Costanzo et al. (2021), children (24 ADHD vs 23 controls).** Event-based PM accuracy was impaired (group ηp² = 0.19). The deficit was worse with 4 targets (higher working-memory load) and with off-centre, non-focal cues. Reward brought ongoing-task accuracy back to near baseline. [SINGLE, children] — [PMC8199111](https://pmc.ncbi.nlm.nih.gov/articles/PMC8199111)
- **Mechanistic account.** Time-based tasks lack an external cue, so they rely on self-initiated time monitoring. They are assumed to put higher demands on executive control than event-based tasks. In healthy adults, a working-memory load harmed time-based but not event-based remembering. Event-based deficits emerge when cues are low in salience or sit outside the focus of attention. [THEORY with partial experimental support] — [PMC8199111](https://pmc.ncbi.nlm.nih.gov/articles/PMC8199111)
- **Everyday intentions.** A 2018 study of 29 adults with ADHD found they recalled and carried out fewer of their own real-life intentions. [SINGLE, abstract-level] — [Springer s12402-018-0273-x](https://link.springer.com/article/10.1007/s12402-018-0273-x)
- **PM and procrastination.** PM partially mediates the link between ADHD symptoms and procrastination (Altgassen et al. 2019). [SINGLE, secondary report] — cited in [PMC8199111](https://pmc.ncbi.nlm.nih.gov/articles/PMC8199111)
- **Adult working memory.** A 2013 meta-analysis in *Neuropsychology* of working memory in adults with ADHD examined central-executive demands as a moderator. Authors and effect sizes were not verified here. The ~80% working-memory-deficit figures from the Kofler group are for children, not adults. [META, ABSTRACT-LEVEL] — [PubMed 23688211](https://pubmed.ncbi.nlm.nih.gov/23688211/); [Kofler et al. 2016 (children)](https://psy.fsu.edu/clc/Publications/CLC_Kofler%20et%20al.%20(2016).pdf)

### Inferences
- **The deficit sits in setting up and self-triggering intentions, not in storing them.**
  - Fuermaier's pattern (planning d = 1.60, recall d ≈ 0) points to two costly steps: turning a vague commitment into a concrete plan, and deciding when to act without a cue.
  - Both are steps a capable assistant can largely do: draft the next physical action, and attach it to a time or context cue.
- **Converting time-based intentions into event-based ones is the best-grounded reshaping move.**
  - Example: "send the draft Thursday" becomes "when you next open this matter, the draft is on top."
  - It lowers the most consistently impaired demand (self-initiated time monitoring).
  - The cue must be salient and focal. Costanzo shows non-focal, low-salience cues fail in ADHD. A cue buried in a list, or a passive badge, is not equivalent to a cue at the point of action.
- **Goal neglect under distraction is an independent cost.** Jylkkä's main finding was task-irrelevant actions. Reminders alone do not address this; holding the context of the current task does.
- **Costs this mechanism imposes on a work task:**
  - forming the plan (high cost)
  - holding the intention over a delay (low cost)
  - noticing that "now" is the time (high cost for time-based)
  - acting on an event cue (moderate; depends on cue salience)
  - staying on the intended task without side-actions (moderate)

### Gaps
- No meta-analysis of PM in adult ADHD was found, so there are no pooled time-based vs event-based effect sizes for adults.
- Altgassen 2014 reports "large" without a numeric d in the abstract.
- The Mainz paper on inhibitory-control demands in event-based PM in ADHD could not be accessed (bot-blocked).
- The Talbot & Kerns 2014 event-based result is reported inconsistently by secondary sources.

## Q2. ADHD: delay aversion and the dual-pathway model, time perception, reward and interest, task switching, emotional dysregulation

### Takeaway
Adult ADHD shows a medium, meta-analytically supported elevation in delay discounting (future rewards lose value faster). It also shows large self-reported emotion dysregulation, and timing deficits that are meta-analytically supported overall but mixed in adults. The dual- and triple-pathway models frame these as partly separate routes: executive dysfunction, delay aversion and timing. Different people with ADHD may be stuck for different reasons.

### Cited Findings
- **Delay discounting.** Jackson & MacKillop (2016), Biol Psychiatry CNNI 1(4):316-325: 21 investigations, 25 case-control comparisons, N = 3,913. Delay discounting was significantly elevated in ADHD. Reported by age, as secondary-reported: d = 0.47 (<18) and d = 0.40 (>18), with no age moderation. [META, adult d ABSTRACT-LEVEL/secondary] — [PMC5049699](https://pmc.ncbi.nlm.nih.gov/articles/PMC5049699); [PubMed 27722208](https://www.pubmed.gov/27722208/); secondary report in [PMC7912943](https://pmc.ncbi.nlm.nih.gov/articles/PMC7912943). Another meta-analysis (Marx et al., as described) found weaker adult evidence in Groen et al. — [PMC7912943](https://pmc.ncbi.nlm.nih.gov/articles/PMC7912943)
- **Dual-pathway model** (Sonuga-Barke 2002, 2003, 2005). ADHD arises through separable routes:
  - executive dysfunction / deficient inhibitory control (fronto-dorsal striatal)
  - delay aversion: a motivational style that escapes or avoids delay
  - [THEORY] — [Soton 2003](https://eprints.soton.ac.uk/18285/); [Soton 2005](https://eprints.soton.ac.uk/40518)
- **Triple-pathway extension.** Sonuga-Barke, Bitsakou & Thompson (2010) found neuropsychological heterogeneity and added timing deficits as a third pathway. No single deficit accounts for most cases. [THEORY with empirical heterogeneity data, mainly children] — [Soton 2010](https://eprints.soton.ac.uk/73697/); [CORE](https://core.ac.uk/download/55898459.pdf)
- **Time perception.**
  - Marx et al. (2021), 55 studies: deficits in time estimation and production accuracy, consistent with an accelerated internal clock. Reproduction deficits are linked to attention and motivation. [META, mostly children/mixed] — [Southampton](https://eprints.soton.ac.uk/456003)
  - Adult-specific evidence is "very scarce" and mixed (2023 review). [REVIEW] — [PMC9962130](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC9962130/)
  - A 2021 case-control study found impaired auditory and visual time reproduction in adults. [SINGLE] — [PubMed 33779502](https://pubmed.ncbi.nlm.nih.gov/33779502/)
- **Emotion dysregulation.** Beheshti, Chavanon & Christiansen (2020), BMC Psychiatry: 13 studies, N = 2,535.
  - Adults with ADHD vs controls: Hedges' g = 1.17. Emotional lability: g = 1.20.
  - Negative emotional responses correlated with ADHD symptom severity at r = 0.63.
  - Moderators could not be tested.
  - [META, ABSTRACT-LEVEL] — [PMC7069054](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC7069054/)
- **Task switching.** In adults with ADHD, d = 0.94 on the Fuermaier task-switching measure. [SINGLE] — [PMC3590133](https://pmc.ncbi.nlm.nih.gov/articles/PMC3590133)
- **Reward and attention.** In children with ADHD, reward restored ongoing-task accuracy under load. This is consistent with motivational and state-regulation accounts. [SINGLE, children] — [PMC8199111](https://pmc.ncbi.nlm.nih.gov/articles/PMC8199111)

### Inferences
- **Delay aversion.** A distant payoff (a finished brief next month) is discounted heavily. Features that create immediate, visible feedback act on this mechanism; features that only list deadlines do not. Examples: a visible "done" step, a partial result now.
- **Timing deficits.**
  - Two kinds of time estimate are unreliable: "how long will this take?" and "how long have I been doing this?"
  - Software can measure elapsed time and estimate duration from history.
  - That moves estimation from the person to the machine.
- **Emotion dysregulation.** It is large (g ≈ 1.2), so the feeling about a task, not just the cognition, is a primary barrier. This links ADHD directly to the procrastination-as-mood-repair mechanism in Q5.
- **Task switching.** At d ≈ 0.9 in one adult study, every interruption carries an extra re-orientation cost. An externally stored "where was I / what's next" note lowers it.
- **Heterogeneity.** The triple-pathway result suggests that no single feature fits everyone. Different users may need timing support, motivation support or executive scaffolding.
- **Costs:**
  - estimating effort and duration (high)
  - valuing a deferred payoff (high)
  - initiating when the task feels bad (high)
  - re-orienting after a switch (moderate–high)

### Gaps
- Interest-driven engagement ("interest-based nervous system") is widely discussed but **I found no peer-reviewed construct with that name**; treat it as popular framing.
- Delay aversion as a construct is distinct from delay discounting, but no adult-specific delay-aversion meta-analysis was found.
- No adult meta-analysis of time perception in ADHD was found.
- The task-switching cost in adults was not meta-analysed here.

## Q3. Depression: effort, anhedonia and reward, cognitive deficits, rumination, self-efficacy, behavioural activation

### Takeaway
Depression makes tasks look more costly and less rewarding before they start:
- reduced willingness to exert effort for reward (transdiagnostic meta-analysis; small original EEfRT study)
- a small-to-medium behavioural reward-processing deficit (meta-analysis)
- broad executive-function deficits (meta-analysis, d 0.32–0.97)

Behavioural activation theory adds a maintenance loop: avoidance relieves distress in the short term (negative reinforcement), which keeps it going.

### Cited Findings
- **EEfRT.** Treadway, Bossaller, Shelton & Zald (2012): currently depressed patients showed less willingness to exert effort for rewards than controls. [SINGLE, small: 20 depressed vs 15 controls] — [PMC3730492](https://pmc.ncbi.nlm.nih.gov/articles/PMC3730492)
- **Transdiagnostic meta-analysis.** Pillny et al. (2026), Psychological Bulletin: amotivational psychopathology, including MDD, is linked to reduced effort to pursue rewards. Whether EEfRT results were pooled separately was not verified. [META, ABSTRACT-LEVEL] — [BU AMP Lab PDF](https://sites.bu.edu/amplab/files/2026/03/2027-36562-001.pdf)
- **What drives the effort difference.** Valton et al. (2025), Psychological Medicine, current (n = 41) and remitted (n = 46) unmedicated depression, Apple Gathering Task. The group difference was driven by a **lower effort-acceptance bias**, not altered effort sensitivity or reward sensitivity. [SINGLE, computational] — [Cambridge](https://resolve-he.cambridge.org/core/services/aop-cambridge-core/content/view/82FA7956591DEDD5B1F2DAC0DCE1B714/S0033291725101967a.pdf/a-computational-approach-to-understanding-effort-based-decision-making-in-depression.pdf)
  - In other words, a general default toward "no" rather than a different weighing of effort against reward.
  - Remitted-depression EEfRT work with drift-diffusion modelling: [Kuhn et al.](https://depressioninstitute.uci.edu/wp-content/uploads/sites/37/Kuhn_BPSCNNI25_withSuppl.pdf)
- **Behavioural reward processing.** Halahakoon et al. (2020), JAMA Psychiatry 77(12):1286-1295, 48 case-control studies: a small-to-medium impairment in behavioural reward processing that varies by subcomponent. [META, ABSTRACT-LEVEL] — [PMC7391183](https://pmc.ncbi.nlm.nih.gov/articles/PMC7391183)
- **Neural reward anticipation.** Separately, a 2018 Am J Psychiatry fMRI/EEG meta-analysis found reduced activation during reward anticipation in ROI analyses, stronger in under-18s. This is a neural finding, not a behavioural one. [META, neuroimaging] — [AJP 2018](https://ajp.psychiatryonline.org/doi/10.1176/appi.ajp.2018.17101124)
- **Executive function.** Snyder (2013), Psychological Bulletin 139(1):81-132: MDD is reliably associated with impaired executive function, d = 0.32–0.97 across EF domains. Causality and specificity are unresolved. [META, ABSTRACT-LEVEL] — [PMC3436964](https://pmc.ncbi.nlm.nih.gov/articles/PMC3436964)
- **Behavioural activation (BA) model.**
  - Depression is understood largely as contextually controlled avoidance repertoires, shaped and maintained by negative reinforcement.
  - Martell, Addis & Jacobson (2001) use the avoided activities themselves to guide activity scheduling.
  - The BA component performed comparably to full cognitive therapy in Jacobson's component analysis.
  - [THEORY + treatment evidence] — [PMC2223147](https://pmc.ncbi.nlm.nih.gov/articles/PMC2223147); [Hopko et al. 2003, Clin Psychol Rev](https://www.issuu.com/bipolarlab/docs/hopko_2003)
- **Rumination.** Rumination, like worry, raised negative emotionality and reduced emotional contrast after negative feedback (contrast-avoidance research). [SINGLE-GROUP research line] — [PMC10923164](https://pmc.ncbi.nlm.nih.gov/articles/PMC10923164)
- **Self-efficacy.** Low self-efficacy is one of the strongest and most consistent predictors of procrastination. [META] — [Steel 2007](https://prism.ucalgary.ca/handle/1880/47914)

### Inferences
- **Front-loaded costs.**
  - The biggest depression-specific cost lands before starting: the task is priced as more effortful and less rewarding, and the default is "decline".
  - Features that shrink the visible first step act on effort-acceptance, e.g. "open the file and read the last paragraph".
  - So does lowering the bar for "counts as progress".
  - Pointing at distant rewards does not; reward anticipation is itself blunted.
- **A sustained EF deficit (d up to about 1).** Concentration and memory are also impaired, not just motivation. Offloading the cognitive setup (what was I doing, what's the next step) helps here as well as in ADHD.
- **The avoidance loop.** Each avoided task gives relief now and enlarges the backlog. A tool that displays the whole backlog can feed the aversiveness that drives avoidance (see Q5).
- **Costs:**
  - estimating and accepting effort (high)
  - anticipating payoff (high)
  - initiating (high)
  - concentration while doing (moderate)
  - believing the action will matter (self-efficacy; high)

### Gaps
- Psychomotor slowing and learned helplessness were not searched in this pass, so no sources are given for them; treat both as unverified here.
- No EEfRT-specific meta-analysis in MDD was found.
- The rumination-specific effect on task initiation was not sourced beyond the contrast-avoidance work.

## Q4. Anxiety: threat appraisal, intolerance of uncertainty, worry as avoidance, checking, attentional control

### Takeaway
Anxiety taxes work through two routes:
- **Capacity.** Anxiety is reliably associated with lower working-memory capacity (meta-analysis, g ≈ −0.33). Attentional control theory proposes that worry competes with task processing via impaired inhibition and shifting; that is theory with partial support.
- **Avoidance.** Intolerance of uncertainty is a moderate transdiagnostic correlate (r ≈ .51). Worry may function to avoid sharp negative emotional shifts (contrast avoidance, largely one research group).

Open-ended, uncertain-quality tasks are the hardest to start.

### Cited Findings
- **Working memory.** Moran (2016), Psychological Bulletin 142(8):831-864: 177 samples, N = 22,061.
  - Self-reported anxiety is associated with poorer working-memory capacity, g = −.334.
  - Evidence for the "competition for resources" mechanism is mixed.
  - Effects appear for verbal and spatial working memory, not purely visual.
  - [META, correlational, ABSTRACT-LEVEL] — [Peeref record](https://www.peeref.com/works/3071608); [PMC6351483](https://pmc.ncbi.nlm.nih.gov/articles/PMC6351483); [Spalding & Nicholls 2021](https://strathprints.strath.ac.uk/75456/1/Spalding_Nicholls_CB_2021_Towards_understanding_the_impacts_of_anxiety_on_attention.pdf)
- **Attentional control theory** (Eysenck, Derakshan, Santos & Calvo 2007, Emotion 7(2):336-353).
  - Anxiety weakens the goal-directed attention system and strengthens stimulus-driven, threat-oriented attention.
  - It impairs **inhibition** and **shifting**. Updating is spared unless the situation is threatening.
  - It harms efficiency (effort spent) more than effectiveness (accuracy).
  - [THEORY with partial support, e.g. antisaccade studies] — [Eysenck 2007 PDF](https://tu-dresden.de/mn/psychologie/allgpsy/ressourcen/dateien/lehre/pruefungsliteratur_KN_2013/Eysenck-2007.pdf?lang=de); [PMC3089738](https://pmc.ncbi.nlm.nih.gov/articles/PMC3089738)
- **Intolerance of uncertainty (IU).**
  - IU correlates .57 with GAD, .53 with MDD and .50 with OCD. [META 2011] — [PubMed 21664339](https://pubmed.ncbi.nlm.nih.gov/21664339/)
  - A 2019 meta-analysis of 181 studies: r = 0.51 with symptoms, high heterogeneity, transdiagnostic rather than GAD-specific. [META] — [Clin Psychol Rev 2019 abstract](https://ifp.nyu.edu/2019/journal-article-abstracts/s0272735819302909/)
  - IU is modifiable: treatment effect on IU g = 1.35, larger for IU-targeted CBT. [META 2023] — [PubMed 37271039](https://pubmed.ncbi.nlm.nih.gov/37271039/)
- **Worry as avoidance (contrast avoidance model; Newman & Llera).**
  - Worry keeps negative affect elevated so that unexpected negative shifts feel smaller.
  - People with GAD rated worry as more helpful for coping with negative exposures; controls showed the opposite pattern.
  - [THEORY + lab support, mostly from the originating group; independent replication not found] — [PMC10923164](https://pmc.ncbi.nlm.nih.gov/articles/PMC10923164); [PSU](https://pure.psu.edu/en/publications/basic-science-and-clinical-application-of-the-contrast-avoidance-/)

### Inferences
- **Working-memory tax.** If anxiety occupies capacity (g ≈ −0.33), it lowers the resources available to hold a plan. The same externalisation that helps ADHD (the plan lives on screen, not in the head) frees capacity here.
- **Uncertainty as the trigger.** IU makes tasks with unclear quality bars or unknown outcomes aversive. Concrete, bounded definitions of "done" turn an uncertain task into a known one; so does a draft that already exists to react to.
  - This is a reshaping move: evaluating a draft has less uncertainty than producing from blank.
- **Anxiety lowers efficiency first.** Anxious workers may complete tasks accurately but at high effort cost. A design that only tracks completion will miss this.
- **Checking and reassurance-seeking** were not sourced (see Gaps). If they hold as described clinically, an AI that answers "is this good enough?" on demand risks becoming a reassurance loop that maintains the anxiety. This is an inference, flagged for design caution.
- **Costs:**
  - tolerating uncertainty about quality or outcome (high)
  - holding the plan while worrying (moderate)
  - switching back after a threat-relevant distraction (moderate)
  - finishing/sending (high if the outcome is evaluated by others)

### Gaps
- Checking and reassurance seeking as maintaining factors: no sources retrieved in this pass.
- Threat appraisal specific to work tasks: not sourced.
- The contrast avoidance model lacks independent replication in what was found.
- The Moran effect is correlational; causal direction is unresolved.

## Q5. Interactions: procrastination as mood repair, task aversiveness, shame, and how ADHD, depression and anxiety compound

### Takeaway
Across all three conditions, the shared final pathway at the moment of starting is affective. Task aversiveness, low self-efficacy and impulsiveness are the strongest meta-analytic predictors of procrastination. The leading model treats procrastination as short-term mood repair at the expense of the future self. Each condition raises a different input to that pathway:
- ADHD raises emotional lability and impulsiveness, and steepens delay discounting.
- Depression lowers effort acceptance, reward and self-efficacy.
- Anxiety raises uncertainty aversion and uses up working memory.

The comorbid compounding loop (failures → backlog → shame and anxiety → more avoidance) is plausible and clinically described. Direct quantitative evidence for it was not retrieved here.

### Cited Findings
- **Steel (2007), Psychological Bulletin 133(1):65-94.** Meta-analysis of 691 correlations. Task aversiveness, task delay, self-efficacy and impulsiveness are strong, consistent predictors of procrastination. Distractibility is also a predictor. Perfectionists procrastinate less but worry about it more. [META] — [U Calgary PRISM](https://prism.ucalgary.ca/handle/1880/47914); [ScienceDaily](https://www.sciencedaily.com/releases/2007/01/070110090851.htm)
- **Sirois & Pychyl (2013), Soc Personal Psychol Compass 7(2):115-127.** Procrastination is a self-regulation failure driven by priority on short-term mood repair. Its costs fall on the future self, reflecting a disjunction between present and future selves. This is the "giving in to feel good" framing (Tice & Bratslavsky). [THEORY/conceptual review] — [White Rose](https://eprints.whiterose.ac.uk/91793)
- **ADHD emotion dysregulation** is large (g ≈ 1.17) and tracks symptom severity (r = .63). This gives a mechanistic bridge from ADHD to mood-repair procrastination. [META] — [PMC7069054](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC7069054/)
- **Prospective memory partially mediates the ADHD-procrastination link** (Altgassen et al. 2019). Part of "procrastination" in ADHD may be failed intention retrieval rather than avoidance. [SINGLE, secondary report] — [PMC8199111](https://pmc.ncbi.nlm.nih.gov/articles/PMC8199111)
- **IU is transdiagnostic** (correlates about .5 with both GAD and MDD). It links anxiety and depression at the "uncertain task" point. [META] — [PubMed 21664339](https://pubmed.ncbi.nlm.nih.gov/21664339/)
- **Replication flag: ego depletion.** Do not treat "willpower as a depletable resource" as established.
  - Hagger et al. (2016) registered replication report: 23 labs, >2,000 participants, effect close to zero.
  - Vohs et al. (2021) multisite preregistered test: k = 36, N = 3,531, confirmatory d = 0.06, not significant.
  - [REPL, null] — [Hagger & Chatzisarantis commentary PMC4987495](https://pmc.ncbi.nlm.nih.gov/articles/PMC4987495); [PubMed 34520296](https://pubmed.ncbi.nlm.nih.gov/34520296/); [Opinion: PMC8134656](https://www.ncbi.nlm.nih.gov/pmc/articles/PMC8134656/)

### Inferences
- **Act on the feeling at the moment of starting.** Steel's predictors and the mood-repair model imply that the highest-leverage design target is the affective cost of the first step. Three ways to lower it:
  - make the first step smaller and concrete (less aversive)
  - show evidence that the person can do it (self-efficacy)
  - reduce exposure to the whole frightening backlog
- **"Procrastination" is not one mechanism.**
  - In ADHD, part of it is failed intention retrieval (PM mediation).
  - In depression, part is effort-acceptance bias.
  - In anxiety, part is uncertainty avoidance.
  - The same symptom, "didn't start", has different hard parts, which argues for features that diagnose which barrier is present instead of one generic nudge.
- **How AI can reshape the hard part.** The mechanisms suggest three moves:
  - **Take over**: plan formation; time monitoring; holding the resumption context.
  - **Shrink**: effort estimates, by drafting the first portion; uncertainty, by giving a concrete "done" bar or a draft to react to.
  - **Transform**: "produce from blank" becomes "review and edit"; "remember at 3pm" becomes "respond to a salient cue in context".
  - Watch-out: an always-available evaluator risks becoming a reassurance loop for anxiety. A backlog view can heighten aversiveness for depression and anxiety.
- **Do not justify features with ego depletion.** Use effort-cost and affect-based models instead.

### Gaps
- Shame cycles and the compounding of ADHD, depression and anxiety on task initiation: no quantitative source retrieved in this pass. Clinically plausible, but unsourced here.
- No meta-analysis found on procrastination specifically in adults with diagnosed ADHD, MDD or anxiety disorders, as opposed to trait procrastination in general samples.
- How AI-generated first drafts affect self-efficacy (help vs undermine ownership) is untested in these populations as far as was found.
