# Next session — START HERE (updated 2026-12-09)

*Read this whole top section before doing anything else. Older notes (Dec 7–8) are kept below under "History".*

## Where things stand

- **Talk:** "What Makes an Atrocity a Genocide?", a department workshop (political scientists across all subfields), 30–40 minutes, with critique expected on substance, story and methods.
- **Final deck:** `slides/workshop.tex` is now **Daniel's final version from Dec 8, ~1:30 pm**; it replaced the earlier Claude draft, which is still in git history. It is the reference for everything below.
- **Red-team doc** (full findings, 27 Q&A items, cut list, slide fixes, lit gaps): https://claude.ai/artifact/Kg7as5LP1mrVtQn3bRo76s
- **Source of truth for what was fielded:** the QSF files and `dashboard.html`, not the PAP.
- **Raw respondent data is not in this repo.** The prep scripts read `.rds` files from Daniel's Dropbox (`...\Genocide Perceptions\Surveys\...`). Anything needing microdata (timestamps, new controls) must run on his machine.

## First task: ask Daniel which of these to do, then do them

### A. Five fixes from the red team (ranked)
1. **Drop "people broadly understand the definition"** (Back to the schema frame). The stated-intent arm restates the legal text, so it reads as a manipulation check. Replace with: *people respond to the definition's cues, unevenly, from a high baseline.*
2. **Add the ICJ's *Gambia v. Myanmar* ruling (Nov 19, 2026)** to the law slide, which stops at 2007, and as a marker on the Trends slide. Use it as "why now" and in the conclusion: public vs. Court (see briefing below).
3. **Reframe "label ≠ obligation" as consistent with the law:** the duty to prevent is triggered by a serious risk, not a genocide finding, and the 2026 judgment says breach does not depend on one. Merge the obligation slide with the appendix I response menu (stated intent: military +11, legal accountability +10).
4. **Say out loud that magnitudes aren't comparable across experiments:** long vs. short report, Exp 4 placement at the end, different months. Compare within experiments.
5. **Cut from 36 to about 27 main frames** so results start by minute 15. Biggest cut: four experiment frames → one 4-panel frame; fold "Pooling" into design; move "two versions" and "Those who say genocide also say…" to the appendix; merge lit slides 6 → 3; move "Who says genocide" and "Information sources" before the takeaway.

### B. Slide-level fixes
- "Start from the baseline": the opening quote is missing (`A bare violent campaign across the country''`); use ``…''.
- Long vs. short p-value: p < .001 on one slide, p = .001 on another (actual .0008). Use p < .001 on both.
- Law slide: replace the 2007 paraphrase with "intent must be the only reasonable inference from the pattern of conduct."
- "Genocide with adjectives": "scale is legally irrelevant" → "no numeric threshold; a 'substantial part' of the group" (*Krstić*, 2004).
- Exp 1–4 frames: mark "Obligation ↑ (secondary)" as *exploratory* unless it is in the PAP.
- Conclusion: "Next: who moves (partisanship, news diet)" repeats results; replace with lower-threshold terms and named real cases.
- Confirm whether the long report's dateline (**Jan 1, 1998** per the dashboard; short = May 12, 2026) is what respondents saw. The "two versions" slide omits it.
- Test the appendix "Back" button in the presenting PDF viewer.

### C. Buried data points to surface (all from `Figures/`)
- Open-ended definitions: intent named by only 15–21%; group 41–50%; killing 37–48%. These were dropped from the deck; restore one slide before Intent.
- Treatment effects don't vary by party: 902 moderator tests, one with BH q < .10, and that one is gender × an attitude item. Message: *different levels, shared grammar.*
- Education gradient: less than high school 57% vs. postgraduate 31% (raw), bigger than the party gap (Dem 49%, Rep 41%). Age: 18–29 51% vs. 70+ 34%.
- The TikTok +12 does not control for education. Add it before claiming a platform association; needs microdata.
- Stated intent vs. denial: 64.6% vs. 46.7% (+18). This holds the group mention fixed.
- Control fit is 1.97–2.30 on 1–5, so baseline "yes" answers are lukewarm (answers the acquiescence critique).
- Attitudes: reserve the term for the worst cases 56–66%; it's used symbolically 42–48%; moral obligation to intervene 81–83%.
- Religion (raw, pooled): Jewish 27% (n = 247), Muslim 68% (n = 101). **Ask Daniel** whether and how to show it (terminology for this room).

### D. Framing question: is this about genocide or about Gaza?
- Gaza is the public's **prototype, not its rule**. Of the 45% who named a real event, 52% named Israel/Gaza/Palestine (45–60% by survey); Holocaust 7%, Rwanda 1%. Gaza × arm interactions are n.s. in all four surveys (p = .21–.40; `Figures/gaza_interaction_summary.csv`). The mention is post-treatment.
- Work through: Is Gaza the standard (an exemplar, yes; a rule, no evidence so far)? Should it be? Is the study about genocide or about Gaza? (The design strips identity so the answer is "genocide"; Gaza is why the question is urgent.)
- **Citation direction problem:** the IR & public law slide says public opinion "feeds" courts, but the cites test law → opinion:
  - `strezhnev2019rulers` = Strezhnev, Simmons & Kim, "Rulers or Rules? International Law, Elite Cues and Public Opinion," *EJIL* 2019 (illegality messages vs. elite cues, refugee policy)
  - `wallace2013international` = Wallace, "International Law and Public Attitudes Toward Torture," *IO* 67(1) 2013 (told torture is illegal → approval 44% → 38%)
  - `von2017public` = **not identified**; check bib.bib
  Either reword to "publics respond to legal information" or add a cite for opinion → courts.

### E. ICJ *Gambia v. Myanmar* briefing (for the law slide and Q&A)
- **Holding (Nov 19, 2026):** 9–6, Myanmar committed genocide against the Rohingya (2016–17 "clearance operations"). This is the **first ICJ finding that a state committed genocide**; *Bosnia* 2007 found only failure to prevent and punish. Also failed to prevent (9–6), failed to punish (11–4), breached provisional measures (11–4), no implementing legislation. Restitution, compensation, return of refugees; report due in 2 years. 17 separate opinions.
- **Acts found:** killing, serious bodily and mental harm, measures to prevent births.
- **Intent:** the "only reasonable inference" test is kept on paper (now called "a general test under international criminal law," para 442). What changed in practice:
  - inference "from an array of different factors" (para 387), not only a pattern of conduct
  - factors: context, selective targeting, acts that "violate the foundations" of the group (**sexual violence**, attacks on children), systematic scale (para 397)
  - genocidal intent can coexist with other aims, including collective punishment
  - heavy reliance on UN fact-finding rather than ICTY beyond-reasonable-doubt findings
  - conduct lawful under IHL can still be an act of genocide (paras 302–303)
  - the duty to prevent can be breached without a genocide finding
- **Reception:**
  - *Critical:* the joint dissent (Sebutinde, Tomka, Abraham, Xue, Nolte, Kress ad hoc) says the evidence doesn't make intent the only reasonable inference and the standard was lowered. Cohen & Shany (Just Security) say it blurs genocide with ethnic cleansing and crimes against humanity and unsettles the law. An "Unacknowledged Departure" series on Substack.
  - *Measured:* Milanovic (EJIL:Talk!) says the definition was not expanded but the evidentiary approach is more flexible, a fair point for the dissent; he faults the Court for not acknowledging the duty-to-prevent shift. Chatham House says it moves the law "ever so slightly."
  - *Defending:* Sands says the Court "has not weakened anything."
- **Pending cases:** *South Africa v. Israel*. Shany says it "gives South Africa more avenues"; others call it a "blueprint." Also *Ukraine v. Russia*, *DRC v. Rwanda*, *Nicaragua v. Germany*.
- **Talk mapping:**
  - Intent: the Court infers it, while the public needs it stated (+23) and discounts denial (as the Court discounted the counter-insurgency rationale).
  - **Acts:** the Court made sexual violence central; the public gives it the smallest label effect. This is the cleanest divergence.
  - Designation: the Court leaned on UN fact-finding; the public is unmoved by the messenger (UN arm weakest).
  - Obligation: both law and public decouple it from the label.
- Don't take a side on the majority vs. the dissent. Use the "blurring into ethnic cleansing" worry as motivation for the next study on lower-threshold terms.

### F. Did the ruling move responses? (done from aggregate outputs)
- **Between surveys, long report:** Exp 1 (Nov 4–12, before) vs. Exp 3 (Nov 20–28, after), control groups only:
  - genocide 41.3% → 38.9% (−2.4, 95% CI [−9.9, +5.1], p = .53)
  - fit 2.30 → 2.17
  - obligation yes 76.3% → 74.3% (p = .56)
  - legal accountability 48% → 49%; military 36% → 34%; all n.s.
- **What did change:** "Other Asia (Myanmar, Uyghurs, China…)" mentions rose from 2.8% → 5.7% of those naming an event (p = .004); in the full sample, 1.5% → 2.8% (p = .012).
- **Talk line:** *"The ICJ ruling shows up in what people thought of, not in how they judged."*
- **Caveats:** two samples eight days apart; "targeting" vs. "against" civilians wording; the midterms came just before Exp 1; the CI can't rule out a ~5-pt shift; the category lumps Myanmar with China and the Uyghurs.
- **Still to run (needs microdata, on Daniel's machine):** within Exp 4 (Nov 6–20, straddles the ruling). Find the timestamp column name in `label_raw`; the column name below is a guess:

```r
library(tidyverse); library(estimatr)
label_raw <- readRDS(file.path(LABEL_DIR, "2026-138b_client.rds")) %>% zap_labels()
names(label_raw) %>% str_subset("(?i)date|time|start|end")   # find the timestamp column
d <- label_d %>%                                             # analysis data from label_prep.R
  mutate(post_icj = as.Date(start_date) >= as.Date("2026-11-19"))   # rename to the real column
count(d, post_icj)                                           # enough post-ruling cases?
lm_robust(genocide_binary ~ post_icj + arm, data = d, se_type = "HC2")   # level shift
lm_robust(genocide_binary ~ post_icj * arm, data = d, se_type = "HC2")   # did label effects change?
```

### G. Literature to add (verified)
- Tobia, "Testing Ordinary Meaning," *Harvard Law Review* 134 (2020): anchors "folk definition."
- Kreps & Maxey, "Mechanisms of Morality," *JCR* 62(8) (2018): support for humanitarian intervention rests on moral obligation.
- ICTR, *Akayesu* (1998): rape as an act of genocide.
- ICTY Appeals, *Krstić* (2004): "substantial part."
- ICJ, *Gambia v. Myanmar* (2026), plus the commentary above.

## Working style (from Daniel)
- R / tidyverse, commented, non-verbose; Python only if asked.
- Be blunt; light polish before structural rewrites.
- Check every fact and citation before it goes on a slide.
- Consult Daniel on Israel–Palestine terminology.
- Stay on task.

---

# History

*Left by Daniel on 2026-12-07 for the next Claude Code session.*

## Update 2 (late, 2026-12-07): the working draft is `slides/workshop.tex`

Daniel picked the direction. **Audience: a department-wide political science workshop**, with faculty and grad students from American, CP, IR, policy/admin, criminal justice and public law. They will critique substance, story and methods.
- **Hook:** a broad puzzle with semi-generalizable evidence. The Google Trends slide is a placeholder for Daniel's screenshots. The in-sample real-world-event recall is already on a slide.
- **Lit and theory:** organized by subfield and stated clearly, leading to the hypotheses. **Replace the current lit slides with the paper's front end and its citations.** These are in `main.tex` inside Daniel's zipped LaTeX folder, which is not in the repo. Ask him for it.
- **Schema tracker:** the four components (intent · acts & scale · protected group · designation) run in the headline on every frame from the question to the conclusion. Keep it.
- **Appendix:** heavy, with a clickable contents page (A–H). Crosstabs live in D.
- **Source of truth for what was fielded:** the QSF files and `dashboard.html`, not the PAP. There were slight departures. The treatment wordings in A1 still come from the PAP and need checking against the QSF.
- **Obligation** = "Do governments have an obligation to respond?" (`support_action`).
- **Recall failures (Exp 1, 3)** are retained with a dummy. Confirmed robust to excluding them: appendix C4.
- **Appendix tables** are generated from `Figures/` CSVs by `slides/make_tables.py`, run as `python3 make_tables.py <repo>`. An R port is pending if Daniel wants one. Don't hand-edit `slides/tables/`.
- Options A–C (`slides/option*.tex`, `FLOW_OPTIONS.md`) are superseded. Keep them for reference only.

## Update (overnight, 2026-12-07)

Three draft flows already exist in `slides/`. Read `slides/FLOW_OPTIONS.md` first: it compares the options, summarizes the results so far (with source CSVs), and ends with open questions for Daniel. Start there. Ask Daniel those questions, then help him pick and merge an option into his real deck. Don't start over.

## Your task for the first part of the session

Do **not** edit slides yet. Read this note, the PAP (`Perceptions_of_Genocide-PAP v3.md`), the README, and the outputs in `Figures/`. Then propose a **slide-by-slide flow** for the talk that follows the schema below, and wait for Daniel to react before you write any LaTeX.

The slides are Beamer/LaTeX and are **not in this repo**. Ask Daniel for the `.tex` file, or for the Overleaf project, if you don't have it yet.

What to deliver:

1. A numbered outline: one line per slide, giving the title, the one claim the slide makes, and the figure or table it uses (with its filename in `Figures/`, where one exists).
2. A short list of gaps: results the story needs that don't exist yet, slides with no evidence behind them, and places where the PAP and the realized analysis differ.
3. Questions for Daniel. Ask them; don't guess.

## Daniel's notes (lightly cleaned, in his order)

**Start slow.** What is the internationally recognized definition, and what does it mean? Pre-empt: *I won't adjudicate today what is or is not genocide.* The talk is about what people think genocide is, how they understand it, and when they think they see it and designate it. It also probes a bit into *why* they think this way.

The questions are built around the international definition and how it shapes the designation of an act as genocide.

**Why this term?** It has a meaning and a high threshold. There are lower-threshold terms (crimes against humanity, war crimes, and designations within them such as ethnic cleansing), and we may go there next. For now we stay with understanding the term on its face. Why? The term is used a lot these days and has become contentious. In my circles I encounter it more often than I used to, and I want to understand how its use is shaped and is being shaped.

**What do we know so far (lit review)?** Judgments of violence are shaped by biases against "others" who are deemed more or less rightful, in predictable ways. But how does that intersect with designating a *label* for violence?
- Is it about victim and oppressor? (lit)
- Is it about racial/ethnic/religious/sectarian groupness? (lit)
- Is it about who is more or less deserving of violence by the state, and how that intersects with perceptions of security? (lit)

**Theory: what should we expect?** How does the definition operate?
- Strict textualness?
- Scale and scope?
- Targets and victims?
- Who designates it?
- The highest bar: intent.
- What is necessary, and what is sufficient?

(More theory building comes later.)

**Hypotheses follow this schema, and so do the results.** The schema is intent, severity and scale, label and organization, targeting. Integrate it throughout the talk and walk through the four components of the definition. Pose the central question as a core component of the definition, and carry it through, so the audience arrives at the research design already expecting these four treatments.

**Research design.** Then show the variants within each treatment, with one slide per experiment. Each slide gives the experiment's details: N, the treatment arms (2×2, 4 arms, or whatever the design is), and the expected outcomes on the DVs. Daniel listed the DVs as "genocide yes/no, obligation to [respond], genocide definitions."
- Slides 1–4: one experiment each.
- Slide 5: the four surveys pooled, across treatment and control arms.
- The DVs can be mentioned on these slides, but they probably need a slide of their own covering robustness and other measures. Summarize everything else there: these are things we can still look at and will look at.

**Results: here's the story so far.** Use the results headlines from before, and attach specific results in one frame of findings.
- Start with the baseline control. Show the control vignette again, then the variants.
- Run through the findings.
- Compile them, then look across them to examine and see what the pattern is.

**Then write the conclusion and return to the intro.** See how it flows.

## Mapping to check: the Convention's components and the four experiments

Genocide Convention, Art. II: *acts committed with intent to destroy, in whole or in part, a national, ethnical, racial or religious group, as such*, followed by the five enumerated acts (a)–(e). This text is quoted in the PAP, §"What is Genocide?". A first-pass mapping for Daniel to confirm or change:

| Component of the definition | Experiment | Arms (from PAP Table 1) |
|---|---|---|
| Intent ("intent to destroy… as such") | Exp 1: Intent | none / states intent / denies / denies + security rationale |
| Acts and "in whole or in part" (scale) | Exp 2: Tactic × Severity | control + {killing, sexual violence, infrastructure} × {hundreds, tens of thousands} |
| Protected group (national/ethnical/racial/religious) | Exp 3: Target group × Victim status | "civilians" + {political opposition, racial minority} × {militant, non-violent} |
| Who designates it | Exp 4: Organization × Labeling | none + {UN, HROs, US} × {"serious human rights abuses", "genocide"} |

Note that "who designates" is not part of the legal text. It is the *social* side of the definition, so decide how to frame that slide.

## Dataset and design quirks to raise with Daniel (don't resolve these yourself)

- **N per experiment.** The PAP gives only planned sizes (Table 9, and 10,000 total on the consent form). Pull the realized Ns, after the attention-check exclusions, from the scripts and outputs, and confirm them with Daniel.
- **Number of arms in Exp 1.** Table 1 lists four conditions (3a and 3b), but the power table counts three.
- **DV names.** Daniel's notes say "genocide yes/no, obligation, definitions." The PAP's primary DVs are classification (Y/N), fit (1–7), support for international action (Y/N) and preferred response. The obligation-to-respond item and the open-ended definitions (`definitions_open.R`) are post-treatment items. Ask which three he wants on the design slides.
- **Pooled slide.** Check what `cross_survey.R` and the pooled scripts (`label_pooled.R`, `target_pooled.R`) actually pool. It is either the controls across the four surveys or treatment vs. control. Confirm before building the slide.

## Style reminders

- Precise; walk through the bigger ideas in bullets; be blunt about weak spots in the flow.
- Code: R, tidyverse, commented, non-verbose.
- Check every citation and fact before putting it on a slide.
- Stay on task: flow first, then slides.

## Note for Dec 9 morning: is this about genocide or about Gaza?

Start here before touching slides. Red-team doc: https://claude.ai/artifact/Kg7as5LP1mrVtQn3bRo76s

- Gaza is the public's *prototype*, not its *rule*. 52% of those naming a real event named Israel/Gaza/Palestine (45–60% by survey); Holocaust 7%, Rwanda 1%. Gaza × arm interactions are n.s. in all four surveys (p = .21–.40; `Figures/gaza_interaction_summary.csv`). The mention is post-treatment.
- Questions to work through:
  1. Is Gaza the standard? (an exemplar, yes; a rule, no evidence so far)
  2. Should it be? (Article II applies case by case; one contested exemplar may polarize the word itself. Myanmar is now an adjudicated exemplar after the ICJ's Nov 19, 2026 ruling, yet only 1.5–5.7% mention "Other Asia")
  3. Is the study about genocide or about Gaza? (The design strips identity so the answer is "genocide"; Gaza is why it is urgent.)
  4. Does opinion shape international law, or the reverse? The slide says public opinion "feeds" courts, but the cited papers test law → opinion:
     - strezhnev2019rulers = Strezhnev, Simmons & Kim, "Rulers or Rules?", EJIL 2019 (illegality messages vs. elite cues, refugee policy)
     - wallace2013international = Wallace, "International Law and Public Attitudes Toward Torture", IO 67(1) 2013
     - von2017public = not identified; check bib.bib
  Read these and either reword the slide or add a cite for opinion → courts.
