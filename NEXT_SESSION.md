# Next session: build the flow of the presentation

*Left by Daniel on 2026-12-07 for the next Claude Code session. Read this before doing anything else.*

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
