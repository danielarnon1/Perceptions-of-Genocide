# Three ways to tell this talk

*Drafted overnight, 2026-12-07, from `NEXT_SESSION.md`. Every number below comes from the CSVs in `Figures/`; the file is named next to each one. Nothing here has been put on your existing slides.*

All three options keep your spine (**definition → why this term → what we know → theory → design → results → conclusion that returns to the intro**). They differ in what the talk is *about*, and that changes the order of the middle and what the conclusion lands on.

| | A. Definition as scaffold | B. Folk vs. legal definition | C. Threshold ladder |
|---|---|---|---|
| Core question | Which parts of the legal definition move people? | Do people use the definition they say they use? | What pushes a case over the line? |
| Organizing device | The four components, carried from intro to results | A gap: what people *say* vs. what *moves* them | One ranked "ladder" of every treatment |
| Best for | Academic job talk / conference | Academic seminar; strongest "finding" | Public talk, layman register |
| Frames | ~22 | ~20 | ~16 |
| File | `optionA-definition-scaffold.tex` | `optionB-folk-vs-legal.tex` | `optionC-threshold-ladder.tex` |

---

## The results story so far (shared by all three)

- **Baseline is not zero.** A bare "campaign against its people", with no detail, is called genocide by 30–41% of respondents, depending on the survey (`robustness/control_rates_all_surveys.csv`). Part of that spread comes from vignette wording. The longer control text gets about 9 pts more than the shorter one (31% vs. 40%, `cross_survey/1_vignette_wording_controls.csv`). **This needs explaining before results.**
- **Intent (Exp 1).** A stated intent to destroy adds +23 pts (41% → 65%). Denial, with or without a security rationale, is indistinguishable from silence: +6 and +3, both n.s. (`intent/intent_treatment_effects.csv`).
- **Acts and scale (Exp 2).** Every tactic moves classification, and killing moves it most: +29 to +30 for hundreds and +38 for tens of thousands. Scale matters for killing only. For sexual violence it goes from +12 to +18, and for infrastructure it *falls* from +22 to +17 (`exp2_treatment_effects.csv`).
- **Group (Exp 3).** A racial minority beats a political opposition by +13 pts pooled (p < .001). Whether the targets are militant or non-violent does nothing: +1 pt, p = .64 (`target/pooled_contrasts.csv`). The pattern matches the Convention's protected-group logic. It *does not* fit an innocence/deservingness logic, which cuts against PAP H3.
- **Designation (Exp 4).** The word matters a little and the messenger doesn't. Calling it "genocide" rather than "serious abuses" adds +7.7 pts pooled (p < .001). Differences among the UN, HROs and the US are jointly n.s. (p = .25). No single arm survives the BH correction (`label/pooled_contrasts.csv`, `label/label_treatment_effects.csv`).
- **Classification ≠ obligation.** About 70–76% in every control say the international community should act. Treatments that move the label barely move obligation (intent: +3, n.s.; killing: 0 to +5, n.s.). The exception is sexual violence: it raises obligation the *most* (+9 to +11, q ≤ .002) while raising the label the *least* (`exp2_treatment_effects.csv`). Across individuals, those who call it genocide are about 17 pts more likely to support action (`cross_survey/3a_…csv`), but that link is correlational.
- **Folk definitions (open-ended).** When people define genocide in their own words, about 40–50% mention a group and 37–48% mention killing. Only 15–21% mention intent (`definitions/definitions_prevalence.csv`). Yet stated intent is one of the biggest levers. **That gap is Option B's whole talk.**
- **Attitudes.** About 82% agree there is a moral obligation to intervene in genocide. About 60% say the term should be reserved for the worst cases, and about 45% say it is used symbolically (`cross_survey/6a_…csv`).

---

## Option A — Definition as scaffold (closest to your note)

The legal definition is the map. Each component becomes a question, then a hypothesis, then an experiment, then a result, in the same order every time, so the audience is waiting for the four treatments before the design section.

1. Title
2. Start slow: *"I won't adjudicate what is or isn't genocide today."*
3. Article II, the text
4. Article II, decomposed into four pieces: **intent** · **protected group** · **acts and "in whole or in part"** · (social layer) **who designates**
5. Why this term: a high threshold, the lower-threshold neighbors (CAH, war crimes, ethnic cleansing), and how much more often it's used now
6. Central question: *how do people decide something is genocide, and does the definition shape that?*
7. What we know: biases about "rightful" others (Manekin & Mitts 2022; Wasow 2020; Edwards & Arnon 2021; Cordell 2025)
8. What we know, three candidate logics: victim/oppressor · groupness · deservingness and security **[cites needed]**
9. Theory: how might the definition operate? Textual · scale/scope · targets · designator · intent; what is necessary and what is sufficient
10. Hypotheses, mapped one-to-one onto the four components
11. Design overview: one vignette, four modules, one control each, N ≈ 8,000
12. Shared vignette (the control text)
13. Exp 1: Intent
14. Exp 2: Tactic × Severity
15. Exp 3: Target group × Activity
16. Exp 4: Organization × Label
17. Pooled design, plus the DVs and what else we measured
18. Results: the baseline (control rates, and the wording caveat)
19. Results by component: four frames, or one 2×2 frame
20. Everything on one scale (`fig2_all_treatments_one_scale.png`)
21. Classification ≠ obligation
22. Conclusion: back to the four components. Which ones does the public use?

**Strength:** it is exactly the arc you described and it is easy to follow. **Risk:** it is long, and the most interesting finding (the say/do gap and the obligation decoupling) arrives at minute 35.

## Option B — Folk vs. legal definition (puzzle-driven)

Open with what *people* say genocide is, then hold that against the law. People name groups and killing. The law's bar is intent. The experiments ask which components actually move people. The answer: intent moves them a lot even though few name it; group moves them; killing at scale moves them; the label moves them a little.

1. Title
2. "Not adjudicating": same frame as A
3. *Ask the room:* what makes something genocide? (open-ended prompt)
4. What 8,000 Americans said (definitions prevalence: group, killing; intent rare)
5. What the law says (Article II), with the components highlighted
6. The gap: a folk definition vs. the legal one. Why it matters: obligation, politics, and how often the term is used now
7. What we know about perceptions of violence (one slide, condensed)
8. Theory: necessary vs. sufficient, and four expectations
9. Design: one vignette, four levers (the four experiments on one slide, as a table)
10. The control vignette
11. Result 1, intent: people don't *say* it, but it moves them
12. Result 2, acts and scale: killing dominates; scale only matters for killing
13. Result 3, group: race, not innocence
14. Result 4, designation: the word, not the messenger
15. All on one scale
16. Twist: the label ≠ the obligation (sexual violence)
17. What's next: robustness, heterogeneity, lower-threshold terms
18. Conclusion: the public's working definition, written out as a sentence
19. Back to the room's answers from slide 3
20. Appendix: the per-experiment design slides (N, arms) live here

**Strength:** it has a real finding up front and a clean arc that closes on the room's own answers. **Risk:** per-experiment design detail moves to the appendix, which is the reverse of your RD plan, and the definitions DV becomes the headline. Is the open-ended coding solid enough to carry that?

## Option C — Threshold ladder (public / layman register)

Treat genocide as a line people cross. Start with one-third crossing it on almost no information, then climb: what moves people over 50%?

1. Title
2. "Not adjudicating"
3. The definition in plain words
4. Why ask: the word is everywhere now
5. The experiment in one picture: a news story, one sentence changed
6. Step 0: one in three already call it genocide (control)
7. Step 1: say it's a racial minority (+11)
8. Step 2: call it "genocide" (+8 HRO / +7 US / +2 UN)
9. Step 3: the leader says "destroy them" (+23, to 65%)
10. Step 4: tens of thousands killed (+38, to 70%)
11. What *doesn't* move people: denial, the messenger, whether the victims fought back
12. The ladder, one chart (pgfplots, built from the CSVs)
13. Calling it genocide ≠ wanting to act
14. What this means for how we argue about the word
15. Back to the definition: which parts people use, and which they skip
16. Thanks / questions

**Strength:** short, vivid and accessible, with a single image to remember. **Risk:** it mixes arms across four separate surveys with different baselines into one ladder. That's fine for a public talk as long as it's framed as "points above that survey's control", but it's not for referees.

---

## Questions for you in the morning

1. **Audience and length.** Which talk is this: job talk, seminar, conference, or public? That mostly picks the option.
2. **The three DVs.** Your note says genocide yes/no, obligation, and definitions. Is "obligation" the *support-for-action* item (Y/N/Not sure) or the Likert *moral obligation to intervene*? The files use both.
3. **Fit scale.** The outputs say fit is **1–5**; the PAP says 1–7. Which is right?
4. **Exclusions.** Exp 1 and Exp 3 report failed recall checks (17 and 16 in the controls), but the analytic Ns equal the raw Ns. Were failures kept on purpose?
5. **Vignette wording.** The surveys used a short and a long control text. Which surveys got which? That bears on the 30–41% baseline spread.
6. **Response-preference items.** These look multi-select in Exp 1 and 3 but single-choice ("most supported") in Exp 2 and 4. Confirm before pooling them on a slide.
7. **Lit.** I put placeholders, not citations, on the victim/oppressor, groupness and deservingness/security slides. Which works do you want there?
8. **Terminology.** The examples slide in "why this term" will touch current cases. Which cases, and in what wording, for this audience?
