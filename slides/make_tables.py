# Generates slides/tables/*.tex from Figures/ CSVs. Run: python3 make_tables.py <repo_root>
# Writes LaTeX appendix tables from the repo's Figures/ CSVs.
# Usage: python3 -I make_tables.py <repo_root>
import csv, sys, os, re
root = sys.argv[1]
F = os.path.join(root, "Figures")
OUT = os.path.join(root, "slides", "tables")
os.makedirs(OUT, exist_ok=True)

def rows(p): return list(csv.DictReader(open(os.path.join(F, p), encoding="utf-8")))
def esc(s):
    s = str(s)
    for a, b in [("\\", r"\textbackslash{}"), ("&", r"\&"), ("%", r"\%"), ("$", r"\$"), ("#", r"\#"),
                 ("_", r"\_"), ("<", r"$<$"), (">", r"$>$"), ("~", r"\textasciitilde{}"),
                 ("“", "``"), ("”", "''"), ("·", r"$\cdot$"), ("×", r"$\times$")]:
        s = s.replace(a, b)
    return s
def num(x, d=2):
    try: return f"{float(x):.{d}f}"
    except: return "--"
def pct(x):
    try: return f"{100*float(x):.0f}"
    except: return "--"
def pv(x):
    try:
        x = float(x)
        return "$<$.001" if x < .001 else f"{x:.3f}".lstrip("0")
    except: return "--"
def stars(q):
    try: q = float(q)
    except: return ""
    return "$^{***}$" if q < .001 else "$^{**}$" if q < .01 else "$^{*}$" if q < .05 else ""
def write(name, body):
    open(os.path.join(OUT, name + ".tex"), "w", encoding="utf-8").write(body)
def tab(cols, header, lines, size=r"\scriptsize"):
    return (size + "\n\\begin{tabular}{" + cols + "}\\toprule\n" + header + r"\\\midrule" + "\n"
            + "\n".join(l + r"\\" for l in lines) + "\n\\bottomrule\\end{tabular}\n")

# ---- 1. Treatment effects, main DVs, per experiment ----
exps = {"intent": "intent/intent_treatment_effects.csv", "tactic": "exp2_treatment_effects.csv",
        "target": "target/target_treatment_effects.csv", "label": "label/label_treatment_effects.csv"}
dvs = [("Genocide classification", "Genocide (Y/N)"), ("Obligation to respond (Yes", "Obligation to act (Y)"),
       ("Genocide fit", "Fit (1--5)")]
for k, p in exps.items():
    R = rows(p)
    for r in R: r["dv"] = re.sub(r"\s+", " ", r["dv"])
    conds = list(dict.fromkeys(r["condition"] for r in R if r["dv"].startswith("Genocide classification")))
    lines = []
    for c in conds:
        cells = [esc(c)]
        for pre, _ in dvs:
            for m in ["No controls", "With controls"]:
                hit = [r for r in R if r["condition"] == c and r["model"] == m and r["dv"].startswith(pre)]
                cells.append(f"{num(hit[0]['estimate'])}{stars(hit[0]['q_bh'])} ({num(hit[0]['std.error'])})" if hit else "--")
        lines.append(" & ".join(cells))
    hdr = ("Arm vs.\\ control & \\multicolumn{2}{c}{Genocide (Y/N)} & \\multicolumn{2}{c}{Obligation to act} & \\multicolumn{2}{c}{Fit (1--5)}\\\\\n"
           "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7} & Raw & Ctrls & Raw & Ctrls & Raw & Ctrls")
    write(f"effects_{k}", tab("@{}lcccccc@{}", hdr, lines, r"\tiny") +
          "\n{\\tiny OLS/LPM vs.\\ own control; SE in parentheses. Stars use BH-adjusted $q$: $^{*}<.05$, $^{**}<.01$, $^{***}<.001$.}\n")

# ---- 2. Arm means (all four DVs incl. support_action) ----
means = {"intent": "intent/intent_summary_means.csv", "target": "target/target_summary_means.csv",
         "label": "label/label_summary_means.csv"}
for k, p in means.items():
    lines = [f"{esc(r['arm'])} & {r['n']} & {pct(r['genocide_binary_mean'])} & {pct(r['support_action_mean'])} & {pct(r['support_unsure_mean'])} & {num(r['genocide_fit_mean'])}" for r in rows(p)]
    write(f"means_{k}", tab("@{}lrcccc@{}", "Arm & N & \\% genocide & \\% obligation: yes & \\% not sure & Fit", lines))
lines = [f"{esc(r['cond'])} & {r['n']} & {pct(r['mean_genocide'])} & {pct(r['mean_action'])} & {pct(r['mean_unsure'])} & {num(r['mean_fit'])}" for r in rows("exp2_summary_means.csv")]
write("means_tactic", tab("@{}lrcccc@{}", "Arm & N & \\% genocide & \\% obligation: yes & \\% not sure & Fit", lines))

# ---- 3. Sample & data quality ----
lines = [f"{esc(r['sv_lbl'])} & {int(float(r['N'])):,} & {num(r['median_minutes'],1)} & {pct(r['share_under_3min'])} & {pct(r['recall_fail']) if r['recall_fail']!='NA' else '--'} & {pct(r['open_def_answered'])} & {pct(r['named_real_event'])}" for r in rows("cross_survey/7b_data_quality.csv")]
write("data_quality", tab("@{}lrrrrrr@{}", "Survey & N & Median min. & \\% $<$3 min & \\% failed recall & \\% answered def. & \\% named real event", lines))

# ---- 4. Balance joint tests ----
lines = []
for k in ["intent", "target", "label"]:
    for r in rows(f"{k}/{k}_balance_joint_tests.csv"):
        lines.append(f"{k.capitalize()} & {esc(r['comparison'])} & {num(r['F'])} & {r['df1']} & {pv(r['p'])} & {r['n']}")
write("balance", tab("@{}llrrrr@{}", "Exp. & Comparison & Stat. & df & $p$ & N", lines, r"\tiny"))

# ---- 5. Robustness ----
lines = [f"{esc(r['survey'])} & {esc(r['condition'])} & {num(r['lpm'],3)} & {num(r['logit_ame'],3)} & {pv(r['logit_p'])}" for r in rows("robustness/logit_ame_vs_lpm.csv")]
write("robust_logit", tab("@{}llrrr@{}", "Survey & Arm & LPM & Logit AME & $p$", lines, r"\tiny"))
lines = [f"{esc(r['survey'])} & {esc(r['dv'])} & {num(r['unweighted'],3)} & {num(r['weighted'],3)}" for r in rows("robustness/weighted_descriptives.csv")]
write("robust_weights", tab("@{}llrr@{}", "Survey & DV & Unweighted & Weighted", lines, r"\tiny"))
lines = [f"{esc(r['survey'])} & {r['n']} & {pct(r['genocide_rate'])} & {num(r['fit_mean'])}" for r in rows("robustness/control_rates_all_surveys.csv")]
lines += [f"\\midrule Wording: short vs.\\ long control & & {pct(r['short_mean'])} vs.\\ {pct(r['long_mean'])} & $p$={pv(r['p_raw'])}" for r in rows("cross_survey/1_vignette_wording_controls.csv") if r["outcome"] == "Classified as genocide"]
write("robust_controls", tab("@{}lrrr@{}", "Control group & N & \\% genocide & Fit", lines))

# ---- 6. Crosstabs: summary of joint tests + level tables ----
T = rows("crosstabs/crosstabs_pooled_tests.csv")
lines = [f"{esc(r['label'])} & {int(r['n']):,} & {pv(r['p_joint'])} & {pct(r['gap'])} & {esc(r['hi_level'])} & {esc(r['lo_level'])} & {pv(r['p_het'])}" for r in T]
write("xtab_summary", tab("@{}lrrrllr@{}", "Characteristic & N & Joint $p$ & Gap (pts) & Highest & Lowest & Het.\\ across surveys $p$", lines, r"\tiny"))
L = rows("crosstabs/crosstabs_pooled_levels.csv")
labels = {r["var"]: r["label"] for r in T}
groups = {"demog1": ["age", "gender", "race"], "demog2": ["income", "educ"], "politics": ["party", "vote2024", "ideology"],
          "religion": ["religion", "religiosity"], "news": ["news", "warnews", "n_platforms"],
          "social1": ["sm_facebook", "sm_x", "sm_instagram", "sm_tiktok"], "social2": ["sm_youtube", "sm_other", "sm_none"]}
for g, vs in groups.items():
    lines = []
    for v in vs:
        lv = [r for r in L if r["var"] == v]
        lines.append(f"\\multicolumn{{6}}{{@{{}}l}}{{\\textbf{{{esc(labels[v])}}}}}")
        for r in lv:
            d = "ref." if r["diff"] in ("0", "NA") or r["diff_p"] == "NA" else f"{100*float(r['diff']):+.0f}"
            lines.append(f"\\quad {esc(r['level'])} & {int(r['n']):,} & {pct(r['raw'])} & {pct(r['adj'])} & {d} & {pv(r['diff_p']) if r['diff_p']!='NA' else ''}")
    write(f"xtab_{g}", tab("@{}lrrrrr@{}", "Level & N & \\% genocide (raw) & Adj. & Diff.\\ vs.\\ ref. & $p$", lines, r"\tiny"))

# ---- 7. Definitions, attitudes, events, Gaza ----
lines = [f"{esc(r['survey'])} & {int(r['n']):,} & " + " & ".join(pct(r[c]) for c in ["group","killing","elimination","scale","intent","systematic","civilians","legal"]) for r in rows("definitions/definitions_prevalence.csv")]
write("definitions", tab("@{}lrrrrrrrrr@{}", "Survey & N & Group & Killing & Elim. & Scale & Intent & System. & Civilians & Legal", lines, r"\tiny") +
      "\n{\\tiny \\% of open-ended definitions mentioning each criterion; responses can mention several.}\n")
lines = [f"{esc(r['sv_lbl'])} & " + " & ".join(pct(r[c]) for c in ["att_commit","att_obligation","att_symbolic","att_avoid","att_reserve"]) for r in rows("cross_survey/6a_term_attitudes_agree_share_by_survey.csv")]
write("attitudes", tab("@{}lrrrrr@{}", "Survey & Should commit to action & Moral obligation & Used symbolically & Avoid unless acting & Reserve for worst", lines, r"\tiny") +
      "\n{\\tiny \\% agree or strongly agree.}\n")
lines = [f"{esc(r['topic'])} & {int(r['n']):,} & {pct(r['share'])}" for r in rows("event_topics/dict_topic_shares_overall.csv")]
write("events", tab("@{}lrr@{}", "Topic mentioned & n & \\% of those naming an event", lines, r"\tiny"))
lines = [f"{esc(r['survey'])} & {int(r['n']):,} & {int(r['n_real_world']):,} & {int(r['n_gaza'])} & {pct(r['share_gaza_of_real_world'])} & {num(r['gaza_main_est'],3)} & {pv(r['joint_interaction_p'])}" for r in rows("gaza_interaction_summary.csv")]
write("gaza", tab("@{}lrrrrrr@{}", "Survey & N & Named event & Gaza mention & \\% of named & Main est. & Interaction $p$", lines, r"\tiny"))
print("tables written:", sorted(os.listdir(OUT)))

# ---- 8. Recall / attention handling: main spec vs. exclusion ----
lines = []
spec = {"intent": ("intent/intent_treatment_effects.csv", "intent/intent_robustness.csv", "Genocide binary, recall failures excluded (PAP rule)", "Exp 1"),
        "target": ("target/target_treatment_effects.csv", "target/target_robustness.csv", "Genocide binary, recall failures excluded (PAP rule)", "Exp 3"),
        "label": ("label/label_treatment_effects.csv", "label/label_robustness.csv", "Genocide binary, attention failures kept", "Exp 4")}
for k, (mainf, robf, chk, lab) in spec.items():
    M = {r["condition"]: r for r in rows(mainf) if r["model"] == "No controls" and r["dv"].startswith("Genocide classification")}
    for r in rows(robf):
        if r["check"] != chk: continue
        m = M[r["condition"]]
        lines.append(f"{lab} & {esc(r['condition'])} & {num(m['estimate'],3)} & {pv(m['p.value'])} & {num(r['estimate'],3)} & {pv(r['p.value'])}")
write("robust_recall", tab("@{}llrrrr@{}", "Exp. & Arm & Main est. & $p$ & Alt.\\ sample est. & $p$", lines, r"\tiny") +
      "\n{\\tiny Exp 1, 3: main = failures retained with a failed-recall dummy; alt.\\ = failures excluded. Exp 4: main = 3 attention failures excluded; alt.\\ = kept.}\n")
print("recall table done")
