# Perceptions of Genocide

Analysis code and results for four survey experiments on how Americans decide whether violence against civilians counts as genocide (Van Nostrand, Schoner & Arnon).

**Interactive dashboard: [danielarnon1.github.io/Perceptions-of-Genocide/dashboard.html](https://danielarnon1.github.io/Perceptions-of-Genocide/dashboard.html)**

The dashboard has one tab per experiment and a fifth tab that compares results across all four surveys ([pooled results](https://danielarnon1.github.io/Perceptions-of-Genocide/dashboard.html#all)).

## Experiments

| Experiment | Manipulation | Analysis scripts |
|---|---|---|
| 1 | Stated intent | `intent_*.R` |
| 2 | Tactic × severity | `analysis.R`, `gaza_*.R`, `text_analysis.R` |
| 3 | Target group × activity | `target_*.R` |
| 4 | Organization × labeling | `label_*.R` |

Cross-survey and secondary analyses: `cross_survey.R`, `event_topics.R`, `definitions_open.R`, `secondary_heterogeneity.R`, `robustness.R`, `crosstabs*.R`. `build_dashboard_data.R` writes the data block in `dashboard.html`. Outputs (CSVs and figures) are in `Figures/`.

The pre-analysis plan is in `Perceptions_of_Genocide-PAP v3.md`. Respondent-level data and survey instruments are not included in this repository.
