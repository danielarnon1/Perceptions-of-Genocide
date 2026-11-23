# =============================================================================
# Genocide Perceptions — Experiment 4 (Organization × Labeling): load and recode
# Verasight #2026-138b, fielded Nov 6–20, 2026 (third survey fielded). Excludes
# panelists from survey 2026-138a (Exp 2); not screened against 2026-241 (Exp 1),
# which was in the field at the same time.
# Sourced by label_descriptives.R, label_analysis.R and the cross-survey scripts.
# =============================================================================

suppressMessages({
  library(tidyverse)
  library(haven)
})

LABEL_DIR <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\Surveys\Genocide Perceptions - Survey III Labeling and Organizations)"
LABEL_OUT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\Figures\label)"
dir.create(LABEL_OUT, showWarnings = FALSE, recursive = TRUE)

LARM_LEVELS <- c("org_baseline", "org_un_hr", "org_un_gen", "org_hro_hr", "org_hro_gen", "org_us_hr", "org_us_gen")
LARM_LABELS <- c("No characterization (control)",
                 "UN — “serious human rights abuses”", "UN — “genocide”",
                 "Human rights groups — “serious human rights abuses”", "Human rights groups — “genocide”",
                 "US government — “serious human rights abuses”", "US government — “genocide”")
LARM_SHORT  <- c("Control", "UN · abuses", "UN · genocide", "HRO · abuses", "HRO · genocide", "US · abuses", "US · genocide")

label_raw <- readRDS(file.path(LABEL_DIR, "2026-138b_client.rds")) %>% zap_labels()

# Treatment labels verified against treatment_text (each condition has one text).
# PAP: exclude attention-check failures (color item; 3 respondents).
label_all <- label_raw %>%
  mutate(
    passed_attention = attention == 1,
    arm   = factor(treatment_condition, levels = LARM_LEVELS, labels = LARM_LABELS),
    arm_s = factor(treatment_condition, levels = LARM_LEVELS, labels = LARM_SHORT),
    source = factor(case_when(str_detect(treatment_condition, "_un_") ~ "United Nations",
                              str_detect(treatment_condition, "_hro_") ~ "Human rights organizations",
                              str_detect(treatment_condition, "_us_") ~ "US government"),
                    c("United Nations", "Human rights organizations", "US government")),
    label_gen = case_when(str_ends(treatment_condition, "_gen") ~ 1L, str_ends(treatment_condition, "_hr") ~ 0L),

    # Main DVs (same coding as Exp 2)
    genocide_binary = as.integer(exp_1_genocide_force == 1),
    genocide_fit    = as.numeric(exp_1_genocide_leve),           # 1–5
    takeaction_cat  = factor(exp1_takeaction, 1:3, c("Yes", "No", "Not sure")),
    support_action  = as.integer(exp1_takeaction == 1),          # Yes vs. No / Not sure
    support_unsure  = as.integer(exp1_takeaction == 3),
    act_diplomatic   = as.integer(exp1_actiontype == 1),          # most-supported response (select one)
    act_economic     = as.integer(exp1_actiontype == 2),
    act_humanitarian = as.integer(exp1_actiontype == 3),
    act_legal        = as.integer(exp1_actiontype == 4),
    act_military     = as.integer(exp1_actiontype == 5),
    act_none         = as.integer(exp1_actiontype == 6),

    # Demographics / pre-treatment (numeric codes per 2026-138b codebook)
    age_cat      = as.numeric(age),
    female       = case_when(gender == 2 ~ 1, gender == 1 ~ 0, TRUE ~ NA_real_),
    educ_num     = as.numeric(educ),
    college      = as.numeric(educ >= 5),
    income_num   = if_else(income == 8, NA_real_, as.numeric(income)),
    employ_ft    = as.numeric(employ == 1),
    retired      = as.numeric(employ == 5),
    rel_protestant = if_else(religion == 9, NA_real_, as.numeric(religion == 1)),
    rel_catholic   = if_else(religion == 9, NA_real_, as.numeric(religion == 2)),
    rel_none       = if_else(religion == 9, NA_real_, as.numeric(religion == 8)),
    religiosity_num = as.numeric(religiosity),
    party_rep    = as.numeric(party == 1),
    party_dem    = as.numeric(party == 2),
    party_ind    = as.numeric(party == 3),
    ideology_num = as.numeric(ideology),
    news_num     = 6 - as.numeric(pre_news),                      # recoded so 5 = extremely closely
    news_war_num = 6 - as.numeric(pre_news_war),
    white    = as.numeric(vs_race == "White"),
    hispanic = as.numeric(vs_hispanic == "Yes"),
    metro    = case_when(vs_metro == "Metropolitan" ~ 1, vs_metro == "Non-metro" ~ 0, TRUE ~ NA_real_)
  )

label_d <- filter(label_all, passed_attention)

LABEL_CONTROLS <- c("ideology_num", "party_dem", "party_rep", "educ_num", "news_num", "age_cat", "female")

LBAL_VARS <- tribble(
  ~var,             ~label,                          ~type,
  "age_cat",        "Age (category, 1–8)",           "num",
  "female",         "Female",                        "bin",
  "educ_num",       "Education (1–7)",               "num",
  "college",        "4-year degree or more",         "bin",
  "income_num",     "Income (1–7)",                  "num",
  "employ_ft",      "Employed full time",            "bin",
  "retired",        "Retired",                       "bin",
  "rel_protestant", "Protestant / Christian",        "bin",
  "rel_catholic",   "Catholic",                      "bin",
  "rel_none",       "No religion",                   "bin",
  "religiosity_num","Religious attendance (1–6)",    "num",
  "party_dem",      "Democrat",                      "bin",
  "party_rep",      "Republican",                    "bin",
  "party_ind",      "Independent",                   "bin",
  "ideology_num",   "Ideology (1 = very lib, 5)",    "num",
  "news_num",       "Follows intl. news (1–5)",      "num",
  "news_war_num",   "Follows war news (1–5)",        "num",
  "white",          "White (panel profile)",         "bin",
  "hispanic",       "Hispanic (panel profile)",      "bin",
  "metro",          "Metropolitan (panel profile)",  "bin"
)
