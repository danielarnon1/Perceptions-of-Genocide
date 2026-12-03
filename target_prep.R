# =============================================================================
# Genocide Perceptions — Experiment 3 (Target group × Activity): load and recode
# Verasight #2026-267, fielded Nov 20–28, 2026 (fourth survey fielded). Not
# screened against the earlier surveys. Fielded control has no added sentence
# (the PAP described it as "targeting civilians in affected areas").
# Sourced by target_descriptives.R, target_analysis.R, target_pooled.R and the
# cross-survey scripts.
# =============================================================================

suppressMessages({
  library(tidyverse)
  library(haven)
})

TARGET_DIR <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\Surveys\Survey IV - Target Group and Activity)"
TARGET_OUT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\Figures\target)"
dir.create(TARGET_OUT, showWarnings = FALSE, recursive = TRUE)

TARM_LEVELS <- c("civ_baseline", "civ_pol_viol", "civ_pol_nonviol", "civ_rac_viol", "civ_rac_nonviol")
TARM_LABELS <- c("No group specified (control)",
                 "Political opposition — violent", "Political opposition — non-violent",
                 "Racial minority — violent", "Racial minority — non-violent")
TARM_SHORT  <- c("Control", "Opposition · violent", "Opposition · non-violent", "Minority · violent", "Minority · non-violent")

target_raw <- readRDS(file.path(TARGET_DIR, "2026-267_client.rds")) %>% zap_labels()

# Treatment labels verified against treatment_text (one text per condition).
# Recall check (attention_2: correct = "Country B") failures are retained and
# adjusted for via failed_recall, as in Exp 1. Verasight removed in-survey
# instructed-response failures before delivery.
target_all <- target_raw %>%
  mutate(
    failed_recall = as.integer(comprehension_check_fail == 1),
    passed_recall = failed_recall == 0,
    arm   = factor(treatment_condition, levels = TARM_LEVELS, labels = TARM_LABELS),
    arm_s = factor(treatment_condition, levels = TARM_LEVELS, labels = TARM_SHORT),
    group = factor(case_when(str_detect(treatment_condition, "_pol_") ~ "Political opposition",
                             str_detect(treatment_condition, "_rac_") ~ "Racial minority"),
                   c("Political opposition", "Racial minority")),
    violent = case_when(str_ends(treatment_condition, "_viol") & !str_ends(treatment_condition, "nonviol") ~ 1L,
                        str_ends(treatment_condition, "_nonviol") ~ 0L),

    # Main DVs (response type is select-all-that-apply, as in Exp 1)
    genocide_binary = as.integer(exp_1_genocide_force == 1),
    genocide_fit    = as.numeric(exp_1_genocide_leve),           # 1–5
    takeaction_cat  = factor(exp1_takeaction, 1:3, c("Yes", "No", "Not sure")),
    support_action  = as.integer(exp1_takeaction == 1),          # Yes vs. No / Not sure
    support_unsure  = as.integer(exp1_takeaction == 3),
    act_diplomatic   = as.integer(exp1_actiontype_1),
    act_economic     = as.integer(exp1_actiontype_2),
    act_humanitarian = as.integer(exp1_actiontype_3),
    act_legal        = as.integer(exp1_actiontype_4),
    act_military     = as.integer(exp1_actiontype_5),
    act_none         = as.integer(exp1_actiontype_6),

    # Demographics / pre-treatment (numeric codes per 2026-267 codebook; same as Exp 2 / Exp 4)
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

target_d <- target_all   # analytic sample: everyone, with failed_recall as a control

TARGET_CONTROLS <- c("ideology_num", "party_dem", "party_rep", "educ_num", "news_num", "age_cat", "female")

TBAL_VARS <- tribble(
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
