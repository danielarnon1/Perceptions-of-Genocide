# =============================================================================
# Builds the data block for dashboard.html from the analysis outputs.
# Run after analysis.R, intent_analysis.R and gaza_interaction.R.
# Replaces everything between the "// <<DATA" and "// DATA>>" lines.
# =============================================================================

suppressMessages({ library(tidyverse); library(jsonlite) })
ROOT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions)"
FIG  <- file.path(ROOT, "Figures")

DV_KEYS  <- c("genocide_binary", "genocide_fit", "support_action", "support_unsure", "act_diplomatic", "act_economic",
              "act_humanitarian", "act_legal", "act_military", "act_none")
MODEL_KEYS <- c("No controls" = "no", "With controls" = "ctrl")

eff_block <- function(eff, cond_order) {
  dv_order <- unique(eff$dv)
  stopifnot(length(dv_order) == length(DV_KEYS))
  setNames(lapply(dv_order, function(lbl) {
    sub <- filter(eff, dv == lbl)
    setNames(lapply(names(MODEL_KEYS), function(m) {
      s <- sub %>% filter(model == m) %>% slice(match(cond_order, condition))
      stopifnot(nrow(s) == length(cond_order))
      transmute(s, e = estimate, lo = conf.low, hi = conf.high, p = p.value, q = q_bh)
    }), MODEL_KEYS)
  }), DV_KEYS)
}

gaza_block <- function(sv, conds) {
  pr <- read_csv(file.path(FIG, "gaza_interaction_preds.csv"), show_col_types = FALSE) %>% filter(survey == sv)
  ef <- read_csv(file.path(FIG, "gaza_interaction_effects.csv"), show_col_types = FALSE) %>% filter(survey == sv)
  sm <- read_csv(file.path(FIG, "gaza_interaction_summary.csv"), show_col_types = FALSE) %>% filter(survey == sv)
  grp <- function(g) pr %>% filter(gaza_f == g) %>% slice(match(conds, condition)) %>%
    transmute(e = fit, lo = lwr, hi = upr, n)
  egrp <- function(g) ef %>% filter(group == g) %>% slice(match(conds[-1], condition)) %>%
    transmute(e = estimate, lo = conf.low, hi = conf.high, p = p.value)
  list(pred = list(no = grp("Did not think of Israel/Gaza"), yes = grp("Thought of Israel/Gaza")),
       eff  = list(no = egrp("Did not think of Israel/Gaza"), yes = egrp("Thought of Israel/Gaza"),
                   diff = egrp("Difference (interaction)")),
       n = sm$n, n_gaza = sm$n_gaza, share = sm$share_gaza, n_rw = sm$n_real_world,
       share_rw = sm$share_gaza_of_real_world, joint_p = sm$joint_interaction_p,
       main_e = sm$gaza_main_est, main_p = sm$gaza_main_p)
}

# --- Experiment 2: tactic × severity -----------------------------------------
t_means <- read_csv(file.path(FIG, "exp2_summary_means.csv"), show_col_types = FALSE)
t_conds <- t_means$cond
tactic <- list(
  n = t_means$n,
  means = list(genocide_binary = t_means$mean_genocide, genocide_fit = t_means$mean_fit,
               support_action = t_means$mean_action, support_unsure = t_means$mean_unsure) %>%
    c(setNames(lapply(DV_KEYS[5:10], function(k) t_means[[paste0("mean_", k)]]), DV_KEYS[5:10])),
  eff = eff_block(read_csv(file.path(FIG, "exp2_treatment_effects.csv"), show_col_types = FALSE), t_conds[-1]),
  gaza = gaza_block("tactic", t_conds),
  sev = read_csv(file.path(FIG, "exp2_factorial.csv"), show_col_types = FALSE) %>%
    transmute(dv, term, e = estimate, lo = conf.low, hi = conf.high, p = p.value)
)

# --- Experiment 1: intent -----------------------------------------------------
i_means <- read_csv(file.path(FIG, "intent", "intent_summary_means.csv"), show_col_types = FALSE)
i_conds <- i_means$arm
intent <- list(
  n = i_means$n,
  means = setNames(lapply(DV_KEYS, function(k) i_means[[paste0(k, "_mean")]]), DV_KEYS),
  eff = eff_block(read_csv(file.path(FIG, "intent", "intent_treatment_effects.csv"), show_col_types = FALSE), i_conds[-1]),
  gaza = gaza_block("intent", i_conds),
  prec = read_csv(file.path(FIG, "intent", "intent_precision.csv"), show_col_types = FALSE) %>%
    filter(dv == "genocide_binary") %>% transmute(condition, mde = mde_80, ci90_low, ci90_high, equiv = equiv_bound_rejectable)
)

# --- Experiment 4: organization × labeling ------------------------------------
l_means <- read_csv(file.path(FIG, "label", "label_summary_means.csv"), show_col_types = FALSE)
l_conds <- l_means$arm
label <- list(
  n = l_means$n,
  means = setNames(lapply(DV_KEYS, function(k) l_means[[paste0(k, "_mean")]]), DV_KEYS),
  eff = eff_block(read_csv(file.path(FIG, "label", "label_treatment_effects.csv"), show_col_types = FALSE), l_conds[-1]),
  gaza = gaza_block("label", l_conds),
  sev = read_csv(file.path(FIG, "label", "label_factorial.csv"), show_col_types = FALSE) %>%
    transmute(dv, term, e = estimate, lo = conf.low, hi = conf.high, p = p.value),
  prec = read_csv(file.path(FIG, "label", "label_precision.csv"), show_col_types = FALSE) %>%
    transmute(condition, mde = mde_80, ci90_low, ci90_high, equiv = equiv_bound_rejectable)
)

# --- Experiment 3: target group × activity -------------------------------------
g_means <- read_csv(file.path(FIG, "target", "target_summary_means.csv"), show_col_types = FALSE)
g_conds <- g_means$arm
target <- list(
  n = g_means$n,
  means = setNames(lapply(DV_KEYS, function(k) g_means[[paste0(k, "_mean")]]), DV_KEYS),
  eff = eff_block(read_csv(file.path(FIG, "target", "target_treatment_effects.csv"), show_col_types = FALSE), g_conds[-1]),
  gaza = gaza_block("target", g_conds),
  sev = read_csv(file.path(FIG, "target", "target_factorial.csv"), show_col_types = FALSE) %>%
    transmute(dv, term, e = estimate, lo = conf.low, hi = conf.high, p = p.value),
  prec = read_csv(file.path(FIG, "target", "target_precision.csv"), show_col_types = FALSE) %>%
    transmute(condition, mde = mde_80, ci90_low, ci90_high, equiv = equiv_bound_rejectable)
)

# Pooled treatments (Exp 4: by label / by organization; Exp 3: by group / by activity)
pool_block <- function(folder, pl, short) {
  P <- read_csv(file.path(FIG, folder, "pooled_effects_all_outcomes.csv"), show_col_types = FALSE) %>% filter(pooling == pl)
  groups <- unique(P$group)
  list(groups = unname(short[groups]),
       eff = setNames(lapply(DV_KEYS, function(k) setNames(lapply(names(MODEL_KEYS), function(m) {
         P %>% filter(dv == k, model == m) %>% slice(match(groups, group)) %>% transmute(e = estimate, lo = conf.low, hi = conf.high, p = p.value)
       }), MODEL_KEYS)), DV_KEYS),
       cmp = setNames(lapply(DV_KEYS, function(k) setNames(lapply(names(MODEL_KEYS), function(m) {
         r <- P %>% filter(dv == k, model == m) %>% slice(1); list(e = r$contrast_est, p = r$contrast_p)
       }), MODEL_KEYS)), DV_KEYS))
}
label$pooled <- list(
  label = pool_block("label", "label", c("“Serious human rights abuses” (any organization)" = "“Abuses” label",
                                "“Genocide” (any organization)" = "“Genocide” label")),
  organization = pool_block("label", "organization", c("United Nations (either label)" = "United Nations",
                                              "Human rights organizations (either label)" = "Human rights orgs",
                                              "US government (either label)" = "US government")))
target$pooled <- list(
  label = pool_block("target", "group", c("Political opposition (either activity)" = "Political opposition",
                                          "Racial minority (either activity)" = "Racial minority")),
  organization = pool_block("target", "activity", c("Violent (either group)" = "Violent",
                                                    "Non-violent (either group)" = "Non-violent")))

# Moderator balance for the Gaza analysis, and control-group comparability across surveys
gz_bal <- read_csv(file.path(FIG, "gaza_moderator_balance.csv"), show_col_types = FALSE)
gz_set <- function(obj, sv) { b <- filter(gz_bal, survey == sv); obj$gaza$bal_rw <- b$p_real_world_by_arm; obj$gaza$bal_gz <- b$p_gaza_by_arm; obj }
tactic <- gz_set(tactic, "tactic"); intent <- gz_set(intent, "intent"); label <- gz_set(label, "label"); target <- gz_set(target, "target")
ctl_cmp <- read_csv(file.path(FIG, "robustness", "control_comparability.csv"), show_col_types = FALSE)
ctl_all <- read_csv(file.path(FIG, "robustness", "control_rates_all_surveys.csv"), show_col_types = FALSE)
comparability <- list(ctl_e2 = ctl_all$genocide_rate[ctl_all$survey == "tactic"], ctl_e1 = ctl_all$genocide_rate[ctl_all$survey == "intent"],
                      ctl_e4 = ctl_all$genocide_rate[ctl_all$survey == "label"], ctl_e3 = ctl_all$genocide_rate[ctl_all$survey == "target"],
                      p_e1_e2 = ctl_cmp$p[1],
                      p_e3_e2 = read_csv(file.path(FIG, "robustness", "control_vs_exp2.csv"), show_col_types = FALSE) %>% filter(survey == "target") %>% pull(p))
tactic$cmp <- comparability; intent$cmp <- comparability; label$cmp <- comparability; target$cmp <- comparability

# --- Post-treatment attitude descriptives (pooled across conditions) ---------
att_desc   <- read_csv(file.path(FIG, "secondary", "attitudes_descriptives.csv"), show_col_types = FALSE)
therm_bins <- read_csv(file.path(FIG, "secondary", "thermometer_bins.csv"), show_col_types = FALSE)
att_items <- function(sv, items) {
  lapply(intersect(items, unique(att_desc$item[att_desc$survey == sv])), function(it) {
    a <- att_desc %>% filter(survey == sv, item == it) %>% arrange(level)
    list(k = it, mean = a$mean[1], n = a$n_valid[1], shares = a$share)
  })
}
att_block <- function(sv) {
  out <- list(likert = att_items(sv, c("reserve", "commit", "moral", "symbolic", "avoid")),
              emotions = att_items(sv, c("anger", "fear", "disgust", "sadness", "contempt")))
  tb <- filter(therm_bins, survey == sv)
  if (nrow(tb)) out$therm <- lapply(unique(tb$item), function(it) {
    a <- tb %>% filter(item == it) %>% arrange(bin)
    list(k = it, mean = a$mean[1], median = a$median[1], n = a$n_valid[1], bins = a$share)
  })
  out
}
tactic$att <- att_block("tactic")
intent$att <- att_block("intent")
label$att  <- att_block("label")
target$att <- att_block("target")

# --- Cross tabs: share saying "genocide" by respondent characteristic --------
xt  <- read_csv(file.path(FIG, "crosstabs", "crosstabs_genocide_binary.csv"), show_col_types = FALSE)
xtc <- read_csv(file.path(FIG, "crosstabs", "crosstabs_chisq.csv"), show_col_types = FALSE)
XT_VARS <- c("age", "gender", "race", "income", "educ", "party", "vote2024", "ideology", "religion", "religiosity",
             "news", "warnews", "n_platforms")
XT_PLAT <- c(sm_facebook = "Facebook", sm_x = "Twitter/X", sm_instagram = "Instagram", sm_tiktok = "TikTok",
             sm_youtube = "YouTube", sm_other = "Other platform", sm_none = "No social media")
xtab_block <- function(sv_label, overall) {
  x <- filter(xt, survey == sv_label); cc <- filter(xtc, survey == sv_label)
  vars <- setNames(lapply(XT_VARS, function(v) {
    r <- filter(x, var == v)
    list(p_chi = cc$p_chi[cc$var == v], rows = transmute(r, level, n, p, lo, hi))
  }), XT_VARS)
  plat <- lapply(names(XT_PLAT), function(v) {
    r <- filter(x, var == v); u <- r[str_ends(r$level, " user"), ]; nu <- r[str_ends(r$level, "non-user"), ]
    list(platform = XT_PLAT[[v]], p_chi = cc$p_chi[cc$var == XT_PLAT[[v]]],
         user = list(p = u$p, lo = u$lo, hi = u$hi, n = u$n), non = list(p = nu$p, lo = nu$lo, hi = nu$hi, n = nu$n))
  })
  list(overall = overall, vars = vars, platforms = plat)
}
ses_comp <- read_csv(file.path(FIG, "crosstabs", "ses_news_composition.csv"), show_col_types = FALSE)
ses_jnt  <- read_csv(file.path(FIG, "crosstabs", "ses_news_joint_by_survey.csv"), show_col_types = FALSE)
ses_int  <- read_csv(file.path(FIG, "crosstabs", "ses_news_interaction_by_survey.csv"), show_col_types = FALSE)
ses_block <- function(sv_label) {
  WAR <- "Follows news on wars and violence against civilians"
  grp <- function(lbl) {
    comp <- filter(ses_comp, survey == sv_label, ses == lbl)
    j <- filter(ses_jnt, survey == sv_label, ses == lbl, news == WAR)
    lapply(unique(comp$level), function(l) {
      cc <- filter(comp, level == l); a <- filter(j, ses_level == l)
      end <- function(k) { r <- filter(a, news_level == k); list(p = r$p, n = r$n) }
      list(level = l,
           intl = cc$share[str_detect(cc$item, "international")], war = cc$share[str_detect(cc$item, "war")], n = cc$n[1],
           lo = end("Not closely"), hi = end("Very / extremely closely"))
    })
  }
  ip <- filter(ses_int, survey == sv_label)
  list(educ = grp("Education"), inc = grp("Individual income"), p_educ = ip$p_educ, p_inc = ip$p_inc)
}
tactic$ses <- ses_block("Exp 2: Tactic × Severity")
intent$ses <- ses_block("Exp 1: Intent")
label$ses  <- ses_block("Exp 4: Organization × Label")
target$ses <- ses_block("Exp 3: Target group × Activity")

tactic$xtab <- xtab_block("Exp 2: Tactic × Severity", weighted.mean(t_means$mean_genocide, t_means$n))
intent$xtab <- xtab_block("Exp 1: Intent", weighted.mean(i_means$genocide_binary_mean, i_means$n))
label$xtab  <- xtab_block("Exp 4: Organization × Label", weighted.mean(l_means$genocide_binary_mean, l_means$n))
target$xtab <- xtab_block("Exp 3: Target group × Activity", weighted.mean(g_means$genocide_binary_mean, g_means$n))

# --- Pooled tab: cross-survey comparisons (cross_survey.R, event_topics.R) ----
CS <- file.path(FIG, "cross_survey"); ET <- file.path(FIG, "event_topics")
rcs <- function(f, dir = CS) read_csv(file.path(dir, f), show_col_types = FALSE)
SVK <- c("Exp 1: Intent" = "intent", "Exp 2: Tactic" = "tactic", "Exp 3: Target group" = "target", "Exp 4: Labeling" = "label")
wd <- rcs("1_vignette_wording_controls.csv")
all_tab <- list(
  ctl = ctl_all %>% transmute(sv = survey, n, rate = genocide_rate, fit = fit_mean,
                              long = as.integer(survey %in% c("intent", "target"))),
  wording = wd %>% transmute(outcome, short = short_mean, long = long_mean, d = diff_raw, p = p_raw, d_adj = diff_adj, p_adj,
                             d_w = diff_wtd, p_w = p_wtd, d_nov = diff_nov_only, p_nov = p_nov_only, d_time = june_vs_nov_short, p_time = p_june_vs_nov_short),
  eff = rcs("2_all_treatment_effects.csv") %>% transmute(sv = SVK[survey], dv = outcome, arm, e = est, lo, hi, p, q = q_all, ctl = control_mean, rel),
  indiv = rcs("3a_classification_action_individual.csv") %>% transmute(sv = SVK[survey], dv = outcome, m0 = mean_if_not, m1 = mean_if_genocide,
                                                                       e = assoc, p, e_adj = assoc_adj, p_adj),
  link = as.list(rcs("3b_arm_level_link.csv")),
  mods = rcs("4a_moderators_level.csv") %>% transmute(sv = ifelse(survey %in% names(SVK), SVK[survey], "pooled"), mod = moderator, dv = outcome,
                                                      e = est, se, p, p_het = p_differs_across_surveys, same = same_sign_all4),
  mod_inter = rcs("4b_moderators_treatment_interaction.csv") %>% transmute(mod = moderator, sv = SVK[survey], p = p_joint, q),
  defs = rcs("5a_definition_criteria_by_survey.csv") %>% transmute(sv = SVK[sv_lbl], n, intent = def_intent, group = def_group, destroy = def_destroy,
                                                                   scale = def_scale, killing = def_killing, state = def_state, innocents = def_innocents, nonlethal = def_nonlethal),
  def_eff = rcs("5b_definition_criteria_treatment_effects.csv") %>% transmute(sv = SVK[survey], crit = criterion, arm, ctl = control_rate, e = est, p, q),
  att = rcs("6a_term_attitudes_agree_share_by_survey.csv") %>% transmute(sv = SVK[sv_lbl], commit = att_commit, obligation = att_obligation,
                                                                         symbolic = att_symbolic, avoid = att_avoid, reserve = att_reserve),
  att_eff = rcs("6b_term_attitudes_treatment_effects.csv") %>% transmute(sv = SVK[survey], item, arm, ctl = control_mean, e = est, p, q, p_joint),
  comp = rcs("7a_sample_composition.csv") %>% transmute(sv = SVK[sv_lbl], var = variable, v = ifelse(is.nan(val), NA, val), p = p_differs, sd = max_std_diff),
  qual = rcs("7b_data_quality.csv") %>% transmute(sv = SVK[sv_lbl], N, mins = median_minutes, fast = share_under_3min, recall_fail, open = open_def_answered,
                                                  named = named_real_event),
  topics = rcs("dict_topic_shares_overall.csv", ET) %>% transmute(topic, n, share),
  topics_sv = rcs("dict_topic_shares_by_survey.csv", ET) %>% transmute(sv = as.character(survey), topic, share),
  recall = rcs("event_recall_by_survey.csv", ET) %>% transmute(sv = as.character(survey), N, named = named_event, share)
)
all_tab$n_total <- sum(all_tab$qual$N); all_tab$n_events <- sum(all_tab$recall$named)
all_tab$n_arms <- nrow(filter(all_tab$eff, dv == "genocide_binary"))
# Pooled cross tabs (all four surveys), adjusted for survey x arm; per-survey raw shares alongside
xp_rows  <- read_csv(file.path(FIG, "crosstabs", "crosstabs_pooled_levels.csv"), show_col_types = FALSE)
xp_tests <- read_csv(file.path(FIG, "crosstabs", "crosstabs_pooled_tests.csv"), show_col_types = FALSE)
XT_SV <- c("Exp 1: Intent", "Exp 2: Tactic × Severity", "Exp 3: Target group × Activity", "Exp 4: Organization × Label")
xt_sv <- xt %>% mutate(level = case_when(str_ends(level, " non-user") ~ "Does not use", str_ends(level, " user") ~ "Uses", TRUE ~ level))
all_tab$xt <- lapply(seq_len(nrow(xp_tests)), function(i) {
  t <- xp_tests[i, ]; r <- filter(xp_rows, var == t$var)
  c(as.list(t), list(rows = lapply(seq_len(nrow(r)), function(j) {
    s <- filter(xt_sv, var == t$var, level == r$level[j])
    c(as.list(r[j, setdiff(names(r), "var")]),
      list(sv = lapply(XT_SV, function(k) { z <- filter(s, survey == k); if (nrow(z)) list(p = z$p, n = z$n) else NULL })))
  })))
})
all_tab$xt_overall <- with(filter(xp_rows, var == "news"), sum(raw * n) / sum(n))
# per-survey comparability note now reports the vignette-version comparison
comparability$long <- wd$long_mean[1]; comparability$short <- wd$short_mean[1]; comparability$p_long <- wd$p_raw[1]
comparability$d_nov <- wd$diff_nov_only[1]; comparability$p_nov <- wd$p_nov_only[1]
comparability$d_time <- wd$june_vs_nov_short[1]; comparability$p_time <- wd$p_june_vs_nov_short[1]
tactic$cmp <- comparability; intent$cmp <- comparability; label$cmp <- comparability; target$cmp <- comparability

js <- paste0("const DATA = ", toJSON(list(intent = intent, tactic = tactic, target = target, label = label, all = all_tab), auto_unbox = TRUE, digits = NA, na = "null",
                                      dataframe = "rows"), ";")

p <- file.path(ROOT, "dashboard.html")
h <- readLines(p, encoding = "UTF-8")
a <- grep("^// <<DATA", h); b <- grep("^// DATA>>", h)
stopifnot(length(a) == 1, length(b) == 1, b > a)
h2 <- c(h[1:a], js, h[b:length(h)])
con <- file(p, open = "wb"); writeLines(enc2utf8(h2), con, useBytes = TRUE); close(con)
cat("Wrote DATA block (", nchar(js), "chars ) into dashboard.html\n")
