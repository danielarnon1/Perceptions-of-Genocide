# =============================================================================
# Cross-survey comparisons, all four experiments.
#   1. Vignette wording: pooled control groups, long "civilians" vignette (Exp 1, 3)
#      vs short vignette (Exp 2, 4). Fielded wording verified from the .qsf files.
#   2. Every treatment on one scale (pp and relative to own control).
#   3. Classification -> action: individual-level association and arm-level link.
#   4. Common moderators (party, ideology, news attention, Gaza), pooled with survey FE.
#   5. Treatment effects on how people define genocide (dictionary-coded genocide_open).
#   6. Treatment effects on attitudes about the term (action_1..4, term_reserve).
#   7. Sample and data-quality comparability.
# OLS with HC2 SEs throughout; Exp 1 and Exp 3 models adjust for failed_recall.
# Outputs (aggregate only): Figures/cross_survey/.
# =============================================================================

ROOT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions)"
invisible(capture.output(source(file.path(ROOT, "analysis.R"))))
source(file.path(ROOT, "intent_prep.R")); source(file.path(ROOT, "label_prep.R")); source(file.path(ROOT, "target_prep.R"))
suppressMessages({ library(estimatr); library(broom) })
OUT <- file.path(ROOT, "Figures", "cross_survey"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

SV_LBL <- c(intent = "Exp 1: Intent", tactic = "Exp 2: Tactic", target = "Exp 3: Target group", label = "Exp 4: Labeling")
SV_COL <- c("Exp 1: Intent" = "#4a6fa5", "Exp 2: Tactic" = "#c8763a", "Exp 3: Target group" = "#8a6bb0", "Exp 4: Labeling" = "#5a9a6e")
GAZA_RX <- regex(paste("israel", "isreal", "isral", "pal[aei]?s?t[aei]+n", "gaza", "hamas", "\\bidf\\b", "west bank", "netanyahu",
                       "zionis", "oct(ober|\\.)? ?7", "7(th)? (of )?oct", sep = "|"), ignore_case = TRUE)
col_or_na <- function(df, v) if (v %in% names(df)) df[[v]] else rep(NA, nrow(df))
num <- function(x) suppressWarnings(as.numeric(x))

harm <- function(df, sv, arm) {
  tibble(
    survey = sv, arm = droplevels(df[[arm]]),
    genocide_binary = df$genocide_binary, genocide_fit = df$genocide_fit,
    support_action = df$support_action, support_unsure = df$support_unsure,
    act_military = df$act_military, act_none = df$act_none,
    ideology_num = df$ideology_num, party_dem = df$party_dem, party_rep = df$party_rep,
    educ_num = df$educ_num, news_num = df$news_num,
    age_cat = if ("age_cat" %in% names(df)) df$age_cat else df$age_num, female = df$female,
    college = as.numeric(df$educ_num >= 5), income_num = num(col_or_na(df, "income_num")),
    white = num(col_or_na(df, "white")), weight = df$weight,
    failed_recall = if ("failed_recall" %in% names(df)) df$failed_recall else 0L,
    real_world_yes = as.integer(num(df$real_world) == 1),
    gaza = as.integer(num(df$real_world) == 1 & str_detect(coalesce(df$real_world_describe, ""), GAZA_RX)),
    open_txt = df$genocide_open,
    att_commit = num(if (sv == "intent") df$action_2 else df$action_1), att_obligation = num(if (sv == "intent") df$action_3 else df$action_2),
    att_symbolic = num(if (sv == "intent") df$action_4 else df$action_3), att_avoid = num(if (sv == "intent") df$action_5 else df$action_4),
    att_reserve = if (sv == "intent") num(df$action_1) else num(col_or_na(df, "term_reserve")),   # Exp 1: matrix item, shown first
    attn = num(col_or_na(df, "attention")),
    dur_min = as.numeric(difftime(lubridate::as_datetime(df$end_date_utc), lubridate::as_datetime(df$start_date_utc), units = "mins"))
  )
}
H <- bind_rows(harm(d %>% filter(!is.na(cond)), "tactic", "cond") %>% mutate(arm = as.character(arm)),
               harm(intent_all, "intent", "arm") %>% mutate(arm = as.character(arm)),
               harm(target_d, "target", "arm") %>% mutate(arm = as.character(arm)),
               harm(label_d, "label", "arm") %>% mutate(arm = as.character(arm))) %>%
  mutate(survey = factor(survey, names(SV_LBL)), sv_lbl = factor(SV_LBL[as.character(survey)], SV_LBL),
         long_vignette = as.integer(survey %in% c("intent", "target")))
CTRL_LVL <- c(tactic = levels(d$cond)[1], intent = levels(intent_all$arm)[1], target = levels(target_d$arm)[1], label = levels(label_d$arm)[1])
ARM_LVLS <- list(tactic = levels(d$cond), intent = levels(intent_all$arm), target = levels(target_d$arm), label = levels(label_d$arm))
H <- H %>% mutate(control = as.integer(arm == CTRL_LVL[as.character(survey)]))
COV <- c("ideology_num", "party_dem", "party_rep", "educ_num", "news_num", "age_cat", "female")
EXTRA <- c(tactic = "", intent = "failed_recall", target = "failed_recall", label = "")
sub_sv <- function(sv) H %>% filter(survey == sv) %>% mutate(arm = factor(arm, ARM_LVLS[[sv]]))
r3 <- function(x) mutate(x, across(where(is.double), ~ round(.x, 3)))
rhs <- function(...) paste(c(...)[nzchar(c(...))], collapse = " + ")

# ---- 1. Vignette wording (control groups) -------------------------------------
C <- H %>% filter(control == 1)
W_OUT <- c(genocide_binary = "Classified as genocide", genocide_fit = "Fit with genocide (1-5)", support_action = "Obligation to act: Yes",
           support_unsure = "Obligation to act: Not sure", att_obligation = "Agree: moral obligation to intervene (1-5)",
           att_reserve = "Agree: reserve the term for worst cases (1-5)")
wording <- map_dfr(names(W_OUT), function(y) {
  f0 <- lm_robust(as.formula(paste(y, "~ long_vignette + failed_recall")), data = C, se_type = "HC2")
  f1 <- lm_robust(as.formula(paste(y, "~", rhs("long_vignette", "failed_recall", COV))), data = C, se_type = "HC2")
  fw <- lm_robust(as.formula(paste(y, "~ long_vignette + failed_recall")), data = C, weights = weight, se_type = "HC2")
  nov <- lm_robust(as.formula(paste(y, "~ long_vignette + failed_recall")), data = filter(C, survey != "tactic"), se_type = "HC2")
  tim <- lm_robust(as.formula(paste(y, "~ I(survey == 'label')")), data = filter(C, survey %in% c("tactic", "label")), se_type = "HC2")
  g <- function(f, t = "long_vignette") c(est = unname(coef(f)[t]), p = unname(f$p.value[t]))
  tibble(outcome = W_OUT[[y]], short_mean = mean(C[[y]][C$long_vignette == 0], na.rm = TRUE), long_mean = mean(C[[y]][C$long_vignette == 1], na.rm = TRUE),
         diff_raw = g(f0)[1], p_raw = g(f0)[2], diff_adj = g(f1)[1], p_adj = g(f1)[2], diff_wtd = g(fw)[1], p_wtd = g(fw)[2],
         diff_nov_only = g(nov)[1], p_nov_only = g(nov)[2],
         june_vs_nov_short = coef(tim)[[2]], p_june_vs_nov_short = tim$p.value[[2]])
})
write_csv(wording, file.path(OUT, "1_vignette_wording_controls.csv"))
ctl_means <- C %>% group_by(sv_lbl, long_vignette) %>% summarise(n = n(), across(c(genocide_binary, support_action), list(m = mean, se = ~ sd(.x) / sqrt(n()))), .groups = "drop")
p1 <- ggplot(ctl_means, aes(sv_lbl, genocide_binary_m, fill = factor(long_vignette, 0:1, c("Short vignette (no \"civilians\", no closing paragraph, 2026 dateline)", "Long vignette (\"civilians\", closing paragraph, 1998 dateline)")))) +
  geom_col(width = .65) + geom_errorbar(aes(ymin = genocide_binary_m - 1.96 * genocide_binary_se, ymax = genocide_binary_m + 1.96 * genocide_binary_se), width = .15) +
  geom_text(aes(label = sprintf("%.0f%%\nn=%d", 100 * genocide_binary_m, n), y = genocide_binary_m + 1.96 * genocide_binary_se + .02), vjust = 0, size = 3.3) +
  scale_fill_manual(values = c("#b9c4cf", "#4a6fa5"), name = NULL) + scale_y_continuous(labels = scales::percent, limits = c(0, .55)) +
  labs(x = NULL, y = "Control group: classified as genocide", title = "Control-group classification tracks the vignette wording, not the fielding date",
       subtitle = "Exp 2 fielded June 2026; Exps 1, 3, 4 November 2026. Exp 4's control also adds \"No organization has publicly characterized the situation.\"") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", legend.direction = "vertical", plot.title.position = "plot", panel.grid.major.x = element_blank())
ggsave(file.path(OUT, "fig1_vignette_wording_controls.png"), p1, width = 9, height = 6, dpi = 200, bg = "white")

# ---- 2. All treatments on one scale -------------------------------------------
all_eff <- map_dfr(names(SV_LBL), function(sv) {
  df <- sub_sv(sv)
  map_dfr(c("genocide_binary", "support_action"), function(y) {
    f <- lm_robust(as.formula(paste(y, "~", rhs("arm", EXTRA[[sv]]))), data = df, se_type = "HC2")
    cm <- mean(df[[y]][df$control == 1], na.rm = TRUE)
    tidy(f) %>% filter(str_starts(term, "arm")) %>%
      transmute(survey = SV_LBL[[sv]], outcome = y, arm = str_remove(term, "^arm"), est = estimate, lo = conf.low, hi = conf.high, p = p.value,
                control_mean = cm, rel = est / cm)
  })
}) %>% group_by(outcome) %>% mutate(q_all = p.adjust(p, "BH")) %>% ungroup()
write_csv(all_eff, file.path(OUT, "2_all_treatment_effects.csv"))
pe <- all_eff %>% filter(outcome == "genocide_binary") %>% arrange(est) %>%
  mutate(lab = paste0(arm, "  [", str_remove(survey, ":.*"), "]"), lab = factor(lab, lab), survey = factor(survey, SV_LBL))
p2 <- ggplot(pe, aes(est, lab, colour = survey)) + geom_vline(xintercept = 0, colour = "grey50") +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0) + geom_point(size = 2.4) +
  geom_text(aes(x = hi + .01, label = sprintf("%+.0f pts (%+.0f%% of control)", 100 * est, 100 * rel)), hjust = 0, size = 2.9, show.legend = FALSE) +
  scale_colour_manual(values = SV_COL, name = NULL) + scale_x_continuous(labels = ~ sprintf("%+.0f", 100 * .x), expand = expansion(c(.05, .45))) +
  labs(x = "Effect on classifying as genocide (percentage points vs. own control, 95% CI)", y = NULL,
       title = "Every treatment, one scale", subtitle = "Each experiment's arms vs. its own control. Relative effect = pts / control-group rate.") +
  theme_minimal(base_size = 10.5) + theme(legend.position = "top", plot.title.position = "plot", panel.grid.major.y = element_blank())
ggsave(file.path(OUT, "fig2_all_treatments_one_scale.png"), p2, width = 10.5, height = 7.5, dpi = 200, bg = "white")

# ---- 3. Classification -> action ---------------------------------------------
indiv <- map_dfr(names(SV_LBL), function(sv) {
  df <- sub_sv(sv)
  map_dfr(c("support_action", "act_military", "act_none", "att_obligation"), function(y) {
    f0 <- lm_robust(as.formula(paste(y, "~", rhs("genocide_binary", "arm", EXTRA[[sv]]))), data = df, se_type = "HC2")
    f1 <- lm_robust(as.formula(paste(y, "~", rhs("genocide_binary", "arm", EXTRA[[sv]], COV))), data = df, se_type = "HC2")
    tibble(survey = SV_LBL[[sv]], outcome = y, mean_if_not = mean(df[[y]][df$genocide_binary == 0], na.rm = TRUE),
           mean_if_genocide = mean(df[[y]][df$genocide_binary == 1], na.rm = TRUE),
           assoc = coef(f0)[["genocide_binary"]], p = f0$p.value[["genocide_binary"]],
           assoc_adj = coef(f1)[["genocide_binary"]], p_adj = f1$p.value[["genocide_binary"]])
  })
})
write_csv(indiv, file.path(OUT, "3a_classification_action_individual.csv"))
arm_link <- all_eff %>% select(survey, arm, outcome, est) %>% pivot_wider(names_from = outcome, values_from = est)
arm_fit <- lm(support_action ~ genocide_binary, data = arm_link); arm_cor <- cor.test(arm_link$genocide_binary, arm_link$support_action)
arm_fit_fe <- lm(support_action ~ genocide_binary + survey, data = arm_link)
link_summary <- tibble(n_arms = nrow(arm_link), slope = coef(arm_fit)[[2]], slope_p = summary(arm_fit)$coefficients[2, 4],
                       cor = arm_cor$estimate[[1]], cor_p = arm_cor$p.value, slope_within_survey = coef(arm_fit_fe)[["genocide_binary"]],
                       slope_within_p = summary(arm_fit_fe)$coefficients["genocide_binary", 4])
write_csv(arm_link, file.path(OUT, "3b_arm_level_effects.csv")); write_csv(link_summary, file.path(OUT, "3b_arm_level_link.csv"))
p3 <- ggplot(arm_link %>% mutate(survey = factor(survey, SV_LBL)), aes(genocide_binary, support_action, colour = survey)) +
  geom_hline(yintercept = 0, colour = "grey70") + geom_vline(xintercept = 0, colour = "grey70") +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, colour = "grey40", fill = "grey85", formula = y ~ x) + geom_point(size = 3) +
  ggrepel::geom_text_repel(aes(label = arm), size = 2.7, show.legend = FALSE, max.overlaps = 30) +
  scale_colour_manual(values = SV_COL, name = NULL) +
  scale_x_continuous(labels = ~ sprintf("%+.0f", 100 * .x)) + scale_y_continuous(labels = ~ sprintf("%+.0f", 100 * .x)) +
  labs(x = "Effect on classifying as genocide (pts)", y = "Effect on obligation to act: Yes (pts)",
       title = "Do treatments that raise classification also raise obligation?",
       subtitle = sprintf("Each point is one treatment arm vs. its own control (n = %d). Slope = %.2f (p = %.2f); within-survey slope = %.2f (p = %.2f).",
                          nrow(arm_link), link_summary$slope, link_summary$slope_p, link_summary$slope_within_survey, link_summary$slope_within_p)) +
  theme_minimal(base_size = 10.5) + theme(legend.position = "top", plot.title.position = "plot")
ggsave(file.path(OUT, "fig3_classification_vs_obligation_arms.png"), p3, width = 9.5, height = 7, dpi = 200, bg = "white")

# ---- 4. Common moderators ------------------------------------------------------
H <- H %>% mutate(partyc = factor(case_when(party_dem == 1 ~ "Democrat", party_rep == 1 ~ "Republican", TRUE ~ "Independent/other"),
                                  c("Democrat", "Independent/other", "Republican")),
                  arm_id = paste(survey, arm))
MODS <- c(rep = "Republican (vs. Democrat)", ideology_num = "Ideology (+1 = more conservative, 1-5)", news_num = "Follows intl. news (+1, 1-5)", gaza = "Thought of Israel/Gaza")
H <- H %>% mutate(rep = case_when(partyc == "Republican" ~ 1, partyc == "Democrat" ~ 0))
mod_level <- map_dfr(names(MODS), function(m) map_dfr(c("genocide_binary", "support_action"), function(y) {
  per <- map_dfr(names(SV_LBL), function(sv) {
    df <- H %>% filter(survey == sv)
    f <- lm_robust(as.formula(paste(y, "~", rhs(m, "arm", EXTRA[[sv]]))), data = df, se_type = "HC2")
    tibble(survey = SV_LBL[[sv]], est = coef(f)[[m]], se = f$std.error[[m]], p = f$p.value[[m]])
  })
  pf <- lm_robust(as.formula(paste(y, "~", m, "+ arm_id + failed_recall")), data = H, se_type = "HC2")
  w <- 1 / per$se^2; Qs <- sum(w * (per$est - sum(w * per$est) / sum(w))^2); wp <- pchisq(Qs, nrow(per) - 1, lower.tail = FALSE)   # Cochran Q
  bind_rows(per, tibble(survey = "Pooled (survey-arm FE)", est = coef(pf)[[m]], se = pf$std.error[[m]], p = pf$p.value[[m]])) %>%
    mutate(moderator = MODS[[m]], outcome = y, p_differs_across_surveys = wp, same_sign_all4 = n_distinct(sign(per$est)) == 1)
}))
write_csv(mod_level, file.path(OUT, "4a_moderators_level.csv"))
# Do the moderators condition treatment effects? Joint arm x moderator test per survey
mod_inter <- map_dfr(names(MODS), function(m) map_dfr(names(SV_LBL), function(sv) {
  df <- H %>% filter(survey == sv) %>% mutate(arm = factor(arm, ARM_LVLS[[sv]]))
  f <- lm_robust(as.formula(paste("genocide_binary ~", rhs(paste0("arm *", m), EXTRA[[sv]]))), data = df, se_type = "HC2")
  k <- grep(paste0(":", m, "$"), names(coef(f)), value = TRUE); k <- k[!is.na(coef(f)[k])]
  b <- coef(f)[k]; V <- vcov(f)[k, k]
  tibble(moderator = MODS[[m]], survey = SV_LBL[[sv]], df = length(k), p_joint = pchisq(drop(t(b) %*% solve(V) %*% b), length(k), lower.tail = FALSE))
})) %>% mutate(q = p.adjust(p_joint, "BH"))
write_csv(mod_inter, file.path(OUT, "4b_moderators_treatment_interaction.csv"))
p4 <- mod_level %>% filter(outcome == "genocide_binary") %>% mutate(survey = factor(survey, c(SV_LBL, "Pooled (survey-arm FE)")), moderator = str_wrap(moderator, 22)) %>%
  ggplot(aes(est, fct_rev(survey), colour = survey)) + geom_vline(xintercept = 0, colour = "grey60") +
  geom_errorbarh(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), height = 0) + geom_point(size = 2.4) +
  facet_wrap(~ moderator, nrow = 1, scales = "free_x") + scale_colour_manual(values = c(SV_COL, "Pooled (survey-arm FE)" = "black"), guide = "none") +
  scale_x_continuous(labels = ~ sprintf("%+.0f", 100 * .x)) +
  labs(x = "Difference in classifying as genocide (pts), holding arm fixed", y = NULL, title = "Who classifies the scenario as genocide? Same pattern in every survey?") +
  theme_minimal(base_size = 10.5) + theme(plot.title.position = "plot", panel.grid.major.y = element_blank())
ggsave(file.path(OUT, "fig4_common_moderators.png"), p4, width = 11, height = 4.2, dpi = 200, bg = "white")

# ---- 5. Definitions (genocide_open) ------------------------------------------
CRIT <- c(
  intent      = "intent|deliberat|purpose|on purpose|goal|aim(ed|s|ing)? |plan(ned|ning)?|systematic|intention|premeditat|motive|willful",
  group       = "group|ethnic|race|racial|religio|nationalit|minorit|tribe|tribal|culture|cultural|identity|specific (people|population|type)|particular (people|population|type|kind)|belief|heritage|color",
  destroy     = "destroy|destruction|eliminat|wipe|extermin|eradicat|annihil|erase|get rid|extinct|whole (group|population|race|people)|entire (group|population|race|people)",
  scale       = "mass|large|scale|thousands|millions|number|many people|massive|amount|widespread",
  killing     = "kill|murder|death|slaughter|dead|lives",
  state       = "government|state|leader|regime|authorit|power",
  innocents   = "civilian|innocent|defenseless|non-?combatant",
  nonlethal   = "rape|sexual|starv|food|water|displac|forced|children|birth|deport|camp|torture"
)
CRIT_LBL <- c(intent = "Intent / deliberate", group = "Targeting a group / identity", destroy = "Destroying / eliminating the group",
              scale = "Scale / mass", killing = "Killing", state = "State / government perpetrator", innocents = "Civilians / innocents",
              nonlethal = "Non-lethal acts (rape, starvation, displacement)")
H <- H %>% mutate(open_l = str_to_lower(coalesce(open_txt, "")), open_answered = as.integer(str_length(str_squish(open_l)) > 2))
for (k in names(CRIT)) H[[paste0("def_", k)]] <- if_else(H$open_answered == 1, as.integer(str_detect(H$open_l, regex(CRIT[[k]]))), NA_integer_)
def_levels <- H %>% filter(open_answered == 1) %>% group_by(sv_lbl) %>% summarise(n = n(), across(starts_with("def_"), mean), .groups = "drop")
write_csv(def_levels, file.path(OUT, "5a_definition_criteria_by_survey.csv"))
def_eff <- map_dfr(names(SV_LBL), function(sv) map_dfr(names(CRIT), function(k) {
  df <- H %>% filter(survey == sv, open_answered == 1) %>% mutate(arm = factor(arm, ARM_LVLS[[sv]]))
  cr <- mean(df[[paste0("def_", k)]][df$control == 1])
  f <- lm_robust(as.formula(paste0("def_", k, " ~ ", rhs("arm", EXTRA[[sv]]))), data = df, se_type = "HC2")
  tidy(f) %>% filter(str_starts(term, "arm")) %>% transmute(survey = SV_LBL[[sv]], criterion = CRIT_LBL[[k]], arm = str_remove(term, "^arm"),
                                                           control_rate = cr, est = estimate, p = p.value)
})) %>% group_by(survey) %>% mutate(q = p.adjust(p, "BH")) %>% ungroup()
write_csv(def_eff, file.path(OUT, "5b_definition_criteria_treatment_effects.csv"))
p5 <- def_eff %>% mutate(lab = ifelse(q < .05, sprintf("%+.0f*", 100 * est), sprintf("%+.0f", 100 * est)), survey = factor(survey, SV_LBL)) %>%
  ggplot(aes(str_wrap(criterion, 20), str_wrap(arm, 30), fill = est)) + geom_tile(colour = "white") + geom_text(aes(label = lab), size = 2.8) +
  facet_grid(survey ~ ., scales = "free_y", space = "free_y") +
  scale_fill_gradient2(low = "#b2543a", mid = "white", high = "#3b6fa5", labels = ~ sprintf("%+.0f", 100 * .x), name = "pts") +
  labs(x = NULL, y = NULL, title = "Do treatments change how people define genocide?",
       subtitle = "Change (pts vs. own control) in the share of open-ended definitions citing each criterion. * = BH q < .05 within survey.") +
  theme_minimal(base_size = 9.5) + theme(plot.title.position = "plot", strip.text.y = element_text(angle = 0, hjust = 0), panel.grid = element_blank())
ggsave(file.path(OUT, "fig5_definitions_by_treatment.png"), p5, width = 11, height = 9.5, dpi = 200, bg = "white")

# ---- 6. Attitudes about the term ----------------------------------------------
ATT <- c(att_commit = "Calling it genocide should commit countries to stronger action", att_obligation = "Countries have a moral obligation to intervene",
         att_symbolic = "The term is often used symbolically", att_avoid = "Governments should avoid the term unless prepared to act",
         att_reserve = "Reserve the term for the very worst cases")
att_lvl <- H %>% group_by(sv_lbl) %>% summarise(across(names(ATT), ~ mean(.x >= 4, na.rm = TRUE)), .groups = "drop")
write_csv(att_lvl, file.path(OUT, "6a_term_attitudes_agree_share_by_survey.csv"))
att_eff <- map_dfr(names(SV_LBL), function(sv) map_dfr(names(ATT), function(a) {
  df <- H %>% filter(survey == sv) %>% mutate(arm = factor(arm, ARM_LVLS[[sv]]))
  if (all(is.na(df[[a]]))) return(NULL)
  cm <- mean(df[[a]][df$control == 1], na.rm = TRUE)
  f <- lm_robust(as.formula(paste(a, "~", rhs("arm", EXTRA[[sv]]))), data = df, se_type = "HC2")
  jt <- { k <- grep("^arm", names(coef(f)), value = TRUE); b <- coef(f)[k]; pchisq(drop(t(b) %*% solve(vcov(f)[k, k]) %*% b), length(k), lower.tail = FALSE) }
  tidy(f) %>% filter(str_starts(term, "arm")) %>% transmute(survey = SV_LBL[[sv]], item = ATT[[a]], arm = str_remove(term, "^arm"),
                                                           control_mean = cm, est = estimate, p = p.value, p_joint = jt)
})) %>% group_by(survey) %>% mutate(q = p.adjust(p, "BH")) %>% ungroup()
write_csv(att_eff, file.path(OUT, "6b_term_attitudes_treatment_effects.csv"))
p6 <- att_eff %>% mutate(lab = ifelse(q < .05, sprintf("%+.2f*", est), sprintf("%+.2f", est)), survey = factor(survey, SV_LBL)) %>%
  ggplot(aes(str_wrap(item, 22), str_wrap(arm, 30), fill = est)) + geom_tile(colour = "white") + geom_text(aes(label = lab), size = 2.8) +
  facet_grid(survey ~ ., scales = "free_y", space = "free_y") +
  scale_fill_gradient2(low = "#b2543a", mid = "white", high = "#3b6fa5", name = "Δ (1-5)") +
  labs(x = NULL, y = NULL, title = "Do treatments change attitudes about the word \"genocide\"?",
       subtitle = "Difference in mean agreement (1-5 scale) vs. own control. * = BH q < .05 within survey.") +
  theme_minimal(base_size = 9.5) + theme(plot.title.position = "plot", strip.text.y = element_text(angle = 0, hjust = 0), panel.grid = element_blank())
ggsave(file.path(OUT, "fig6_term_attitudes_by_treatment.png"), p6, width = 10.5, height = 9.5, dpi = 200, bg = "white")

# ---- 7. Sample and data-quality comparability ---------------------------------
COMP <- c(age_cat = "Age (category 1-8)", female = "Female", college = "4-year degree+", income_num = "Income (1-7)", white = "White",
          party_dem = "Democrat", party_rep = "Republican", ideology_num = "Ideology (1-5)", news_num = "Follows intl. news (1-5)")
comp <- map_dfr(names(COMP), function(v) {
  m <- H %>% group_by(sv_lbl) %>% summarise(val = mean(.data[[v]], na.rm = TRUE), wval = weighted.mean(.data[[v]], weight, na.rm = TRUE), .groups = "drop")
  f <- lm_robust(as.formula(paste(v, "~ survey")), data = H, se_type = "HC2")
  k <- grep("^survey", names(coef(f)), value = TRUE); b <- coef(f)[k]
  sdp <- sd(H[[v]], na.rm = TRUE)
  m %>% mutate(variable = COMP[[v]], p_differs = pchisq(drop(t(b) %*% solve(vcov(f)[k, k]) %*% b), length(k), lower.tail = FALSE),
               max_std_diff = (max(val, na.rm = TRUE) - min(val, na.rm = TRUE)) / sdp)
})
qual <- H %>% group_by(sv_lbl) %>% summarise(N = n(), median_minutes = median(dur_min, na.rm = TRUE), share_under_3min = mean(dur_min < 3, na.rm = TRUE),
                                             recall_fail = ifelse(all(failed_recall == 0), NA, mean(failed_recall)),
                                             color_check_pass = ifelse(all(is.na(attn)), NA, mean(attn == 1, na.rm = TRUE)),
                                             open_def_answered = mean(open_answered), named_real_event = mean(real_world_yes, na.rm = TRUE),
                                             fit_missing = mean(is.na(genocide_fit)), .groups = "drop")
write_csv(comp, file.path(OUT, "7a_sample_composition.csv")); write_csv(qual, file.path(OUT, "7b_data_quality.csv"))
# Does composition explain the control-rate gap? Reweight short-vignette controls to long-vignette covariates via the adjusted model above (diff_adj).

# ---- Print -------------------------------------------------------------------
cat("\n== 1. Vignette wording (controls) ==\n"); print(r3(wording), width = 250)
cat("\n== 2. All treatments, classification (sorted) ==\n"); print(r3(all_eff %>% filter(outcome == "genocide_binary") %>% arrange(desc(est)) %>% select(survey, arm, est, rel, p, q_all)), n = 30, width = 200)
cat("\n   obligation effects:\n"); print(r3(all_eff %>% filter(outcome == "support_action", q_all < .1) %>% select(survey, arm, est, p, q_all)), width = 200)
cat("\n== 3a. Classification -> action (individual) ==\n"); print(r3(indiv), n = 20, width = 200)
cat("\n== 3b. Arm-level link ==\n"); print(r3(link_summary), width = 200)
cat("\n== 4a. Moderators (classification) ==\n"); print(r3(mod_level %>% filter(outcome == "genocide_binary") %>% select(moderator, survey, est, p, p_differs_across_surveys, same_sign_all4)), n = 30, width = 200)
cat("\n   (obligation)\n"); print(r3(mod_level %>% filter(outcome == "support_action", survey == "Pooled (survey-arm FE)") %>% select(moderator, est, p, p_differs_across_surveys, same_sign_all4)), width = 200)
cat("\n== 4b. Arm x moderator joint tests ==\n"); print(r3(mod_inter), n = 20)
cat("\n== 5a. Definition criteria by survey ==\n"); print(r3(def_levels), width = 250)
cat("\n== 5b. Definition effects q < .10 ==\n"); print(r3(def_eff %>% filter(q < .1)), n = 40, width = 200)
cat("\n   Hypothesised: intent in Exp 1; group in Exp 3; non-lethal in Exp 2\n")
print(r3(def_eff %>% filter((str_detect(survey, "Exp 1") & str_detect(criterion, "Intent")) | (str_detect(survey, "Exp 3") & str_detect(criterion, "group")) |
                              (str_detect(survey, "Exp 2") & str_detect(criterion, "Non-lethal")))), n = 20, width = 200)
cat("\n== 6a. Term attitudes agree share ==\n"); print(r3(att_lvl), width = 250)
cat("\n== 6b. Term attitude effects q < .10 ==\n"); print(r3(att_eff %>% filter(q < .1)), n = 40, width = 200)
cat("\n   joint p by survey x item:\n"); print(r3(att_eff %>% distinct(survey, item, p_joint)), n = 30, width = 200)
cat("\n== 7a. Composition ==\n"); print(r3(comp %>% select(variable, sv_lbl, val, p_differs, max_std_diff) %>% pivot_wider(names_from = sv_lbl, values_from = val)), width = 250)
cat("\n== 7b. Quality ==\n"); print(r3(qual), width = 250)
