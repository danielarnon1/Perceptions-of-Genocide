# =============================================================================
# Robustness and comparability checks, both surveys.
#   (a) Logit average marginal effects for the binary DV (vs. LPM)
#   (b) Ordered logit for the 1–5 fit scale (vs. OLS)
#   (c) Survey-weighted descriptives (Verasight weights) vs. unweighted
#   (d) Comparability: control-group genocide rates across surveys/fielding dates
#   (e) Respondent overlap between surveys (shared case IDs)
# Outputs: Figures/robustness/.
# =============================================================================

ROOT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions)"
invisible(capture.output(source(file.path(ROOT, "analysis.R"))))
source(file.path(ROOT, "intent_prep.R"))
source(file.path(ROOT, "label_prep.R"))
source(file.path(ROOT, "target_prep.R"))
suppressMessages({ library(estimatr); library(broom); library(MASS, include.only = "polr") })
OUT <- file.path(ROOT, "Figures", "robustness"); dir.create(OUT, showWarnings = FALSE)

SV <- list(
  tactic = list(df = d %>% filter(!is.na(cond)) %>% mutate(arm = droplevels(cond)), extra = NULL),
  intent = list(df = intent_all, extra = "failed_recall"),
  label = list(df = label_d, extra = NULL),
  target = list(df = target_d, extra = "failed_recall")
)

# (a) Logit AMEs: average change in predicted probability when each respondent is
#     moved from control to the arm, holding other covariates at observed values.
logit_ame <- imap_dfr(SV, function(s, sv) {
  f <- glm(as.formula(paste("genocide_binary ~", paste(c("arm", s$extra), collapse = " + "))),
           data = s$df, family = binomial())
  lpm <- lm_robust(as.formula(paste("genocide_binary ~", paste(c("arm", s$extra), collapse = " + "))),
                   data = s$df, se_type = "HC2")
  arms <- levels(s$df$arm)
  map_dfr(arms[-1], function(a) {
    nd0 <- mutate(s$df, arm = factor(arms[1], arms)); nd1 <- mutate(s$df, arm = factor(a, arms))
    ame <- mean(predict(f, nd1, type = "response") - predict(f, nd0, type = "response"))
    tibble(survey = sv, condition = a, logit_ame = ame, lpm = coef(lpm)[[paste0("arm", a)]],
           logit_p = summary(f)$coefficients[paste0("arm", a), 4])
  })
})
write_csv(logit_ame, file.path(OUT, "logit_ame_vs_lpm.csv"))

# (b) Ordered logit for the fit scale: compare sign/significance with OLS
ologit <- imap_dfr(SV, function(s, sv) {
  df <- s$df %>% mutate(fit_ord = factor(genocide_fit, 1:5, ordered = TRUE))
  m <- polr(as.formula(paste("fit_ord ~", paste(c("arm", s$extra), collapse = " + "))), data = df, Hess = TRUE)
  ols <- lm_robust(as.formula(paste("genocide_fit ~", paste(c("arm", s$extra), collapse = " + "))), data = df, se_type = "HC2")
  ct <- coef(summary(m)); rn <- grep("^arm", rownames(ct), value = TRUE)
  tibble(survey = sv, condition = str_remove(rn, "^arm"), ologit_coef = ct[rn, "Value"],
         ologit_p = 2 * pnorm(-abs(ct[rn, "t value"])), ols_coef = coef(ols)[rn], ols_p = ols$p.value[rn])
})
write_csv(ologit, file.path(OUT, "ordered_logit_vs_ols_fit.csv"))

# (c) Weighted vs unweighted descriptives of the main DVs
wdesc <- imap_dfr(SV, function(s, sv) map_dfr(c("genocide_binary", "genocide_fit", "support_action", "support_unsure"), function(v) {
  x <- s$df[[v]]; w <- s$df$weight; ok <- !is.na(x)
  tibble(survey = sv, dv = v, unweighted = mean(x[ok]), weighted = sum(w[ok] * x[ok]) / sum(w[ok]))
}))
write_csv(wdesc, file.path(OUT, "weighted_descriptives.csv"))

# (d) Control-group comparability across surveys (same base vignette, fielded June vs. November 2026)
ctl <- bind_rows(SV$tactic$df %>% filter(arm == levels(arm)[1]) %>% transmute(survey = "Exp 2 (June 2026)", genocide_binary, genocide_fit),
                 SV$intent$df %>% filter(arm == levels(arm)[1]) %>% transmute(survey = "Exp 1 (Nov 2026)", genocide_binary, genocide_fit))
ctl_test <- tibble(
  stat = c("Control genocide rate", "Control fit mean"),
  exp2_june = c(mean(ctl$genocide_binary[ctl$survey == "Exp 2 (June 2026)"]), mean(ctl$genocide_fit[ctl$survey == "Exp 2 (June 2026)"])),
  exp1_nov = c(mean(ctl$genocide_binary[ctl$survey == "Exp 1 (Nov 2026)"]), mean(ctl$genocide_fit[ctl$survey == "Exp 1 (Nov 2026)"])),
  p = c(lm_robust(genocide_binary ~ survey, data = ctl, se_type = "HC2")$p.value[2],
        lm_robust(genocide_fit ~ survey, data = ctl, se_type = "HC2")$p.value[2]))
write_csv(ctl_test, file.path(OUT, "control_comparability.csv"))

# (e) Respondent overlap: do any response IDs recur across the two files?
ids_t <- as.character(d_raw$case_id); ids_i <- as.character(intent_raw$case_id)
overlap <- tibble(n_tactic = length(ids_t), n_intent = length(ids_i), shared_case_ids = length(intersect(ids_t, ids_i)),

                  note = "case_id is a per-response ID, so a panelist taking both surveys would not be detectable here; Verasight panelist IDs are needed.")
write_csv(overlap, file.path(OUT, "respondent_overlap.csv"))

r3 <- function(x) mutate(x, across(where(is.double), ~ round(.x, 3)))
cat("\n== (a) Logit AME vs LPM (binary) ==\n"); print(r3(logit_ame), width = 200)
cat("\n== (b) Ordered logit vs OLS (fit) ==\n"); print(r3(ologit), width = 200)
cat("\n== (c) Weighted vs unweighted ==\n"); print(r3(wdesc))
cat("\n== (d) Control comparability ==\n"); print(r3(ctl_test))
cat("\n== (e) Overlap ==\n"); print(overlap %>% select(-note))

# Control-group rates in all three surveys (Exp 4's control adds "No organization has
# publicly characterized the situation", so it is not the identical base vignette)
ctl_all <- imap_dfr(SV, function(s, sv) s$df %>% filter(arm == levels(arm)[1]) %>%
  summarise(survey = sv, n = n(), genocide_rate = mean(genocide_binary), fit_mean = mean(genocide_fit)))
write_csv(ctl_all, file.path(OUT, "control_rates_all_surveys.csv"))
ids_l <- as.character(label_raw$case_id); ids_g <- as.character(target_raw$case_id)
overlap3 <- tibble(pair = c("Exp 2 vs Exp 1", "Exp 4 vs Exp 1", "Exp 4 vs Exp 2", "Exp 3 vs Exp 1", "Exp 3 vs Exp 2", "Exp 3 vs Exp 4"),
                   shared_case_ids = c(length(intersect(ids_t, ids_i)), length(intersect(ids_l, ids_i)), length(intersect(ids_l, ids_t)),
                                       length(intersect(ids_g, ids_i)), length(intersect(ids_g, ids_t)), length(intersect(ids_g, ids_l))))
write_csv(overlap3, file.path(OUT, "respondent_overlap_all.csv"))
cat("\n== Control rates, all surveys ==\n"); print(r3(ctl_all)); print(overlap3)

# Pairwise control comparisons vs Exp 2 (June) for the November surveys
ctl_pairs <- map_dfr(c("intent", "target", "label"), function(sv) {
  a <- SV$tactic$df %>% filter(arm == levels(arm)[1]) %>% transmute(s = "tactic", genocide_binary)
  b <- SV[[sv]]$df %>% filter(arm == levels(arm)[1]) %>% transmute(s = sv, genocide_binary)
  f <- lm_robust(genocide_binary ~ s, data = bind_rows(a, b) %>% mutate(s = factor(s, c("tactic", sv))), se_type = "HC2")
  tibble(survey = sv, diff_vs_exp2 = coef(f)[[2]], p = f$p.value[[2]])
})
write_csv(ctl_pairs, file.path(OUT, "control_vs_exp2.csv"))
cat("\n== Control vs Exp 2 control ==\n"); print(r3(ctl_pairs))
