# =============================================================================
# Experiment 3 (Target group × Activity): treatment effects on the main DVs.
# Mirrors label_analysis.R / intent_analysis.R: OLS, HC2 SEs, reference = no
# group specified; both specifications adjust for vignette-recall failure (as in
# Exp 1); BH q-values within outcome families; 2 × 2 factorial (group × activity)
# on the four treated arms (PAP H2 group targeting, H3 civilian/non-violent
# targeting, H7 interaction); precision. Outputs: Figures/target/.
# =============================================================================

source(r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\target_prep.R)")
suppressMessages({ library(estimatr); library(broom); library(scales) })

d <- target_d
DVS <- tribble(
  ~dv,                ~label,
  "genocide_binary",  "Genocide classification (binary)",
  "genocide_fit",     "Genocide fit (1–5 scale)",
  "support_action",   "Obligation to respond (Yes vs. No / Not sure)",
  "support_unsure",   "Obligation to respond: Not sure",
  "act_diplomatic",   "Respond: Diplomatic pressure",
  "act_economic",     "Respond: Economic sanctions",
  "act_humanitarian", "Respond: Humanitarian assistance",
  "act_legal",        "Respond: Legal accountability",
  "act_military",     "Respond: Military intervention",
  "act_none",         "Respond: None of the above"
)
MODELS <- c("No controls" = "failed_recall", "With controls" = paste(c("failed_recall", TARGET_CONTROLS), collapse = " + "))

tidy_arm <- function(fit) tidy(fit) %>% filter(str_starts(term, "arm")) %>%
  mutate(condition = str_remove(term, "^arm")) %>% select(condition, estimate, std.error, statistic, p.value, conf.low, conf.high)

run_dv <- function(dv, label) imap_dfr(MODELS, function(rhs, model) {
  fit <- lm_robust(as.formula(paste(dv, "~ arm +", rhs)), data = d, se_type = "HC2")
  tidy_arm(fit) %>% mutate(dv = label, model = model, n = nobs(fit), .before = 1)
})

# 1. Effects vs. control, with BH q-values within outcome families
effects <- pmap_dfr(DVS, run_dv) %>%
  mutate(family = if_else(str_starts(dv, "Respond:"), "response types", "main outcomes")) %>%
  group_by(model, family) %>% mutate(q_bh = p.adjust(p.value, "BH")) %>% ungroup()
write_csv(effects, file.path(TARGET_OUT, "target_treatment_effects.csv"))
cat("\n== Treatment effects vs. control (no controls; recall-adjusted) ==\n")
effects %>% filter(model == "No controls", !str_starts(dv, "Respond:")) %>%
  transmute(dv, condition = TARM_SHORT[match(condition, TARM_LABELS)],
            est = sprintf("%+.3f [%+.3f, %+.3f] p=%.3f", estimate, conf.low, conf.high, p.value)) %>%
  pivot_wider(names_from = dv, values_from = est) %>% as.data.frame() %>% print(right = FALSE)
cat("\nResponse-type effects with p < .05:\n")
print(effects %>% filter(model == "No controls", family == "response types", p.value < .05) %>%
        transmute(dv, condition = TARM_SHORT[match(condition, TARM_LABELS)], estimate = round(estimate, 3),
                  p = round(p.value, 4), q = round(q_bh, 3)) %>% as_tibble())

# 2. Factorial: target group × activity on the four treated arms
fac <- d %>% filter(!is.na(group))
wald_p <- function(fit, pattern) { k <- grep(pattern, names(coef(fit))); b <- coef(fit)[k]; V <- vcov(fit)[k, k, drop = FALSE]
  pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE) }
factorial <- map_dfr(c("genocide_binary", "genocide_fit", "support_action"), function(dv) {
  lbl <- DVS$label[DVS$dv == dv]
  main <- lm_robust(as.formula(paste(dv, "~ group + violent + failed_recall")), data = fac, se_type = "HC2")
  inter <- lm_robust(as.formula(paste(dv, "~ group * violent + failed_recall")), data = fac, se_type = "HC2")
  within_act <- map_dfr(levels(fac$group), function(g) {
    f <- lm_robust(as.formula(paste(dv, "~ violent + failed_recall")), data = filter(fac, group == g), se_type = "HC2")
    tibble(term = paste("Violent vs. non-violent:", g), estimate = coef(f)[["violent"]],
           conf.low = f$conf.low[["violent"]], conf.high = f$conf.high[["violent"]], p.value = f$p.value[["violent"]])
  })
  within_grp <- map_dfr(c(1L, 0L), function(v) {
    f <- lm_robust(as.formula(paste(dv, "~ group + failed_recall")), data = filter(fac, violent == v), se_type = "HC2")
    tibble(term = paste("Racial minority vs. political opposition:", ifelse(v == 1, "violent", "non-violent")),
           estimate = coef(f)[["groupRacial minority"]], conf.low = f$conf.low[["groupRacial minority"]],
           conf.high = f$conf.high[["groupRacial minority"]], p.value = f$p.value[["groupRacial minority"]])
  })
  bind_rows(
    tibble(term = "Group main effect: racial minority vs. political opposition", estimate = coef(main)[["groupRacial minority"]],
           conf.low = main$conf.low[["groupRacial minority"]], conf.high = main$conf.high[["groupRacial minority"]],
           p.value = main$p.value[["groupRacial minority"]]),
    tibble(term = "Activity main effect: violent vs. non-violent", estimate = coef(main)[["violent"]],
           conf.low = main$conf.low[["violent"]], conf.high = main$conf.high[["violent"]], p.value = main$p.value[["violent"]]),
    tibble(term = "Group × activity interaction", estimate = coef(inter)[["groupRacial minority:violent"]],
           conf.low = inter$conf.low[["groupRacial minority:violent"]], conf.high = inter$conf.high[["groupRacial minority:violent"]],
           p.value = inter$p.value[["groupRacial minority:violent"]]),
    within_grp, within_act) %>% mutate(dv = lbl, .before = 1)
})
write_csv(factorial, file.path(TARGET_OUT, "target_factorial.csv"))
cat("\n== Factorial (treated arms) ==\n"); print(factorial %>% mutate(across(where(is.double), ~ round(.x, 3))), n = Inf, width = 220)

# 3. Precision: MDE and equivalence (TOST, ±10 pts) for genocide classification
prec <- {
  fit <- lm_robust(genocide_binary ~ arm + failed_recall, data = d, se_type = "HC2"); k <- grep("^arm", names(coef(fit)))
  map_dfr(k, function(j) { b <- coef(fit)[[j]]; se <- fit$std.error[[j]]
    tibble(dv = "genocide_binary", condition = str_remove(names(coef(fit))[j], "^arm"), estimate = b, se, mde_80 = 2.8 * se,
           ci90_low = b - 1.645 * se, ci90_high = b + 1.645 * se,
           equiv_bound_rejectable = max(abs(b - 1.645 * se), abs(b + 1.645 * se)),
           tost_p_10pts = max(pnorm((b + .10) / se, lower.tail = FALSE), pnorm((b - .10) / se))) })
}
write_csv(prec, file.path(TARGET_OUT, "target_precision.csv"))
cat("\n== Precision ==\n"); print(prec %>% mutate(across(where(is.double), ~ round(.x, 3))), width = 200)

# 4. Robustness: weighted; recall failures excluded (PAP rule); obligation with "Not sure" dropped
rob <- bind_rows(
  tidy_arm(lm_robust(genocide_binary ~ arm + failed_recall, data = d, weights = weight, se_type = "HC2")) %>% mutate(check = "Genocide binary, survey-weighted"),
  tidy_arm(lm_robust(genocide_binary ~ arm, data = filter(d, passed_recall), se_type = "HC2")) %>% mutate(check = "Genocide binary, recall failures excluded (PAP rule)"),
  tidy_arm(lm_robust(support_action ~ arm + failed_recall, data = filter(d, exp1_takeaction != 3), se_type = "HC2")) %>%
    mutate(check = "Obligation, Yes vs No only (Not sure dropped)")) %>% as_tibble()
write_csv(rob, file.path(TARGET_OUT, "target_robustness.csv"))
cat("\n== Robustness ==\n"); print(rob %>% transmute(check, condition = TARM_SHORT[match(condition, TARM_LABELS)], est = round(estimate, 3), p = round(p.value, 3)), n = Inf)
cat("\n'Not sure' by arm: chi-square p =", chisq.test(table(d$arm, d$exp1_takeaction == 3))$p.value, "\n")

# 5. Group means and figures
means <- d %>% group_by(arm, arm_s) %>%
  summarise(n = n(), across(all_of(DVS$dv), list(mean = ~ mean(.x, na.rm = TRUE), se = ~ sd(.x, na.rm = TRUE) / sqrt(sum(!is.na(.x))))),
            .groups = "drop")
write_csv(means, file.path(TARGET_OUT, "target_summary_means.csv"))

INK <- "#1b2433"; MUTED <- "#6a7890"; GRID <- "#e3e8f0"
ARM_COLS <- setNames(c("#7a8a9a", "#c9a27a", "#e3c9a8", "#2e5f9e", "#9bb3d6"), TARM_SHORT)
theme_t <- function(base = 10) theme_minimal(base_size = base) +
  theme(text = element_text(color = INK), plot.title = element_text(face = "bold", size = base + 3),
        plot.subtitle = element_text(color = MUTED, size = base), plot.caption = element_text(color = MUTED, size = base - 2, hjust = 0),
        strip.text = element_text(face = "bold", hjust = 0, size = base), axis.text = element_text(color = MUTED),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(color = GRID),
        panel.spacing = unit(1.2, "lines"), legend.position = "top")
plot_eff <- effects %>% mutate(condition = factor(TARM_SHORT[match(condition, TARM_LABELS)], rev(TARM_SHORT[-1])),
                               dv = factor(dv, DVS$label), sig = factor(p.value < .05, c(TRUE, FALSE), c("p < .05", "p ≥ .05")))
p_eff <- ggplot(plot_eff, aes(estimate, condition, color = model, shape = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = MUTED, linewidth = .35) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = .2, position = position_dodge(width = .55)) +
  geom_point(size = 2.1, fill = "white", position = position_dodge(width = .55)) +
  scale_color_manual(values = c("No controls" = "#2e7ab4", "With controls" = "#c05020"), name = NULL) +
  scale_shape_manual(values = c("p < .05" = 16, "p ≥ .05" = 21), name = NULL, drop = FALSE) +
  facet_wrap(~ dv, scales = "free_x", ncol = 3) +
  labs(title = "Experiment 3: Effect of target group and activity on genocide perceptions",
       subtitle = "OLS estimates with 95% CIs (HC2 robust SEs). Reference = no group specified (control).",
       x = "Estimated effect vs. control", y = NULL,
       caption = sprintf("N = %s. Both specifications adjust for vignette-recall failure; 'With controls' adds ideology, party, education, news attention, age, and gender.", comma(nrow(d)))) +
  theme_t()
ggsave(file.path(TARGET_OUT, "fig_target_effects.png"), p_eff, width = 13, height = 12, dpi = 300, bg = "white")

ml <- means %>% pivot_longer(-c(arm, arm_s, n), names_to = c("dv", ".value"), names_pattern = "(.*)_(mean|se)$") %>%
  left_join(DVS, by = "dv") %>% mutate(label = factor(label, DVS$label), arm_s = factor(arm_s, rev(TARM_SHORT)))
p_means <- ggplot(ml, aes(mean, arm_s, fill = arm_s)) + geom_col(width = .68) +
  geom_errorbarh(aes(xmin = mean - 1.96 * se, xmax = mean + 1.96 * se), height = .2, color = INK, linewidth = .3) +
  geom_text(aes(x = mean + 1.96 * se, label = ifelse(dv == "genocide_fit", sprintf("%.2f", mean), percent(mean, .1))),
            hjust = -0.2, size = 2.7, color = INK) +
  scale_fill_manual(values = ARM_COLS, guide = "none") + scale_x_continuous(expand = expansion(mult = c(0, .3))) +
  facet_wrap(~ label, scales = "free_x", ncol = 3) +
  labs(title = "Experiment 3: Outcome means by condition", subtitle = "Raw group means with 95% CIs.", x = NULL, y = NULL) + theme_t()
ggsave(file.path(TARGET_OUT, "fig_target_means.png"), p_means, width = 13, height = 12, dpi = 300, bg = "white")
cat("\nOutputs written to", TARGET_OUT, "\n")
