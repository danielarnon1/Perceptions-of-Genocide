# =============================================================================
# Experiment 4 (Organization × Labeling): treatment effects on the main DVs.
# Mirrors analysis.R / intent_analysis.R: OLS, HC2 SEs, reference = no
# characterization; BH q-values within outcome families; 3 × 2 factorial
# (source × label) on the six treated arms (PAP H5 credibility, H6 labeling,
# H7 interaction); precision. Outputs: Figures/label/.
# =============================================================================

source(r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\label_prep.R)")
suppressMessages({ library(estimatr); library(broom); library(scales) })

d <- label_d
DVS <- tribble(
  ~dv,                ~label,
  "genocide_binary",  "Genocide classification (binary)",
  "genocide_fit",     "Genocide fit (1–5 scale)",
  "support_action",   "Obligation to respond (Yes vs. No / Not sure)",
  "support_unsure",   "Obligation to respond: Not sure",
  "act_diplomatic",   "Most supported: Diplomatic pressure",
  "act_economic",     "Most supported: Economic sanctions",
  "act_humanitarian", "Most supported: Humanitarian assistance",
  "act_legal",        "Most supported: Legal accountability",
  "act_military",     "Most supported: Military intervention",
  "act_none",         "Most supported: None of the above"
)
MODELS <- c("No controls" = "1", "With controls" = paste(LABEL_CONTROLS, collapse = " + "))

tidy_arm <- function(fit) tidy(fit) %>% filter(str_starts(term, "arm")) %>%
  mutate(condition = str_remove(term, "^arm")) %>% select(condition, estimate, std.error, statistic, p.value, conf.low, conf.high)

run_dv <- function(dv, label) imap_dfr(MODELS, function(rhs, model) {
  fit <- lm_robust(as.formula(paste(dv, "~ arm +", rhs)), data = d, se_type = "HC2")
  tidy_arm(fit) %>% mutate(dv = label, model = model, n = nobs(fit), .before = 1)
})

# 1. Effects vs. control, with BH q-values within outcome families
effects <- pmap_dfr(DVS, run_dv) %>%
  mutate(family = if_else(str_starts(dv, "Most supported"), "response types", "main outcomes")) %>%
  group_by(model, family) %>% mutate(q_bh = p.adjust(p.value, "BH")) %>% ungroup()
write_csv(effects, file.path(LABEL_OUT, "label_treatment_effects.csv"))
cat("\n== Treatment effects vs. control (no controls) ==\n")
effects %>% filter(model == "No controls", !str_starts(dv, "Most supported")) %>%
  transmute(dv, condition = LARM_SHORT[match(condition, LARM_LABELS)],
            est = sprintf("%+.3f [%+.3f, %+.3f] p=%.3f", estimate, conf.low, conf.high, p.value)) %>%
  pivot_wider(names_from = dv, values_from = est) %>% as.data.frame() %>% print(right = FALSE)
cat("\nResponse-type effects with p < .05:\n")
print(effects %>% filter(model == "No controls", family == "response types", p.value < .05) %>%
        transmute(dv, condition = LARM_SHORT[match(condition, LARM_LABELS)], estimate = round(estimate, 3),
                  p = round(p.value, 4), q = round(q_bh, 3)) %>% as_tibble())

# 2. Factorial: source × label on the six treated arms
fac <- d %>% filter(!is.na(source))
wald_p <- function(fit, pattern) { k <- grep(pattern, names(coef(fit))); b <- coef(fit)[k]; V <- vcov(fit)[k, k, drop = FALSE]
  pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE) }
factorial <- map_dfr(c("genocide_binary", "genocide_fit", "support_action"), function(dv) {
  lbl <- DVS$label[DVS$dv == dv]
  main <- lm_robust(as.formula(paste(dv, "~ source + label_gen")), data = fac, se_type = "HC2")
  inter <- lm_robust(as.formula(paste(dv, "~ source * label_gen")), data = fac, se_type = "HC2")
  within <- map_dfr(levels(fac$source), function(s) {
    f <- lm_robust(as.formula(paste(dv, "~ label_gen")), data = filter(fac, source == s), se_type = "HC2")
    tibble(term = paste("“Genocide” vs. “abuses”:", s), estimate = coef(f)[["label_gen"]],
           conf.low = f$conf.low[["label_gen"]], conf.high = f$conf.high[["label_gen"]], p.value = f$p.value[["label_gen"]])
  })
  bind_rows(
    tibble(term = "Label main effect: “genocide” vs. “abuses” (avg. over sources)", estimate = coef(main)[["label_gen"]],
           conf.low = main$conf.low[["label_gen"]], conf.high = main$conf.high[["label_gen"]], p.value = main$p.value[["label_gen"]]),
    tibble(term = "Source main effect (joint test)", estimate = NA, conf.low = NA, conf.high = NA, p.value = wald_p(main, "^source")),
    tibble(term = "Source × label interaction (joint test)", estimate = NA, conf.low = NA, conf.high = NA, p.value = wald_p(inter, ":label_gen")),
    within) %>% mutate(dv = lbl, .before = 1)
})
write_csv(factorial, file.path(LABEL_OUT, "label_factorial.csv"))
cat("\n== Factorial (treated arms) ==\n"); print(factorial %>% mutate(across(where(is.double), ~ round(.x, 3))), n = Inf, width = 220)

# Pooled label contrasts vs control: any "genocide" label / any "abuses" label vs no characterization
pooled <- map_dfr(c("genocide_binary", "genocide_fit", "support_action"), function(dv) {
  x <- d %>% mutate(lab = factor(case_when(is.na(label_gen) ~ "Control", label_gen == 1 ~ "Genocide label", TRUE ~ "Abuses label"),
                                 c("Control", "Abuses label", "Genocide label")))
  f <- lm_robust(as.formula(paste(dv, "~ lab")), data = x, se_type = "HC2")
  tidy(f) %>% filter(term != "(Intercept)") %>% transmute(dv = DVS$label[DVS$dv == dv], term = str_remove(term, "^lab"),
                                                          estimate, conf.low, conf.high, p.value)
})
write_csv(pooled, file.path(LABEL_OUT, "label_pooled_vs_control.csv"))
cat("\n== Any label vs control ==\n"); print(pooled %>% mutate(across(where(is.double), ~ round(.x, 3))))

# 3. Precision: MDE and equivalence (TOST, ±10 pts) for genocide classification
prec <- {
  fit <- lm_robust(genocide_binary ~ arm, data = d, se_type = "HC2"); k <- grep("^arm", names(coef(fit)))
  map_dfr(k, function(j) { b <- coef(fit)[[j]]; se <- fit$std.error[[j]]
    tibble(dv = "genocide_binary", condition = str_remove(names(coef(fit))[j], "^arm"), estimate = b, se, mde_80 = 2.8 * se,
           ci90_low = b - 1.645 * se, ci90_high = b + 1.645 * se,
           equiv_bound_rejectable = max(abs(b - 1.645 * se), abs(b + 1.645 * se)),
           tost_p_10pts = max(pnorm((b + .10) / se, lower.tail = FALSE), pnorm((b - .10) / se))) })
}
write_csv(prec, file.path(LABEL_OUT, "label_precision.csv"))
cat("\n== Precision ==\n"); print(prec %>% mutate(across(where(is.double), ~ round(.x, 3))), width = 200)

# 4. Robustness: weighted, and obligation with "Not sure" dropped
rob <- bind_rows(
  tidy_arm(lm_robust(genocide_binary ~ arm, data = d, weights = weight, se_type = "HC2")) %>% mutate(check = "Genocide binary, survey-weighted"),
  tidy_arm(lm_robust(support_action ~ arm, data = filter(d, exp1_takeaction != 3), se_type = "HC2")) %>%
    mutate(check = "Obligation, Yes vs No only (Not sure dropped)"),
  tidy_arm(lm_robust(genocide_binary ~ arm, data = label_all, se_type = "HC2")) %>% mutate(check = "Genocide binary, attention failures kept")) %>% as_tibble()
write_csv(rob, file.path(LABEL_OUT, "label_robustness.csv"))
cat("\n== Not sure by arm (is dropping it safe?) ==\n")
cat("chi-square p =", chisq.test(table(d$arm, d$exp1_takeaction == 3))$p.value, "\n")

# 5. Group means and figures
means <- d %>% group_by(arm, arm_s) %>%
  summarise(n = n(), across(all_of(DVS$dv), list(mean = ~ mean(.x, na.rm = TRUE), se = ~ sd(.x, na.rm = TRUE) / sqrt(sum(!is.na(.x))))),
            .groups = "drop")
write_csv(means, file.path(LABEL_OUT, "label_summary_means.csv"))

INK <- "#1b2433"; MUTED <- "#6a7890"; GRID <- "#e3e8f0"
ARM_COLS <- setNames(c("#7a8a9a", "#9bb3d6", "#2e5f9e", "#a8d3c2", "#2f8a68", "#e3b28c", "#b0502a"), LARM_SHORT)
theme_l <- function(base = 10) theme_minimal(base_size = base) +
  theme(text = element_text(color = INK), plot.title = element_text(face = "bold", size = base + 3),
        plot.subtitle = element_text(color = MUTED, size = base), plot.caption = element_text(color = MUTED, size = base - 2, hjust = 0),
        strip.text = element_text(face = "bold", hjust = 0, size = base), axis.text = element_text(color = MUTED),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(color = GRID),
        panel.spacing = unit(1.2, "lines"), legend.position = "top")
plot_eff <- effects %>% mutate(condition = factor(LARM_SHORT[match(condition, LARM_LABELS)], rev(LARM_SHORT[-1])),
                               dv = factor(dv, DVS$label), sig = factor(p.value < .05, c(TRUE, FALSE), c("p < .05", "p ≥ .05")))
p_eff <- ggplot(plot_eff, aes(estimate, condition, color = model, shape = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = MUTED, linewidth = .35) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = .2, position = position_dodge(width = .55)) +
  geom_point(size = 2.1, fill = "white", position = position_dodge(width = .55)) +
  scale_color_manual(values = c("No controls" = "#2e7ab4", "With controls" = "#c05020"), name = NULL) +
  scale_shape_manual(values = c("p < .05" = 16, "p ≥ .05" = 21), name = NULL, drop = FALSE) +
  facet_wrap(~ dv, scales = "free_x", ncol = 3) +
  labs(title = "Experiment 4: Effect of organizational labeling on genocide perceptions",
       subtitle = "OLS estimates with 95% CIs (HC2 robust SEs). Reference = no organization has characterized the situation.",
       x = "Estimated effect vs. control", y = NULL,
       caption = sprintf("N = %s. 'With controls' adds ideology, party, education, news attention, age, and gender.", comma(nrow(d)))) +
  theme_l()
ggsave(file.path(LABEL_OUT, "fig_label_effects.png"), p_eff, width = 13, height = 13, dpi = 300, bg = "white")

ml <- means %>% pivot_longer(-c(arm, arm_s, n), names_to = c("dv", ".value"), names_pattern = "(.*)_(mean|se)$") %>%
  left_join(DVS, by = "dv") %>% mutate(label = factor(label, DVS$label), arm_s = factor(arm_s, rev(LARM_SHORT)))
p_means <- ggplot(ml, aes(mean, arm_s, fill = arm_s)) + geom_col(width = .68) +
  geom_errorbarh(aes(xmin = mean - 1.96 * se, xmax = mean + 1.96 * se), height = .2, color = INK, linewidth = .3) +
  geom_text(aes(x = mean + 1.96 * se, label = ifelse(dv == "genocide_fit", sprintf("%.2f", mean), percent(mean, .1))),
            hjust = -0.2, size = 2.7, color = INK) +
  scale_fill_manual(values = ARM_COLS, guide = "none") + scale_x_continuous(expand = expansion(mult = c(0, .3))) +
  facet_wrap(~ label, scales = "free_x", ncol = 3) +
  labs(title = "Experiment 4: Outcome means by condition", subtitle = "Raw group means with 95% CIs.", x = NULL, y = NULL) + theme_l()
ggsave(file.path(LABEL_OUT, "fig_label_means.png"), p_means, width = 13, height = 13, dpi = 300, bg = "white")
cat("\nOutputs written to", LABEL_OUT, "\n")
