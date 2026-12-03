# =============================================================================
# Experiment 3 (Target group × Activity): randomization balance and pooled
# descriptives of the main DVs. Mirrors intent_descriptives.R. Outputs: Figures/label/.
# =============================================================================

source(r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\target_prep.R)")
suppressMessages({ library(estimatr); library(nnet); library(patchwork); library(gridExtra); library(scales) })

INK <- "#1b2433"; MUTED <- "#6a7890"; GRID <- "#e3e8f0"; ACCENT <- "#2e7ab4"; WARN <- "#c05020"
ARM_COLS <- setNames(c("#7a8a9a", "#c9a27a", "#e3c9a8", "#2e5f9e", "#9bb3d6"), TARM_SHORT)
theme_l <- function(base = 11) theme_minimal(base_size = base) +
  theme(text = element_text(color = INK), plot.title = element_text(face = "bold", size = base + 1),
        plot.subtitle = element_text(color = MUTED, size = base - 1), plot.caption = element_text(color = MUTED, size = base - 3, hjust = 0),
        axis.text = element_text(color = MUTED), panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(color = GRID))

# 1. Sample flow and differential exclusion
flow <- target_all %>% group_by(arm_s) %>%
  summarise(n_raw = n(), pct_failed = mean(failed_recall), failed_recall = sum(failed_recall), n_analytic = n(), .groups = "drop")
cat("\n== Sample by arm ==\n"); print(flow)
p_alloc <- chisq.test(flow$n_analytic)$p.value
cat(sprintf("Equal allocation p = %.3f | recall-check failures: %d total (kept; adjusted for in models) | differ by arm p = %.3f
", p_alloc, sum(flow$failed_recall), chisq.test(table(target_all$arm_s, target_all$failed_recall))$p.value))
write_csv(flow, file.path(TARGET_OUT, "target_sample_flow.csv"))

# 2. Covariate balance (analytic sample)
dd <- target_d
smd <- function(x, g, ref = "Control") { r <- x[g == ref]
  sapply(setdiff(levels(g), ref), function(a) { t <- x[g == a]
    (mean(t, na.rm = TRUE) - mean(r, na.rm = TRUE)) / sqrt((var(t, na.rm = TRUE) + var(r, na.rm = TRUE)) / 2) }) }
bal <- pmap_dfr(TBAL_VARS, function(var, label, type) {
  x <- dd[[var]]; g <- dd$arm_s
  stats <- tapply(x, g, function(v) sprintf("%.2f (%.2f)", mean(v, na.rm = TRUE), sd(v, na.rm = TRUE)))
  p <- if (type == "bin") suppressWarnings(chisq.test(table(g, x))$p.value) else summary(aov(x ~ g))[[1]][["Pr(>F)"]][1]
  s <- smd(x, g)
  tibble(Variable = label, !!!as.list(stats), p = p, `Max |SMD|` = max(abs(s)), !!!setNames(as.list(s), paste0("smd_", names(s))))
})
write_csv(bal, file.path(TARGET_OUT, "target_balance_table.csv"))
cat("\n== Covariate balance ==\n"); print(bal %>% select(Variable, p, `Max |SMD|`) %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf)

covs <- TBAL_VARS$var
cc <- dd %>% select(arm_s, all_of(covs)) %>% drop_na()
m1 <- multinom(arm_s ~ ., data = cc, trace = FALSE, MaxNWts = 5000); m0 <- multinom(arm_s ~ 1, data = cc, trace = FALSE)
lr <- 2 * (as.numeric(logLik(m1)) - as.numeric(logLik(m0))); df_lr <- length(coef(m1)) - length(coef(m0))
p_joint <- pchisq(lr, df_lr, lower.tail = FALSE)
cat(sprintf("\nJoint multinomial LR test: chi2(%d) = %.1f, p = %.3f (N = %d)\n", df_lr, lr, p_joint, nrow(cc)))
pair_tests <- map_dfr(TARM_SHORT[-1], function(a) {
  sub <- cc %>% filter(arm_s %in% c("Control", a)) %>% mutate(tr = as.integer(arm_s == a))
  f <- summary(lm_robust(reformulate(covs, "tr"), data = sub, se_type = "HC2"))$fstatistic
  tibble(comparison = paste(a, "vs Control"), F = f[["value"]], df1 = f[["numdf"]], df2 = f[["dendf"]],
         p = pf(f[["value"]], f[["numdf"]], f[["dendf"]], lower.tail = FALSE), n = nrow(sub))
})
cat("\n== Pairwise joint balance tests ==\n"); print(pair_tests %>% mutate(across(where(is.double), ~ round(.x, 3))))
write_csv(bind_rows(tibble(comparison = "All arms (multinomial LR)", F = lr, df1 = df_lr, df2 = NA, p = p_joint, n = nrow(cc)), pair_tests),
          file.path(TARGET_OUT, "target_balance_joint_tests.csv"))

love <- bal %>% select(Variable, starts_with("smd_")) %>%
  pivot_longer(-Variable, names_to = "arm", values_to = "smd", names_prefix = "smd_") %>%
  mutate(Variable = factor(Variable, rev(TBAL_VARS$label)), arm = factor(arm, TARM_SHORT[-1]))
p_love <- ggplot(love, aes(smd, Variable, color = arm)) +
  annotate("rect", xmin = -0.1, xmax = 0.1, ymin = -Inf, ymax = Inf, fill = GRID, alpha = .6) +
  geom_vline(xintercept = 0, color = MUTED, linewidth = .3) +
  geom_point(size = 2.1, position = position_dodge(width = .6)) +
  scale_color_manual(values = ARM_COLS[-1], name = NULL) +
  scale_x_continuous(limits = c(-0.3, 0.3)) +
  labs(title = "Covariate balance across target group × activity arms",
       subtitle = sprintf("Standardized mean difference vs. control. Shaded band = |SMD| < 0.1. Joint multinomial LR test p = %.2f", p_joint),
       x = "Standardized mean difference (treatment − control)", y = NULL,
       caption = sprintf("Analytic sample N = %s (3 attention-check failures excluded). Panel-profile items from Verasight.", comma(nrow(dd)))) +
  theme_l() + theme(legend.position = "top") + guides(color = guide_legend(nrow = 2))
ggsave(file.path(TARGET_OUT, "target_balance_loveplot.png"), p_love, width = 9, height = 7.5, dpi = 300, bg = "white")

# 3. Pooled descriptives of the main DVs
wprop <- function(x, w) sum(w * x, na.rm = TRUE) / sum(w[!is.na(x)])
N <- nrow(dd)
share_tab <- function(v, levels, labels) tibble(val = factor(labels, labels),
  p = sapply(levels, function(k) mean(v == k, na.rm = TRUE)),
  w = sapply(levels, function(k) wprop(v == k, dd$weight)))
dA <- share_tab(dd$genocide_binary, c(0, 1), c("No", "Yes"))
fit_labs <- c("Not well at all", "Slightly well", "Moderately well", "Very well", "Extremely well")
dB <- share_tab(dd$genocide_fit, 1:5, fit_labs)
dC <- share_tab(as.character(dd$takeaction_cat), c("Yes", "No", "Not sure"), c("Yes", "No", "Not sure"))
act_map <- c(act_humanitarian = "Humanitarian assistance", act_diplomatic = "Diplomatic pressure", act_economic = "Economic sanctions",
             act_legal = "Legal accountability", act_military = "Military intervention", act_none = "None of the above")
dD <- tibble(var = names(act_map), val = act_map) %>%
  mutate(p = map_dbl(var, ~ mean(dd[[.x]])), w = map_dbl(var, ~ wprop(dd[[.x]], dd$weight)), val = fct_reorder(val, p))
bars <- function(df, col, title, sub = NULL) ggplot(df, aes(p, val)) + geom_col(fill = col, width = .7) +
  geom_point(aes(x = w), shape = 23, size = 2.2, fill = "white", color = INK, stroke = .6) +
  geom_text(aes(label = percent(p, .1)), hjust = -0.25, size = 3.2, color = INK) +
  scale_x_continuous(labels = percent_format(1), expand = expansion(mult = c(0, .22))) +
  labs(title = title, subtitle = sub, x = NULL, y = NULL) + theme_l(10)
p_all <- (bars(dA, ACCENT, "A. Would you describe this as genocide?") +
          bars(dC %>% mutate(val = fct_rev(val)), ACCENT, "C. Governments obligated to respond?")) /
  bars(dB, ACCENT, "B. How well does “genocide” describe it?", sprintf("Mean %.2f on a 1–5 scale (SD %.2f)", mean(dd$genocide_fit), sd(dd$genocide_fit))) /
  bars(dD, WARN, "D. Which response do you most support?", "Select one") +
  plot_layout(heights = c(1, 1.5, 1.9)) +
  plot_annotation(title = "Experiment 3 (Target group × Activity): responses on the main outcomes, all arms pooled",
                  caption = sprintf("Bars: unweighted shares, N = %s. White diamonds: survey-weighted shares (Verasight weights).", comma(N)),
                  theme = theme(plot.title = element_text(face = "bold", size = 13, color = INK),
                                plot.caption = element_text(color = MUTED, size = 8, hjust = 0)))
ggsave(file.path(TARGET_OUT, "target_dv_descriptives.png"), p_all, width = 9, height = 10, dpi = 300, bg = "white")

desc <- bind_rows(dA %>% mutate(outcome = "Genocide classification"), dB %>% mutate(outcome = "Genocide fit (1–5)"),
                  dC %>% mutate(outcome = "Obligation to respond"), dD %>% select(-var) %>% mutate(outcome = "Response types (select all)")) %>%
  transmute(outcome, response = as.character(val), share = p, share_weighted = w)
write_csv(desc, file.path(TARGET_OUT, "target_dv_descriptives.csv"))
cat("\n== Pooled DV descriptives ==\n"); print(desc %>% mutate(across(where(is.double), ~ round(.x, 3))), n = Inf)
