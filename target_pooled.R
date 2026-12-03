# =============================================================================
# Experiment 3: pooled treatments vs. control on the genocide questions.
#   (1) Target group pooled across activity: political opposition vs. racial
#       minority vs. no group specified.
#   (2) Activity pooled across groups: violent vs. non-violent vs. no group specified.
# Mirrors label_pooled.R. Internal names: "by_label" = first pooling (group),
# "by_source" = second pooling (activity). Both specifications adjust for
# vignette-recall failure (as in Exp 1). OLS, HC2 SEs. Outputs: Figures/target/pooled_*.
# =============================================================================

source(r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\target_prep.R)")
suppressMessages({ library(estimatr); library(broom); library(scales); library(patchwork) })

x <- target_d %>% mutate(
  by_label = factor(case_when(is.na(group) ~ "No group specified (control)",
                              group == "Political opposition" ~ "Political opposition (either activity)",
                              TRUE ~ "Racial minority (either activity)"),
                    c("No group specified (control)", "Political opposition (either activity)", "Racial minority (either activity)")),
  by_source = factor(case_when(is.na(violent) ~ "No group specified (control)",
                               violent == 1 ~ "Violent (either group)", TRUE ~ "Non-violent (either group)"),
                     c("No group specified (control)", "Violent (either group)", "Non-violent (either group)")))

OUTCOMES <- c(genocide_binary = "Classified as genocide (yes/no)", genocide_fit = "How well “genocide” fits (1–5)")
CTRL <- paste(c("failed_recall", TARGET_CONTROLS), collapse = " + ")

pooled_fit <- function(grp) imap_dfr(OUTCOMES, function(lbl, dv) {
  map_dfr(c("No controls" = "failed_recall", "With controls" = CTRL), .id = "model", function(rhs) {
    f <- lm_robust(as.formula(paste(dv, "~", grp, "+", rhs)), data = x, se_type = "HC2")
    k <- grep(paste0("^", grp), names(coef(f))); b <- coef(f)[k]; V <- vcov(f)[k, k]
    tidy(f) %>% filter(str_starts(term, grp)) %>%
      transmute(outcome = lbl, dv, group = str_remove(term, paste0("^", grp)), estimate, std.error, conf.low, conf.high, p.value,
                n = nobs(f), joint_p_vs_control = pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE))
  })
})
means_tab <- function(grp) imap_dfr(OUTCOMES, function(lbl, dv) x %>% group_by(group = .data[[grp]]) %>%
  summarise(mean = mean(.data[[dv]]), se = sd(.data[[dv]]) / sqrt(n()), n = n(), .groups = "drop") %>%
  mutate(outcome = lbl, dv, lo = mean - 1.96 * se, hi = mean + 1.96 * se))

# Contrasts among treated groups (no controls)
contrast_p <- function(grp, dv, a, b) {
  f <- lm_robust(as.formula(paste(dv, "~", grp, "+ failed_recall")), data = filter(x, .data[[grp]] %in% c(a, b)) %>% mutate(across(all_of(grp), droplevels)),
                 se_type = "HC2")
  c(est = unname(coef(f)[2]), p = unname(f$p.value[2]))
}

lab_eff <- pooled_fit("by_label");  lab_means <- means_tab("by_label")
src_eff <- pooled_fit("by_source"); src_means <- means_tab("by_source")
lab_contrast <- imap_dfr(OUTCOMES, function(lbl, dv) { r <- contrast_p("by_label", dv, levels(x$by_label)[2], levels(x$by_label)[3])
  tibble(outcome = lbl, contrast = "Racial minority vs. political opposition", estimate = r[["est"]], p.value = r[["p"]]) })
src_joint <- imap_dfr(OUTCOMES, function(lbl, dv) {
  f <- lm_robust(as.formula(paste(dv, "~ by_source + failed_recall")), data = filter(x, by_source != levels(by_source)[1]) %>% mutate(by_source = droplevels(by_source)),
                 se_type = "HC2")
  k <- grep("^by_source", names(coef(f))); b <- coef(f)[k]; V <- vcov(f)[k, k]
  tibble(outcome = lbl, contrast = "Non-violent vs. violent", estimate = unname(b[1]),
         p.value = pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE))
})

write_csv(bind_rows(lab_eff %>% mutate(pooling = "group"), src_eff %>% mutate(pooling = "activity")),
          file.path(TARGET_OUT, "pooled_effects_vs_control.csv"))
write_csv(bind_rows(lab_means %>% mutate(pooling = "group"), src_means %>% mutate(pooling = "activity")),
          file.path(TARGET_OUT, "pooled_means.csv"))
write_csv(bind_rows(lab_contrast, src_joint), file.path(TARGET_OUT, "pooled_contrasts.csv"))

# -----------------------------------------------------------------------------
# Figures
# -----------------------------------------------------------------------------
INK <- "#1b2433"; MUTED <- "#6a7890"; GRID <- "#e3e8f0"
fmt_eff <- function(dv, e, p) {
  pv <- ifelse(p < .001, "p < .001", sprintf("p = %.3f", p))
  if (dv == "genocide_binary") sprintf("%+.1f pts vs. control (%s)", 100 * e, pv) else sprintf("%+.2f vs. control (%s)", e, pv)
}
panel <- function(means, eff, dv, cols, sub) {
  this_dv <- dv
  levs <- levels(means$group)
  m <- filter(means, dv == !!dv) %>% mutate(group = as.character(group))
  e <- filter(eff, dv == !!dv, model == "No controls")
  m <- m %>% left_join(e %>% select(group, estimate, p.value), by = "group") %>%
    mutate(lab = ifelse(is.na(estimate), "reference", map2_chr(estimate, p.value, ~ fmt_eff(this_dv, .x, .y))),
           sig = !is.na(p.value) & p.value < .05, group = factor(group, rev(levs)))
  ctl <- m$mean[str_starts(m$group, "No characterization")]
  isbin <- dv == "genocide_binary"
  ggplot(m, aes(mean, group, color = group)) +
    geom_vline(xintercept = ctl, linetype = "dashed", color = MUTED, linewidth = .4) +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 1.1) +
    geom_point(size = 4) +
    geom_text(aes(x = hi, label = if (isbin) percent(mean, .1) else sprintf("%.2f", mean)), hjust = -0.3, size = 3.4,
              color = INK, fontface = "bold") +
    geom_text(aes(x = hi, label = lab, fontface = ifelse(sig, "bold", "plain")), hjust = -0.12, vjust = 2.1, size = 2.9,
              color = ifelse(m$sig, "#c05020", MUTED)) +
    scale_color_manual(values = cols, guide = "none") +
    scale_x_continuous(labels = if (isbin) percent_format(1) else waiver(),
                       expand = expansion(mult = c(.05, .55))) +
    labs(title = OUTCOMES[[dv]], subtitle = sub, x = if (isbin) "Share saying “genocide” (95% CI)" else "Mean fit, 1–5 (95% CI)", y = NULL) +
    theme_minimal(base_size = 11) +
    theme(text = element_text(color = INK), plot.title = element_text(face = "bold", size = 12),
          plot.subtitle = element_text(color = MUTED, size = 9), axis.text.y = element_text(color = INK, size = 10.5),
          axis.text.x = element_text(color = MUTED), panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_line(color = GRID))
}
pfmt <- function(p) ifelse(p < .001, "p < .001", sprintf("p = %.3f", p))

lab_cols <- setNames(c("#7a8a9a", "#c9a27a", "#2e5f9e"), levels(x$by_label))
lc <- lab_contrast
p_lab <- (panel(lab_means, lab_eff, "genocide_binary", lab_cols,
                sprintf("Racial minority vs. political opposition: %+.1f pts (%s)", 100 * lc$estimate[1], pfmt(lc$p.value[1]))) /
          panel(lab_means, lab_eff, "genocide_fit", lab_cols,
                sprintf("Racial minority vs. political opposition: %+.2f (%s)", lc$estimate[2], pfmt(lc$p.value[2])))) +
  plot_annotation(
    title = "Experiment 3: the target group, pooled across activity",
    subtitle = "Violent and non-violent arms combined by the group targeted. Dashed line = control mean.",
    caption = sprintf("N = %s (control %d; political opposition %d; racial minority %d). OLS with HC2 SEs, adjusting for recall failure; effects vs. control without demographic controls (estimates with demographic controls are in pooled_effects_vs_control.csv).",
                      comma(nrow(x)), sum(x$by_label == levels(x$by_label)[1]), sum(x$by_label == levels(x$by_label)[2]), sum(x$by_label == levels(x$by_label)[3])),
    theme = theme(plot.title = element_text(face = "bold", size = 14, color = INK), plot.subtitle = element_text(color = MUTED, size = 10),
                  plot.caption = element_text(color = MUTED, size = 8, hjust = 0)))
ggsave(file.path(TARGET_OUT, "pooled_by_group.png"), p_lab, width = 10.5, height = 7.5, dpi = 300, bg = "white")

src_cols <- setNames(c("#7a8a9a", "#b0502a", "#2f8a68"), levels(x$by_source))
sj <- src_joint
p_src <- (panel(src_means, src_eff, "genocide_binary", src_cols,
                sprintf("Non-violent vs. violent: %+.1f pts (%s)", 100 * sj$estimate[1], pfmt(sj$p.value[1]))) /
          panel(src_means, src_eff, "genocide_fit", src_cols,
                sprintf("Non-violent vs. violent: %+.2f (%s)", sj$estimate[2], pfmt(sj$p.value[2])))) +
  plot_annotation(
    title = "Experiment 3: the activity, pooled across target groups",
    subtitle = "Political opposition and racial minority arms combined by whether the group is described as violent. Dashed line = control mean.",
    caption = sprintf("N = %s. Each activity combines its two group arms (about 670–690 respondents each). OLS with HC2 SEs, adjusting for recall failure; effects vs. control without demographic controls.",
                      comma(nrow(x))),
    theme = theme(plot.title = element_text(face = "bold", size = 14, color = INK), plot.subtitle = element_text(color = MUTED, size = 10),
                  plot.caption = element_text(color = MUTED, size = 8, hjust = 0)))
ggsave(file.path(TARGET_OUT, "pooled_by_activity.png"), p_src, width = 10.5, height = 8.5, dpi = 300, bg = "white")

r3 <- function(t) t %>% as_tibble() %>% mutate(across(where(is.double), ~ round(.x, 3)))
cat("\n== Pooled by target group: effects vs. control ==\n"); print(r3(lab_eff %>% select(model, dv, group, estimate, conf.low, conf.high, p.value, joint_p_vs_control)), n = Inf, width = 200)
cat("\n== Pooled by activity: effects vs. control ==\n"); print(r3(src_eff %>% select(model, dv, group, estimate, conf.low, conf.high, p.value, joint_p_vs_control)), n = Inf, width = 200)
cat("\n== Contrasts among treated groups ==\n"); print(r3(bind_rows(lab_contrast, src_joint)))
cat("\n== Group means ==\n"); print(r3(bind_rows(lab_means, src_means) %>% select(dv, group, mean, n)), n = Inf)

# =============================================================================
# Full outcome set for the dashboard: pooled effects vs. control and contrasts
# among the pooled treatment groups, with and without controls.
# =============================================================================
ALL_DVS <- c(genocide_binary = "Genocide classification (binary)", genocide_fit = "Genocide fit (1–5)",
             support_action = "Obligation to respond: Yes", support_unsure = "Obligation to respond: Not sure",
             act_diplomatic = "Respond: Diplomatic", act_economic = "Respond: Economic",
             act_humanitarian = "Respond: Humanitarian", act_legal = "Respond: Legal",
             act_military = "Respond: Military", act_none = "Respond: None")
SPECS <- c("No controls" = "failed_recall", "With controls" = CTRL)

full <- map_dfr(c(group = "by_label", activity = "by_source"), .id = "pooling", function(grp) {
  map_dfr(names(ALL_DVS), function(dv) map_dfr(names(SPECS), function(model) {
    f <- lm_robust(as.formula(paste(dv, "~", grp, "+", SPECS[[model]])), data = x, se_type = "HC2")
    eff <- tidy(f) %>% filter(str_starts(term, grp)) %>%
      transmute(dv, model, group = str_remove(term, paste0("^", grp)), estimate, conf.low, conf.high, p.value)
    # contrast among treated groups (control excluded)
    tr <- filter(x, .data[[grp]] != levels(x[[grp]])[1]) %>% mutate(across(all_of(grp), droplevels))
    g <- lm_robust(as.formula(paste(dv, "~", grp, "+", SPECS[[model]])), data = tr, se_type = "HC2")
    k <- grep(paste0("^", grp), names(coef(g))); b <- coef(g)[k]; V <- vcov(g)[k, k, drop = FALSE]
    eff %>% mutate(contrast_est = if (length(k) == 1) unname(b) else NA_real_,
                   contrast_p = pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE))
  }))
})
write_csv(full, file.path(TARGET_OUT, "pooled_effects_all_outcomes.csv"))
cat("\n== Full outcomes (no controls), pooled ==\n")
print(full %>% filter(model == "No controls") %>% transmute(pooling, dv, group = substr(group, 1, 28), est = round(estimate, 3),
                                                            p = round(p.value, 3), contrast_p = round(contrast_p, 3)) %>% as_tibble(), n = Inf)
