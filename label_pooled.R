# =============================================================================
# Experiment 4: pooled treatments vs. control on the genocide questions.
#   (1) Label pooled across organizations: "genocide" vs. "serious human rights
#       abuses" vs. no characterization.
#   (2) Organization pooled across labels: UN vs. human rights organizations vs.
#       US government vs. no characterization.
# Outcomes: genocide classification (binary) and genocide fit (1–5).
# OLS, HC2 SEs; with and without controls. Outputs: Figures/label/pooled_*.
# =============================================================================

source(r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions\label_prep.R)")
suppressMessages({ library(estimatr); library(broom); library(scales); library(patchwork) })

x <- label_d %>% mutate(
  by_label = factor(case_when(is.na(label_gen) ~ "No characterization (control)",
                              label_gen == 1 ~ "“Genocide” (any organization)",
                              TRUE ~ "“Serious human rights abuses” (any organization)"),
                    c("No characterization (control)", "“Serious human rights abuses” (any organization)", "“Genocide” (any organization)")),
  by_source = factor(if_else(is.na(source), "No characterization (control)", paste(as.character(source), "(either label)")),
                     c("No characterization (control)", "United Nations (either label)",
                       "Human rights organizations (either label)", "US government (either label)")))

OUTCOMES <- c(genocide_binary = "Classified as genocide (yes/no)", genocide_fit = "How well “genocide” fits (1–5)")
CTRL <- paste(LABEL_CONTROLS, collapse = " + ")

pooled_fit <- function(grp) imap_dfr(OUTCOMES, function(lbl, dv) {
  map_dfr(c("No controls" = "1", "With controls" = CTRL), .id = "model", function(rhs) {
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
  f <- lm_robust(as.formula(paste(dv, "~", grp)), data = filter(x, .data[[grp]] %in% c(a, b)) %>% mutate(across(all_of(grp), droplevels)),
                 se_type = "HC2")
  c(est = unname(coef(f)[2]), p = unname(f$p.value[2]))
}

lab_eff <- pooled_fit("by_label");  lab_means <- means_tab("by_label")
src_eff <- pooled_fit("by_source"); src_means <- means_tab("by_source")
lab_contrast <- imap_dfr(OUTCOMES, function(lbl, dv) { r <- contrast_p("by_label", dv, levels(x$by_label)[2], levels(x$by_label)[3])
  tibble(outcome = lbl, contrast = "“Genocide” vs. “abuses”", estimate = r[["est"]], p.value = r[["p"]]) })
src_joint <- imap_dfr(OUTCOMES, function(lbl, dv) {
  f <- lm_robust(as.formula(paste(dv, "~ by_source")), data = filter(x, by_source != levels(by_source)[1]) %>% mutate(by_source = droplevels(by_source)),
                 se_type = "HC2")
  k <- grep("^by_source", names(coef(f))); b <- coef(f)[k]; V <- vcov(f)[k, k]
  tibble(outcome = lbl, contrast = "Differences among the three organizations (joint)", estimate = NA_real_,
         p.value = pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE))
})

write_csv(bind_rows(lab_eff %>% mutate(pooling = "label"), src_eff %>% mutate(pooling = "organization")),
          file.path(LABEL_OUT, "pooled_effects_vs_control.csv"))
write_csv(bind_rows(lab_means %>% mutate(pooling = "label"), src_means %>% mutate(pooling = "organization")),
          file.path(LABEL_OUT, "pooled_means.csv"))
write_csv(bind_rows(lab_contrast, src_joint), file.path(LABEL_OUT, "pooled_contrasts.csv"))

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

lab_cols <- setNames(c("#7a8a9a", "#8fa9cf", "#c05020"), levels(x$by_label))
lc <- lab_contrast
p_lab <- (panel(lab_means, lab_eff, "genocide_binary", lab_cols,
                sprintf("“Genocide” vs. “abuses”: %+.1f pts (%s)", 100 * lc$estimate[1], pfmt(lc$p.value[1]))) /
          panel(lab_means, lab_eff, "genocide_fit", lab_cols,
                sprintf("“Genocide” vs. “abuses”: %+.2f (%s)", lc$estimate[2], pfmt(lc$p.value[2])))) +
  plot_annotation(
    title = "Experiment 4: the label, pooled across organizations",
    subtitle = "UN, human rights organization and US government statements combined by the label they used. Dashed line = control mean.",
    caption = sprintf("N = %s (control %d; “abuses” %d; “genocide” %d). OLS with HC2 SEs; effects vs. control without controls (estimates with demographic controls are in pooled_effects_vs_control.csv).",
                      comma(nrow(x)), sum(x$by_label == levels(x$by_label)[1]), sum(x$by_label == levels(x$by_label)[2]), sum(x$by_label == levels(x$by_label)[3])),
    theme = theme(plot.title = element_text(face = "bold", size = 14, color = INK), plot.subtitle = element_text(color = MUTED, size = 10),
                  plot.caption = element_text(color = MUTED, size = 8, hjust = 0)))
ggsave(file.path(LABEL_OUT, "pooled_by_label.png"), p_lab, width = 10.5, height = 7.5, dpi = 300, bg = "white")

src_cols <- setNames(c("#7a8a9a", "#2e5f9e", "#2f8a68", "#b0502a"), levels(x$by_source))
sj <- src_joint
p_src <- (panel(src_means, src_eff, "genocide_binary", src_cols,
                sprintf("Do the three organizations differ from each other? %s", pfmt(sj$p.value[1]))) /
          panel(src_means, src_eff, "genocide_fit", src_cols,
                sprintf("Do the three organizations differ from each other? %s", pfmt(sj$p.value[2])))) +
  plot_annotation(
    title = "Experiment 4: the organization, pooled across labels",
    subtitle = "“Genocide” and “serious human rights abuses” statements combined by who made them. Dashed line = control mean.",
    caption = sprintf("N = %s. Each organization combines its two label arms (about 705–715 respondents each). OLS with HC2 SEs; effects vs. control without controls.",
                      comma(nrow(x))),
    theme = theme(plot.title = element_text(face = "bold", size = 14, color = INK), plot.subtitle = element_text(color = MUTED, size = 10),
                  plot.caption = element_text(color = MUTED, size = 8, hjust = 0)))
ggsave(file.path(LABEL_OUT, "pooled_by_organization.png"), p_src, width = 10.5, height = 8.5, dpi = 300, bg = "white")

r3 <- function(t) t %>% as_tibble() %>% mutate(across(where(is.double), ~ round(.x, 3)))
cat("\n== Pooled by label: effects vs. control ==\n"); print(r3(lab_eff %>% select(model, dv, group, estimate, conf.low, conf.high, p.value, joint_p_vs_control)), n = Inf, width = 200)
cat("\n== Pooled by organization: effects vs. control ==\n"); print(r3(src_eff %>% select(model, dv, group, estimate, conf.low, conf.high, p.value, joint_p_vs_control)), n = Inf, width = 200)
cat("\n== Contrasts among treated groups ==\n"); print(r3(bind_rows(lab_contrast, src_joint)))
cat("\n== Group means ==\n"); print(r3(bind_rows(lab_means, src_means) %>% select(dv, group, mean, n)), n = Inf)

# =============================================================================
# Full outcome set for the dashboard: pooled effects vs. control and contrasts
# among the pooled treatment groups, with and without controls.
# =============================================================================
ALL_DVS <- c(genocide_binary = "Genocide classification (binary)", genocide_fit = "Genocide fit (1–5)",
             support_action = "Obligation to respond: Yes", support_unsure = "Obligation to respond: Not sure",
             act_diplomatic = "Most supported: Diplomatic", act_economic = "Most supported: Economic",
             act_humanitarian = "Most supported: Humanitarian", act_legal = "Most supported: Legal",
             act_military = "Most supported: Military", act_none = "Most supported: None")
SPECS <- c("No controls" = "1", "With controls" = CTRL)

full <- map_dfr(c(label = "by_label", organization = "by_source"), .id = "pooling", function(grp) {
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
write_csv(full, file.path(LABEL_OUT, "pooled_effects_all_outcomes.csv"))
cat("\n== Full outcomes (no controls), pooled ==\n")
print(full %>% filter(model == "No controls") %>% transmute(pooling, dv, group = substr(group, 1, 28), est = round(estimate, 3),
                                                            p = round(p.value, 3), contrast_p = round(contrast_p, 3)) %>% as_tibble(), n = Inf)
