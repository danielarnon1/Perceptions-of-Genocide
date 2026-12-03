# =============================================================================
# Open-ended definitions: "In your own words, what makes an event a genocide
# rather than another form of violence?" (genocide_open), both surveys.
# Dictionary coding of definitional themes, a hand-coding validation sample,
# and tests of whether definitions explain the education gap and condition the
# intent effect. The item is post-treatment: treatment effects on it are checked.
# Outputs: Figures/definitions/ (aggregates); validation sample → Data/validation/
# (git-ignored, contains respondent text).
# =============================================================================

ROOT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions)"
invisible(capture.output(source(file.path(ROOT, "crosstabs.R"))))   # d, intent_all, theme_x, SURVEY_* helpers
suppressMessages({ library(estimatr); library(broom) })
OUT <- file.path(ROOT, "Figures", "definitions"); dir.create(OUT, showWarnings = FALSE)
VAL <- file.path(ROOT, "Data", "validation"); dir.create(VAL, showWarnings = FALSE, recursive = TRUE)

THEMES <- list(
  group = "group|\\brace\\b|racial|ethnic|religio|nationalit|tribe|tribal|cultur|identity|minorit|(specific|certain|particular|one|single) (type|kind|set|class|category|population|people|demographic)|type of people|kind of people|belief",
  intent = "intent|intend|deliberat|on purpose|purpose|purposeful|\\bgoal|\\baim|attempt|trying to|try to|\\bplan|explicit|declar|stated|want(s|ed)? to|motive|premeditat",
  elimination = "eliminat|extermin|eradicat|wip(e|ing) out|annihilat|destroy|destruction|erase|get(ting)? rid|extinct|kill(ing)? off|entire (group|race|population|people|culture)|whole (group|race|population|people)|all of (a|the|them)",
  scale = "\\bmass|large|scale|\\bmany\\b|number|thousand|million|hundred|\\bvast|amount|widespread|10,?000",
  killing = "\\bkill|murder|slaughter|death|\\bdead\\b|lives|massacre|execut",
  systematic = "systematic|organi[sz]ed|coordinated|campaign|\\bstate\\b|government|regime",
  civilians = "civilian|innocent|child|women|citizen|non-?combat|unarmed"
)
THEME_LBL <- c(group = "Targets a specific group (race, ethnicity, religion…)", intent = "Intent / deliberateness",
               elimination = "Aim to eliminate or destroy", scale = "Scale / mass numbers", killing = "Killing / death",
               systematic = "Systematic / state-organized", civilians = "Civilians / innocents",
               legal = "Legal core: group + (intent or elimination)")

code_open <- function(df, sv) {
  txt <- tolower(coalesce(as.character(df$genocide_open), ""))
  out <- tibble(survey = SURVEY_LBL[[sv]], arm = as.character(if (sv == "tactic") df$cond else df$arm),
                genocide = df$genocide_binary, educ = as.integer(df$educ),
                text = as.character(df$genocide_open), words = str_count(txt, "\\S+"))
  for (th in names(THEMES)) out[[th]] <- as.integer(str_detect(txt, regex(THEMES[[th]])))
  out %>% mutate(legal = as.integer(group == 1 & (intent == 1 | elimination == 1)),
                 educ3 = factor(case_when(educ <= 2 ~ "High school or less", educ <= 4 ~ "Some college / associate",
                                          educ == 5 ~ "Bachelor's degree", educ >= 6 ~ "Postgraduate"),
                                c("High school or less", "Some college / associate", "Bachelor's degree", "Postgraduate")),
                sv_arm = paste(survey, arm), substantive = as.integer(words >= 3))
}
op <- bind_rows(code_open(d, "tactic"), code_open(intent_all, "intent"), code_open(label_d, "label"), code_open(target_d, "target")) %>% mutate(survey = factor(survey, SURVEY_LBL))
TH <- c(names(THEMES), "legal")

# Validation sample for hand-coding (respondent text: stays in git-ignored Data/)
set.seed(20261123)
op %>% filter(substantive == 1) %>% slice_sample(n = 200) %>%
  select(survey, text, all_of(TH)) %>% rename_with(~ paste0("dict_", .x), all_of(TH)) %>%
  mutate(across(starts_with("dict_"), ~ .x, .names = "{sub('dict_', 'hand_', .col)}")) %>%
  mutate(across(starts_with("hand_"), ~ NA_integer_)) %>%
  write_csv(file.path(VAL, "genocide_open_validation_sample.csv"))

# 1. Prevalence by survey
prev <- op %>% group_by(survey) %>% summarise(n = n(), substantive = mean(substantive),
                                              across(all_of(TH), mean), .groups = "drop")
write_csv(prev, file.path(OUT, "definitions_prevalence.csv"))

# 2. Do treatments shift definitions? (post-treatment item)
trt <- map_dfr(levels(op$survey), function(s) map_dfr(TH, function(th) {
  f <- lm_robust(as.formula(paste(th, "~ arm")), data = filter(op, survey == s), se_type = "HC2")
  k <- grep("^arm", names(coef(f))); b <- coef(f)[k]; V <- vcov(f)[k, k]
  tidy(f) %>% filter(str_starts(term, "arm")) %>%
    transmute(survey = s, theme = th, condition = str_remove(term, "^arm"), estimate, p.value) %>%
    mutate(joint_p = pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE))
}))
write_csv(trt, file.path(OUT, "definitions_treatment_effects.csv"))

# 3. Themes by education (pooled, survey × arm FE)
by_educ <- map_dfr(TH, function(th) {
  op %>% filter(!is.na(educ3)) %>% group_by(educ3) %>%
    summarise(share = mean(.data[[th]]), n = n(), .groups = "drop") %>% mutate(theme = th)
})
educ_p <- map_dfr(TH, function(th) {
  f <- lm_robust(as.formula(paste(th, "~ educ3 + sv_arm")), data = op, se_type = "HC2")
  k <- grep("^educ3", names(coef(f))); b <- coef(f)[k]; V <- vcov(f)[k, k]
  tibble(theme = th, p_educ = pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE),
         postgrad_vs_hs = coef(f)[["educ3Postgraduate"]])
})
write_csv(left_join(by_educ, educ_p, by = "theme"), file.path(OUT, "definitions_by_education.csv"))

# 4. Genocide rate by definitional theme, and does definition account for the education gap?
rate_by_theme <- map_dfr(TH, function(th) op %>% group_by(survey, mentions = .data[[th]]) %>%
  summarise(p = mean(genocide, na.rm = TRUE), n = n(), .groups = "drop") %>% mutate(theme = th))
write_csv(rate_by_theme, file.path(OUT, "definitions_genocide_rate.csv"))
m0 <- lm_robust(genocide ~ educ3 + sv_arm, data = op, se_type = "HC2")
m1 <- lm_robust(genocide ~ educ3 + group + intent + elimination + scale + killing + systematic + civilians + sv_arm,
                data = op, se_type = "HC2")
gap <- bind_rows(tidy(m0) %>% mutate(model = "Education only"), tidy(m1) %>% mutate(model = "+ definitional themes")) %>%
  filter(str_detect(term, "^educ3|^(group|intent|elimination|scale|killing|systematic|civilians)$")) %>%
  select(model, term, estimate, conf.low, conf.high, p.value)
write_csv(gap, file.path(OUT, "definitions_education_gap.csv"))

# 5. Is the stated-intent effect larger among people who define genocide by intent / the legal core?
#    (moderator is post-treatment; only interpretable if treatment does not shift it — see step 2)
int_mod <- map_dfr(c("intent", "legal", "group"), function(th) {
  x <- filter(op, survey == SURVEY_LBL[["intent"]]) %>%
    mutate(stated = as.integer(arm == "States intent to destroy"), mod = .data[[th]]) %>%
    filter(arm %in% c("No intent (control)", "States intent to destroy"))
  f <- lm_robust(genocide ~ stated * mod, data = x, se_type = "HC2")
  e0 <- lm_robust(genocide ~ stated, data = filter(x, mod == 0), se_type = "HC2")
  e1 <- lm_robust(genocide ~ stated, data = filter(x, mod == 1), se_type = "HC2")
  tibble(theme = th, effect_without = coef(e0)[["stated"]], effect_with = coef(e1)[["stated"]],
         n_with = sum(x$mod), diff = coef(f)[["stated:mod"]], p_diff = f$p.value[["stated:mod"]])
})
write_csv(int_mod, file.path(OUT, "definitions_intent_moderation.csv"))

# Figures
th_order <- c("group", "killing", "scale", "elimination", "intent", "civilians", "systematic", "legal")
p_ed <- by_educ %>% filter(theme %in% th_order) %>%
  left_join(educ_p, by = "theme") %>%
  mutate(lbl = factor(sprintf("%s  (p = %s)", THEME_LBL[theme], ifelse(p_educ < .001, "<.001", sprintf("%.3f", p_educ))),
                      sprintf("%s  (p = %s)", THEME_LBL[th_order], ifelse(educ_p$p_educ[match(th_order, educ_p$theme)] < .001, "<.001",
                                                                       sprintf("%.3f", educ_p$p_educ[match(th_order, educ_p$theme)]))))) %>%
  ggplot(aes(share, fct_rev(lbl), color = educ3)) +
  geom_line(aes(group = lbl), color = GRID, linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = c("#c9d6ea", "#8fa9cf", "#4f74ad", "#1f3f73"), name = NULL) +
  scale_x_continuous(labels = percent_format(1), limits = c(0, .75)) +
  labs(title = "How people define genocide, by education",
       subtitle = "Share of open-ended answers mentioning each element (dictionary coding), both surveys pooled. p = education differences, survey × arm fixed effects.",
       x = "Share of respondents mentioning", y = NULL) +
  theme_x(10) + theme(legend.position = "top")
ggsave(file.path(OUT, "definitions_by_education.png"), p_ed, width = 11.5, height = 6, dpi = 300, bg = "white")

p_rate <- rate_by_theme %>% filter(theme %in% th_order) %>%
  mutate(mentions = factor(if_else(mentions == 1, "Mentions it", "Does not"), c("Does not", "Mentions it")),
         lbl = factor(THEME_LBL[theme], rev(THEME_LBL[th_order]))) %>%
  ggplot(aes(p, lbl, color = survey, shape = mentions)) +
  geom_line(aes(group = interaction(lbl, survey)), position = position_dodge(width = .5), alpha = .4) +
  geom_point(size = 2.8, fill = "white", stroke = 1.1, position = position_dodge(width = .5)) +
  scale_color_manual(values = SURVEY_COL, name = NULL) +
  scale_shape_manual(values = c("Does not" = 21, "Mentions it" = 16), name = NULL) +
  scale_x_continuous(labels = percent_format(1)) +
  labs(title = "Share calling the vignette genocide, by how respondents define genocide",
       subtitle = "Hollow = does not mention the element; filled = mentions it. Descriptive: the definition question is asked after the vignette.",
       x = "Share saying “genocide”", y = NULL) +
  theme_x(10) + theme(legend.position = "top")
ggsave(file.path(OUT, "definitions_genocide_rate.png"), p_rate, width = 11.5, height = 6, dpi = 300, bg = "white")

cat("\n== Theme prevalence ==\n"); print(prev %>% mutate(across(where(is.double), ~ round(.x, 3))), width = 200)
cat("\n== Treatment shifts definitions? (joint p by survey × theme) ==\n")
print(trt %>% distinct(survey, theme, joint_p) %>% mutate(joint_p = round(joint_p, 3)) %>%
        pivot_wider(names_from = survey, values_from = joint_p))
cat("\nStated intent → mentions intent:\n"); print(trt %>% filter(theme %in% c("intent", "legal"), str_detect(condition, "States")))
cat("\n== Themes by education (postgrad − HS, pp; joint p) ==\n"); print(educ_p %>% mutate(across(where(is.double), ~ round(.x, 3))))
cat("\n== Education gap before/after controlling for definitional themes ==\n")
print(gap %>% as_tibble() %>% mutate(across(where(is.double), ~ round(.x, 3))), n = Inf)
cat("\n== Stated-intent effect by definition (intent survey, control vs stated) ==\n"); print(int_mod %>% as_tibble() %>% mutate(across(where(is.double), ~ round(.x, 3))))
