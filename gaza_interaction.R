# =============================================================================
# Treatment × Gaza-mention interaction on genocide classification, both surveys
# gaza = 1 if the respondent was thinking of a real-world event and named
# Israel / Gaza / Hamas / Palestine (broadly construed, incl. misspellings);
# 0 for everyone else (other event, no event, not sure).
# Model: genocide_binary ~ treatment * gaza (OLS, HC2). Intent adds failed_recall.
# =============================================================================

ROOT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions)"
source(file.path(ROOT, "analysis.R"))      # Exp 2 (tactic): d, cond
source(file.path(ROOT, "intent_prep.R"))   # Exp 1 (intent): intent_all, arm
source(file.path(ROOT, "label_prep.R"))    # Exp 4 (labeling): label_d, arm
source(file.path(ROOT, "target_prep.R"))   # Exp 3 (target group): target_d, arm
suppressMessages({ library(estimatr); library(broom) })

GAZA_RX <- regex(paste(
  "israel", "isreal", "isral", "pal[aei]?s?t[aei]+n", "gaza", "hamas", "\\bidf\\b",
  "west bank", "netanyahu", "zionis", "oct(ober|\\.)? ?7", "7(th)? (of )?oct",
  sep = "|"), ignore_case = TRUE)

code_gaza <- function(df) {
  df %>% mutate(
    real_world_yes = as.integer(as.numeric(real_world) == 1),
    gaza = as.integer(real_world_yes == 1 & str_detect(coalesce(real_world_describe, ""), GAZA_RX)),
    gaza_f = factor(gaza, 0:1, c("Did not think of Israel/Gaza", "Thought of Israel/Gaza"))
  )
}

run_gaza <- function(df, tr, extra = NULL, survey) {
  df <- df %>% filter(!is.na(.data[[tr]]), !is.na(genocide_binary))
  rhs <- paste(c(paste0(tr, " * gaza_f"), extra), collapse = " + ")
  fit <- lm_robust(as.formula(paste("genocide_binary ~", rhs)), data = df, se_type = "HC2")

  grid <- expand_grid(!!tr := factor(levels(df[[tr]]), levels(df[[tr]])), gaza_f = factor(levels(df$gaza_f), levels(df$gaza_f)))
  for (v in extra) grid[[v]] <- mean(df[[v]], na.rm = TRUE)
  pr <- predict(fit, newdata = grid, interval = "confidence", se.fit = TRUE)
  preds <- grid %>% mutate(fit = pr$fit[, "fit"], lwr = pr$fit[, "lwr"], upr = pr$fit[, "upr"]) %>%
    rename(condition = all_of(tr)) %>%
    left_join(df %>% count(condition = .data[[tr]], gaza_f, name = "n"), by = c("condition", "gaza_f")) %>%
    mutate(survey = survey, .before = 1)

  # Treatment effect within each Gaza group, and the difference (interaction term)
  simple <- map_dfr(levels(df$gaza_f), function(g) {
    sub <- filter(df, gaza_f == g)
    f <- lm_robust(as.formula(paste("genocide_binary ~", paste(c(tr, extra), collapse = " + "))), data = sub, se_type = "HC2")
    tidy(f) %>% filter(str_starts(term, tr)) %>% mutate(condition = str_remove(term, paste0("^", tr)), group = g)
  })
  inter <- tidy(fit) %>% filter(str_detect(term, ":gaza_f")) %>%
    mutate(condition = str_remove(str_remove(term, paste0("^", tr)), ":gaza_f.*$"), group = "Difference (interaction)")
  main_gaza <- tidy(fit) %>% filter(term == "gaza_fThought of Israel/Gaza")

  effects <- bind_rows(simple, inter) %>%
    select(group, condition, estimate, std.error, p.value, conf.low, conf.high) %>%
    mutate(survey = survey, .before = 1)

  summ <- tibble(survey = survey, n = nrow(df), n_gaza = sum(df$gaza), share_gaza = mean(df$gaza),
                 n_real_world = sum(df$real_world_yes, na.rm = TRUE),
                 share_gaza_of_real_world = sum(df$gaza) / sum(df$real_world_yes, na.rm = TRUE),
                 gaza_main_est = main_gaza$estimate, gaza_main_p = main_gaza$p.value,
                 joint_interaction_p = {
                   fr <- lm_robust(as.formula(paste("genocide_binary ~", paste(c(tr, "gaza_f", extra), collapse = " + "))),
                                   data = df, se_type = "HC2")
                   k <- which(str_detect(names(coef(fit)), ":gaza_f"))
                   b <- coef(fit)[k]; V <- vcov(fit)[k, k]
                   pchisq(as.numeric(t(b) %*% solve(V) %*% b), length(k), lower.tail = FALSE)
                 })
  list(preds = preds, effects = effects, summary = summ)
}

tactic <- run_gaza(code_gaza(d), "cond", survey = "tactic")
intentg <- run_gaza(code_gaza(intent_all), "arm", extra = "failed_recall", survey = "intent")
labelg  <- run_gaza(code_gaza(label_d), "arm", survey = "label")
targetg <- run_gaza(code_gaza(target_d), "arm", extra = "failed_recall", survey = "target")

OUT <- file.path(ROOT, "Figures")
write_csv(bind_rows(tactic$preds, intentg$preds, labelg$preds, targetg$preds), file.path(OUT, "gaza_interaction_preds.csv"))
write_csv(bind_rows(tactic$effects, intentg$effects, labelg$effects, targetg$effects), file.path(OUT, "gaza_interaction_effects.csv"))
write_csv(bind_rows(tactic$summary, intentg$summary, labelg$summary, targetg$summary), file.path(OUT, "gaza_interaction_summary.csv"))

cat("\n== Gaza coding summary ==\n"); print(bind_rows(tactic$summary, intentg$summary, labelg$summary, targetg$summary), width = 200)
cat("\n== Predicted Pr(genocide) ==\n")
print(bind_rows(tactic$preds, intentg$preds, labelg$preds, targetg$preds) %>% mutate(across(c(fit, lwr, upr), ~ round(.x, 3))), n = Inf, width = 200)
cat("\n== Treatment effects by Gaza group and interaction ==\n")
print(bind_rows(tactic$effects, intentg$effects, labelg$effects, targetg$effects) %>% as_tibble() %>% mutate(across(where(is.double), ~ round(.x, 3))), n = Inf, width = 200)

# =============================================================================
# Balance: does treatment shift the (post-treatment) moderator?
# =============================================================================
bal_gz <- map_dfr(list(tactic = code_gaza(d) %>% mutate(arm_v = cond), intent = code_gaza(intent_all) %>% mutate(arm_v = arm),
                       label = code_gaza(label_d) %>% mutate(arm_v = arm), target = code_gaza(target_d) %>% mutate(arm_v = arm)),
  function(x) tibble(p_real_world_by_arm = chisq.test(table(x$arm_v, x$real_world_yes))$p.value,
                     p_gaza_by_arm = chisq.test(table(x$arm_v, x$gaza))$p.value,
                     min_gaza_share = min(tapply(x$gaza, x$arm_v, mean)), max_gaza_share = max(tapply(x$gaza, x$arm_v, mean))),
  .id = "survey")
write_csv(bal_gz, file.path(OUT, "gaza_moderator_balance.csv"))
cat("\n== Does treatment shift event recall / Gaza mentions? ==\n"); print(bal_gz)

# =============================================================================
# Stance of Gaza/Israel mentions (dictionary; validate with the hand-coding sample)
# =============================================================================
ISR_PERP <- regex(paste("genocide (in|of|on|against|toward|towards)? ?(the )?(gaza|palestin)", "gaza genocide", "palestinian genocide",
                        "israel(i|'s|s)? (is |are |has |have |was |were )?(genocid|kill|bomb|attack|starv|occup|apartheid|invad|colon|destroy|slaughter|murder|ethnic)",
                        "free palestine", "starv", "occupation", "apartheid", "netanyahu", "zionis", "idf",
                        sep = "|"), ignore_case = TRUE)
HAMAS_FR <- regex("hamas (attack|terror|massacre|kill|invad|did)|october 7|oct[.]? ?7|7(th)? (of )?oct|hostage|terroris|israel('s)? (right|defen)",
                  ignore_case = TRUE)
code_stance <- function(df) code_gaza(df) %>% mutate(
  txt = coalesce(real_world_describe, ""),
  stance = case_when(gaza == 0 ~ "No Israel/Gaza mention",
                     str_detect(txt, HAMAS_FR) & !str_detect(txt, ISR_PERP) ~ "Hamas / Oct 7 framing",
                     str_detect(txt, ISR_PERP) ~ "Israel as perpetrator",
                     TRUE ~ "Neutral / unclear"),
  stance = factor(stance, c("No Israel/Gaza mention", "Israel as perpetrator", "Neutral / unclear", "Hamas / Oct 7 framing")))
st_t <- code_stance(d); st_i <- code_stance(intent_all); st_l <- code_stance(label_d); st_g <- code_stance(target_d)
stance_tab <- bind_rows(st_t %>% count(stance) %>% mutate(survey = "tactic"), st_i %>% count(stance) %>% mutate(survey = "intent"),
                        st_l %>% count(stance) %>% mutate(survey = "label"), st_g %>% count(stance) %>% mutate(survey = "target")) %>%
  group_by(survey) %>% mutate(share = n / sum(n)) %>% ungroup()
write_csv(stance_tab, file.path(OUT, "gaza_stance_counts.csv"))

stance_model <- function(df, tr, extra = NULL, survey) {
  df <- df %>% filter(!is.na(.data[[tr]]), !is.na(genocide_binary)) %>%
    mutate(stance3 = fct_collapse(stance, "Other Israel/Gaza mention" = c("Neutral / unclear", "Hamas / Oct 7 framing")))
  fit <- lm_robust(as.formula(paste("genocide_binary ~", paste(c(paste0(tr, " * stance3"), extra), collapse = " + "))),
                   data = df, se_type = "HC2")
  k <- grep(paste0("^", tr, ".*:stance3"), names(coef(fit))); k <- k[!is.na(coef(fit)[k])]
  b <- coef(fit)[k]; V <- vcov(fit)[k, k]
  by_grp <- map_dfr(levels(df$stance3), function(g) {
    s <- filter(df, stance3 == g)
    tibble(survey = survey, stance = g, n = nrow(s), control_rate = mean(s$genocide_binary[s[[tr]] == levels(s[[tr]])[1]]),
           overall_rate = mean(s$genocide_binary))
  })
  mc <- min(table(df[[tr]], df$stance3))
  # Too few respondents per arm in a stance group makes the HC2 Wald test unreliable
  jp <- if (mc >= 15) pchisq(as.numeric(t(b) %*% solve(V, b)), length(k), lower.tail = FALSE) else NA_real_
  by_grp %>% mutate(min_cell = mc, joint_interaction_p = jp)
}
stance_res <- bind_rows(stance_model(st_t, "cond", survey = "tactic"),
                        stance_model(st_i, "arm", extra = "failed_recall", survey = "intent"),
                        stance_model(st_l, "arm", survey = "label"),
                        stance_model(st_g, "arm", extra = "failed_recall", survey = "target"))
write_csv(stance_res, file.path(OUT, "gaza_stance_interaction.csv"))
cat("\n== Stance of Israel/Gaza mentions ==\n"); print(stance_tab %>% mutate(share = round(share, 3)), n = Inf)
cat("\n== Genocide rate by stance; joint treatment × stance test ==\n"); print(stance_res %>% mutate(across(where(is.double), ~ round(.x, 3))))

# Hand-coding sample for the Gaza dummy and stance (respondent text → git-ignored Data/)
VALDIR <- file.path(ROOT, "Data", "validation"); dir.create(VALDIR, showWarnings = FALSE, recursive = TRUE)
set.seed(20261123)
bind_rows(st_t %>% mutate(survey = "tactic"), st_i %>% mutate(survey = "intent"), st_l %>% mutate(survey = "label"), st_g %>% mutate(survey = "target")) %>%
  filter(real_world_yes == 1, nchar(txt) > 0) %>% group_by(stance) %>% slice_sample(n = 40) %>% ungroup() %>%
  transmute(survey, text = txt, dict_gaza = gaza, dict_stance = stance, hand_gaza = NA_integer_, hand_stance = NA_character_) %>%
  write_csv(file.path(VALDIR, "gaza_stance_validation_sample.csv"))
