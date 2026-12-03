# =============================================================================
# What real-world events were respondents thinking of? All four surveys.
# Sample: respondents who answered "Yes" to real_world and described the event
# (real_world_describe). Two approaches:
#   (1) Dictionary topics: transparent regex families; a response can hit
#       several topics (e.g., "Israel and Iran"), so shares do not sum to 100.
#   (2) Agnostic check: structural topic model (stm, K = 12, no covariates)
#       on stemmed unigrams; reports top FREX words and topic prevalence.
# Outputs (aggregate only, no respondent text): Figures/event_topics/.
# =============================================================================

ROOT <- r"(C:\Users\danielarnon\Dropbox\My PC (LAPTOP-V9QNAF2J)\Documents\daniel\Universities\Arizona\Research\Genocide Perceptions)"
invisible(capture.output(source(file.path(ROOT, "analysis.R"))))
source(file.path(ROOT, "intent_prep.R")); source(file.path(ROOT, "label_prep.R")); source(file.path(ROOT, "target_prep.R"))
suppressMessages({ library(tidytext); library(stm); library(SnowballC) })
OUT <- file.path(ROOT, "Figures", "event_topics"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

SV_LBL <- c(intent = "Exp 1: Intent", tactic = "Exp 2: Tactic", target = "Exp 3: Target group", label = "Exp 4: Labeling")
pick <- function(df, sv, arm) df %>% transmute(survey = sv, arm = as.character({{arm}}), rw = as.numeric(real_world), txt = real_world_describe)
all <- bind_rows(pick(d %>% filter(!is.na(cond)), "tactic", cond), pick(intent_all, "intent", arm),
                 pick(target_d, "target", arm), pick(label_d, "label", arm)) %>%
  mutate(survey = factor(survey, names(SV_LBL)))
ev <- all %>% filter(rw == 1, !is.na(txt), nchar(trimws(txt)) > 1) %>%
  mutate(id = row_number(), t = str_to_lower(str_replace_all(txt, "[\u2018\u2019]", "'")))

# ---- (1) Dictionary topics ---------------------------------------------------
TOPICS <- list(
  "Israel / Gaza / Palestine" = "israel|isreal|isral|pal[aei]?s?t[aei]+n|gaza|hamas|\\bidf\\b|west bank|netanyahu|zionis|oct(ober|\\.)? ?7|7(th)? (of )?oct",
  "Iran"                      = "\\biran",
  "Russia / Ukraine"          = "ukrain|russia|putin",
  "Holocaust / WWII / Nazis"  = "holoc|halocaust|holocost|hitler|nazi|\\bww ?(2|ii)\\b|world war|\\bjews\\b|germany|auschwitz",
  "Sudan / Darfur"            = "sudan|darfur",
  "Rwanda"                    = "r[ao]w?w?anda|rwandan|tutsi|hutu",
  "Christians / Nigeria"      = "christian|nigeria",
  "Other Africa"              = "congo|\\bdrc\\b|somali|uganda|ethiopia|tigray|eritrea|south africa|boer|\\bafrica",
  "Other Asia (Myanmar, Uyghurs, China, Koreas, Cambodia)" = "myanmar|burma|rohing|uyghur|uighur|china|chinese|korea|cambodia|khmer",
  "Other Middle East (Syria, Iraq, Lebanon, Yemen, Kurds, Afghanistan)" = "syria|iraq|lebanon|yemen|kurd|afghan|isis|islamic state",
  "Historical: Armenia, Balkans, Native Americans, slavery" = "armenia|bosnia|serb|kosovo|srebrenica|yugoslav|native american|indigenous|trail of tears|slavery|\\bslaves?\\b|turkey|ottoman",
  "US domestic: ICE, immigration, protests, Trump" = "\\bice\\b|immigra|deport|protest|riot|trump|national guard|minneapolis|chicago|los angeles|the us\\b|u\\.s\\.|\\busa\\b|united states|\\bamerica\\b|our country",
  "Haiti / Latin America"     = "haiti|venezuel|cuba|mexic|colombia|guatemala"
)
for (nm in names(TOPICS)) ev[[nm]] <- as.integer(str_detect(ev$t, regex(TOPICS[[nm]])))
TN <- names(TOPICS)
ev <- ev %>% mutate(n_topics = rowSums(across(all_of(TN))), `Unclassified / generic` = as.integer(n_topics == 0))
TN2 <- c(TN, "Unclassified / generic")

long <- ev %>% pivot_longer(all_of(TN2), names_to = "topic", values_to = "hit")
overall <- long %>% group_by(topic) %>% summarise(n = sum(hit), share = mean(hit), .groups = "drop") %>% arrange(desc(share))
bysv <- long %>% group_by(survey, topic) %>% summarise(n = sum(hit), N = n(), share = mean(hit), .groups = "drop")
byarm <- long %>% group_by(survey, arm, topic) %>% summarise(n = sum(hit), N = n(), share = mean(hit), .groups = "drop")
write_csv(overall, file.path(OUT, "dict_topic_shares_overall.csv"))
write_csv(bysv, file.path(OUT, "dict_topic_shares_by_survey.csv"))
write_csv(byarm, file.path(OUT, "dict_topic_shares_by_arm.csv"))
recall <- all %>% group_by(survey) %>% summarise(N = n(), named_event = sum(rw == 1 & !is.na(txt) & nchar(trimws(txt)) > 1), share = named_event / N)
write_csv(recall, file.path(OUT, "event_recall_by_survey.csv"))

# Does treatment shift what people think of? Chi-square of arm × topic per survey
arm_tests <- long %>% group_by(survey, topic) %>% filter(sum(hit) >= 20) %>%
  summarise(p = suppressWarnings(chisq.test(table(arm, hit))$p.value), .groups = "drop") %>%
  mutate(q = p.adjust(p, "BH"))
write_csv(arm_tests, file.path(OUT, "dict_topic_by_arm_tests.csv"))

topic_order <- overall$topic
wrap <- function(x) str_wrap(x, 34)
p1 <- ggplot(overall, aes(share, factor(wrap(topic), rev(wrap(topic_order))))) +
  geom_col(fill = "#4a6fa5", width = .7) +
  geom_text(aes(label = sprintf("%.0f%%  (n=%d)", 100 * share, n)), hjust = -.08, size = 3.2) +
  scale_x_continuous(labels = scales::percent, expand = expansion(c(0, .25))) +
  labs(x = "Share of event descriptions mentioning the topic", y = NULL,
       title = "What event were respondents thinking of?",
       subtitle = sprintf("All four surveys pooled; %s respondents who named a real-world event.\nA response can mention several topics, so shares sum to more than 100%%.", format(nrow(ev), big.mark = ","))) +
  theme_minimal(base_size = 11) + theme(panel.grid.major.y = element_blank(), plot.title.position = "plot")
ggsave(file.path(OUT, "fig_event_topics_overall.png"), p1, width = 9, height = 6.5, dpi = 200, bg = "white")

p2 <- bysv %>% mutate(topic = factor(wrap(topic), rev(wrap(topic_order))), survey = factor(SV_LBL[as.character(survey)], SV_LBL)) %>%
  ggplot(aes(share, topic, fill = survey)) + geom_col(position = position_dodge(.8), width = .75) +
  scale_fill_manual(values = c("#4a6fa5", "#c8763a", "#8a6bb0", "#5a9a6e"), name = NULL) +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "Share of event descriptions", y = NULL, title = "Event topics by survey",
       subtitle = "Exp 2 fielded June 2026; Exps 1, 3 and 4 fielded November 2026") +
  theme_minimal(base_size = 11) + theme(panel.grid.major.y = element_blank(), legend.position = "top", plot.title.position = "plot")
ggsave(file.path(OUT, "fig_event_topics_by_survey.png"), p2, width = 9, height = 9, dpi = 200, bg = "white")

# Co-occurrence: which topics are named together
co <- crossprod(as.matrix(ev[TN])); diag(co) <- NA
co_long <- as_tibble(co, rownames = "a") %>% pivot_longer(-a, names_to = "b", values_to = "n") %>% filter(!is.na(n), a < b, n >= 10) %>% arrange(desc(n))
write_csv(co_long, file.path(OUT, "dict_topic_cooccurrence.csv"))

# ---- (2) Agnostic STM ----------------------------------------------------------
STOP_X <- c("people", "thinking", "think", "situation", "happening", "current", "currently", "world", "events", "event",
            "country", "countries", "going", "mind", "similar", "remind", "reminded", "reminds", "real", "life", "news",
            "genocide", "genocides", "war", "wars", "conflict", "conflicts")
toks <- ev %>% select(id, t) %>% unnest_tokens(word, t) %>%
  mutate(word = str_remove(word, "'s$")) %>%
  filter(str_detect(word, "^[a-z]+$"), !word %in% stop_words$word, !word %in% STOP_X) %>%
  mutate(stem = wordStem(word, "en"))
# readable label for each stem = its most common surface form
stem_lbl <- toks %>% count(stem, word) %>% group_by(stem) %>% slice_max(n, n = 1, with_ties = FALSE) %>% select(stem, word) %>% deframe()
dfm <- toks %>% count(id, stem) %>% group_by(stem) %>% filter(n_distinct(id) >= 5) %>% ungroup() %>% cast_sparse(id, stem, n)
docs_meta <- ev %>% filter(id %in% as.integer(rownames(dfm))) %>% arrange(match(id, as.integer(rownames(dfm))))
K <- 12
fit <- stm(dfm, K = K, init.type = "Spectral", seed = 20261203, verbose = FALSE)
lab <- labelTopics(fit, n = 8)
frex <- apply(lab$frex, 1, function(r) paste(stem_lbl[r], collapse = ", "))
prob <- apply(lab$prob, 1, function(r) paste(stem_lbl[r], collapse = ", "))
theta <- fit$theta
stm_tab <- tibble(topic = paste0("T", 1:K), prevalence = colMeans(theta), frex = frex, highest_prob = prob,
                  modal_share = tabulate(max.col(theta), K) / nrow(theta)) %>% arrange(desc(prevalence))
# Which dictionary topic dominates each STM topic (among docs where it is modal)
modal <- max.col(theta)
dict_match <- map_chr(1:K, function(k) {
  sub <- docs_meta[modal == k, TN2]; if (!nrow(sub)) return(NA_character_)
  s <- sort(colMeans(sub), decreasing = TRUE)[1:2]; paste0(names(s), " (", round(100 * s), "%)", collapse = "; ")
})
stm_tab <- stm_tab %>% left_join(tibble(topic = paste0("T", 1:K), dict_overlap = dict_match), by = "topic")
write_csv(stm_tab, file.path(OUT, "stm_topics_k12.csv"))
stm_sv <- as_tibble(theta, .name_repair = ~ paste0("T", 1:K)) %>% mutate(survey = docs_meta$survey) %>%
  pivot_longer(-survey, names_to = "topic", values_to = "theta") %>% group_by(survey, topic) %>% summarise(prevalence = mean(theta), .groups = "drop")
write_csv(stm_sv, file.path(OUT, "stm_prevalence_by_survey.csv"))

p3 <- stm_tab %>% mutate(lbl = paste0(topic, ": ", str_trunc(highest_prob, 62)), lbl = factor(lbl, rev(lbl))) %>%
  ggplot(aes(prevalence, lbl)) + geom_col(fill = "#7a8a99", width = .7) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * prevalence)), hjust = -.15, size = 3.2) +
  scale_x_continuous(labels = scales::percent, expand = expansion(c(0, .15))) +
  labs(x = "Mean topic proportion", y = NULL, title = "Agnostic topic model (STM, K = 12)",
       subtitle = "Labels are each topic's highest-probability words; no dictionary input. FREX words in stm_topics_k12.csv") +
  theme_minimal(base_size = 10.5) + theme(panel.grid.major.y = element_blank(), plot.title.position = "plot")
ggsave(file.path(OUT, "fig_stm_topics.png"), p3, width = 10, height = 6, dpi = 200, bg = "white")

r3 <- function(x) mutate(x, across(where(is.double), ~ round(.x, 3)))
cat("\n== Event recall ==\n"); print(r3(recall))
cat("\n== Dictionary topics, pooled ==\n"); print(r3(overall), n = 20)
cat("\n== By survey (share) ==\n"); print(bysv %>% select(survey, topic, share) %>% mutate(share = round(100 * share)) %>% pivot_wider(names_from = survey, values_from = share) %>% arrange(match(topic, topic_order)), n = 20, width = 200)
cat("\n== Arm x topic tests (q < .10) ==\n"); print(r3(arm_tests %>% filter(q < .1)))
cat("\n== Co-occurrence (top) ==\n"); print(head(co_long, 8))
cat("\n== Responses hitting 2+ topics:", round(mean(ev$n_topics >= 2), 3), "\n")
cat("\n== STM ==\n"); print(stm_tab %>% mutate(prevalence = round(prevalence, 3)) %>% select(topic, prevalence, frex, dict_overlap), n = 12, width = 250)
