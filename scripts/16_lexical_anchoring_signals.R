source("R/setup.R")

top <- readRDS("outputs/data/top_terms_full_long.Rds")

top_terms <- top %>%
  transmute(
    word = str_to_lower(term),
    cantica_top = cantica,
    source,
    rank_glmnet,
    rank_spls
  ) %>%
  distinct()

df_trigrams <- readRDS("outputs/data/trigrams_by_canto_short.Rds")

probes <- readRDS("outputs/data/graphemic_probes.Rds") %>%
  filter(match == "yes")

selected_patterns <- probes %>%
  transmute(
    pattern_str = probe,
    trigram = type,
    group
  )

df_trigrams2 <- df_trigrams %>%
  filter(pattern_str %in% selected_patterns$pattern_str) %>%
  left_join(selected_patterns, by = "pattern_str") %>%
  mutate(
    context = str_to_lower(context),
    is_single_word = str_detect(context, "^[[:alpha:]àèéìòùëï]+$")
  )

df_single <- df_trigrams2 %>%
  filter(is_single_word) %>%
  rename(word = context) %>%
  inner_join(top_terms, by = "word") %>%
  filter(cantica == cantica_top)

df_tokens <- readRDS("data/Divina_Commedia_tokenized.RdS")

word_freq <- df_tokens %>%
  mutate(word = str_to_lower(token)) %>%
  filter(
    word %in% top_terms$word,
    str_detect(word, "^\\p{L}+$"),
    str_length(word) >= 3
  ) %>%
  count(word, cantica, name = "n") %>%
  group_by(word) %>%
  mutate(freq_cantica = n / sum(n)) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  rename(
    cantica_real = cantica,
    n_total = n
  )

pattern_freq <- df_single %>%
  count(word, pattern_str, name = "n_pattern")

signal_words <- pattern_freq %>%
  left_join(word_freq, by = "word") %>%
  mutate(signal_score = n_pattern * freq_cantica) %>%
  arrange(desc(signal_score))

signal_plot <- signal_words %>%
  filter(
    freq_cantica >= 0,
    n_pattern >= 1
  ) %>%
  group_by(word) %>%
  mutate(max_score = max(signal_score)) %>%
  filter(signal_score == max_score) %>%
  summarise(
    n_probes = n(),
    cantica_real = first(cantica_real),
    signal_score = first(max_score) * (1 + 0.1 * (n_probes - 1)),
    pattern_str = paste(sort(unique(pattern_str)), collapse = "/"),
    .groups = "drop"
  ) %>%
  mutate(
    word = case_when(
      word == "virgilio" ~ "Virgilio",
      word == "cristo" ~ "Cristo",
      word == "bëatrice" ~ "Bëatrice",
      word == "beatrice" ~ "Beatrice",
      word == "pietro" ~ "Pietro",
      TRUE ~ word
    ),
    cantica_real = factor(
      cantica_real,
      levels = c("Inferno", "Purgatorio", "Paradiso")
    )
  )

p_score <- ggplot(
  signal_plot,
  aes(
    x = signal_score,
    y = reorder(word, signal_score),
    colour = cantica_real
  )
) +
  scale_color_manual(
    values = c(
      "Inferno" = "#d73027",
      "Purgatorio" = "#fdae01",
      "Paradiso" = "#56B4E9"
    ),
    guide = "none"
  ) +
  geom_segment(
    aes(x = 0, xend = signal_score, y = word, yend = word),
    linewidth = 0.6,
    show.legend = FALSE
  ) +
  geom_point(size = 3) +
  geom_text(
    aes(label = pattern_str),
    vjust = -1.0,
    size = 3,
    show.legend = FALSE
  ) +
  facet_wrap(~ cantica_real, scales = "free_y") +
  labs(
    x = "Signal score",
    y = NULL
  ) +
  coord_cartesian(xlim = c(0, 80), clip = "off") +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    axis.line = element_line(colour = "black", linewidth = 0.4),
    axis.ticks = element_line(colour = "black", linewidth = 0.3),
    axis.title.x = element_text(margin = margin(t = 10))
  )

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = "figures/Fig_8.png",
  plot = p_score,
  width = 7,
  height = 4,
  dpi = 300,
  bg = "white"
)

probes_anchored <- signal_words %>%
  filter(
    freq_cantica >= 0.4,
    n_pattern >= 5,
    signal_score >= 0
  ) %>%
  distinct(pattern_str)

probe_status <- probes %>%
  transmute(
    pattern_str = probe,
    group
  ) %>%
  mutate(
    anchored = pattern_str %in% probes_anchored$pattern_str
  )

anchoring_summary <- probe_status %>%
  group_by(group) %>%
  summarise(
    n_total = n(),
    n_anchored = sum(anchored),
    perc_anchored = n_anchored / n_total,
    .groups = "drop"
  )

anchoring_table <- probe_status %>%
  count(group, anchored) %>%
  pivot_wider(
    names_from = anchored,
    values_from = n,
    values_fill = 0
  )

mat <- as.matrix(anchoring_table[, c("FALSE", "TRUE")])
rownames(mat) <- anchoring_table$group

fisher_out <- fisher.test(mat)

fisher_summary <- tibble(
  test = "Fisher exact test",
  p_value = fisher_out$p.value,
  odds_ratio = unname(fisher_out$estimate)
)

saveRDS(signal_plot, "outputs/data/lexical_anchoring_signal_plot.Rds")

write.csv(
  signal_words,
  "outputs/tables/lexical_anchoring_signal_words.csv",
  row.names = FALSE
)

write.csv(
  signal_plot,
  "outputs/tables/lexical_anchoring_signal_plot.csv",
  row.names = FALSE
)

write.csv(
  anchoring_summary,
  "outputs/tables/lexical_anchoring_summary.csv",
  row.names = FALSE
)

write.csv(
  probe_status,
  "outputs/tables/lexical_anchoring_probe_status.csv",
  row.names = FALSE
)

write.csv(
  fisher_summary,
  "outputs/tables/lexical_anchoring_fisher_test.csv",
  row.names = FALSE
)