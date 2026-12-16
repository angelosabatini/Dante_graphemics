# -------------------------------------------------------------------
# Markov modelling and memory-depth summaries
# -------------------------------------------------------------------

source("R/setup.R")
source("R/vc_encode.R")
source("R/analyze_vc_sequence.R")

# -------------------------------------------------------------------
# 0) Load data
# -------------------------------------------------------------------

df_tok <- readRDS("data/Divina_Commedia_tokenized.RdS") %>%
  mutate(
    token_clean = stringi::stri_trans_general(token, "NFC"),
    n_chars = nchar(token_clean)
  )

cantica_levels <- c("Inferno", "Purgatorio", "Paradiso")

vowels_lat <- c(
  "a", "à", "á", "â", "ä",
  "e", "è", "é", "ê", "ë",
  "i", "ì", "í", "î", "ï",
  "o", "ò", "ó", "ô", "ö",
  "u", "ù", "ú", "û", "ü"
)

consonants_lat <- c(
  "b", "c", "d", "f", "g", "h", "j", "k", "l", "m", "n",
  "p", "q", "r", "s", "t", "v", "w", "x", "y", "z"
)

# -------------------------------------------------------------------
# 1) Alphabetic character counts by canto
# -------------------------------------------------------------------

text_by_canto <- df_tok %>%
  mutate(cantica = factor(cantica, levels = cantica_levels)) %>%
  group_by(cantica, canto, canto_id) %>%
  summarise(
    text = stringr::str_c(token_clean, collapse = ""),
    n_char = nchar(text),
    .groups = "drop"
  ) %>%
  arrange(cantica, canto_id) %>%
  mutate(canto_global = row_number())

char_per_canto <- text_by_canto %>%
  transmute(
    cantica,
    canto,
    canto_id,
    canto_global,
    char_per_canto = n_char
  )

char_per_canto_summary <- char_per_canto %>%
  summarise(
    mean = mean(char_per_canto),
    min = min(char_per_canto),
    max = max(char_per_canto),
    sd = sd(char_per_canto),
    cv = sd / mean
  )

# Figure 3
p_fig_3 <- ggplot(char_per_canto, aes(char_per_canto)) +
  geom_histogram(bins = 12, fill = "steelblue", color = "white") +
  coord_cartesian(xlim = c(3200, 4800)) +
  labs(
    x = "Number of alphabetic characters per canto",
    y = "Count"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black")
  )

ggsave(
  filename = "figures/Fig_3.png",
  plot = p_fig_3,
  width = 7,
  height = 4,
  dpi = 300
)

# -------------------------------------------------------------------
# 2) V/C encoding and four-state Markov analysis by canto
# -------------------------------------------------------------------

df_vc_canto <- text_by_canto %>%
  mutate(
    vc = purrr::map(
      text,
      ~ vc_encode(
        .x,
        vowels_lat,
        consonants_lat,
        exclude_chars = NULL,
        preserve_case = FALSE
      )
    ),
    n_vc = purrr::map_int(vc, length)
  )

df_vc_canto <- df_vc_canto %>%
  mutate(
    params = purrr::map(
      vc,
      ~ analyze_vc_sequence(
        .x,
        window_sizes = length(.x),
        source = "Empirical"
      )
    )
  )

df_series <- df_vc_canto %>%
  transmute(
    cantica,
    canto,
    canto_id,
    canto_global,
    text,
    n_char,
    n = n_vc,
    md_simple = 1 - purrr::map_dbl(params, ~ .x$cf_simple),
    md_fourstate = 1 - purrr::map_dbl(params, ~ .x$cf_complex),
    p_stationary = purrr::map_dbl(params, ~ .x$p_stationary),
    p_0 = purrr::map_dbl(params, ~ .x$p_0),
    p_1 = purrr::map_dbl(params, ~ .x$p_1),
    p_00 = purrr::map_dbl(params, ~ .x$p_00),
    p_01 = purrr::map_dbl(params, ~ .x$p_01),
    p_10 = purrr::map_dbl(params, ~ .x$p_10),
    p_11 = purrr::map_dbl(params, ~ .x$p_11)
  )

# -------------------------------------------------------------------
# 3) Figure 4: memory depth by cantica
# -------------------------------------------------------------------

p_fig_4 <- ggplot(
  df_series,
  aes(x = cantica, y = md_fourstate, colour = cantica)
) +
  geom_boxplot(width = 0.6, fill = NA, outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.6) +
  scale_colour_manual(
    values = c(
      "Inferno" = "#d73027",
      "Purgatorio" = "#fdae01",
      "Paradiso" = "#56B4E9"
     )
  ) +
  coord_cartesian(ylim = c(0.76, 0.82)) +
  labs(
    x = "Cantica",
    y = "Memory depth"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.title.x = element_text(margin = margin(t = 10)),
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    legend.position = "none"
  )

ggsave(
  filename = "figures/Fig_4.png",
  plot = p_fig_4,
  width = 7,
  height = 4,
  dpi = 300
)

# -------------------------------------------------------------------
# 4) Statistical summaries reported in the manuscript
# -------------------------------------------------------------------

md_simple_lm <- broom::tidy(
  lm(md_simple ~ canto_global, data = df_series),
  conf.int = TRUE
)

md_fourstate_lm <- broom::tidy(
  lm(md_fourstate ~ canto_global, data = df_series),
  conf.int = TRUE
)

spearman_md_simple <- suppressWarnings(
  cor.test(
    df_series$canto_global,
    df_series$md_simple,
    method = "spearman",
    exact = FALSE
  )
)

spearman_md_fourstate <- suppressWarnings(
  cor.test(
    df_series$canto_global,
    df_series$md_fourstate,
    method = "spearman",
    exact = FALSE
  )
)

md_spearman <- tibble(
  variable = c("md_simple", "md_fourstate"),
  rho = c(
    unname(spearman_md_simple$estimate),
    unname(spearman_md_fourstate$estimate)
  ),
  p_value = c(
    spearman_md_simple$p.value,
    spearman_md_fourstate$p.value
  )
)

md_kw <- tibble(
  variable = c("md_simple", "md_fourstate"),
  p_value = c(
    kruskal.test(md_simple ~ cantica, data = df_series)$p.value,
    kruskal.test(md_fourstate ~ cantica, data = df_series)$p.value
  )
)

md_simple_dunn <- df_series %>%
  rstatix::dunn_test(md_simple ~ cantica, p.adjust.method = "holm")

md_fourstate_dunn <- df_series %>%
  rstatix::dunn_test(md_fourstate ~ cantica, p.adjust.method = "holm")

# -------------------------------------------------------------------
# 5) Save reproducibility outputs
# -------------------------------------------------------------------

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/data", recursive = TRUE, showWarnings = FALSE)

write.csv(
  char_per_canto,
  "outputs/tables/char_per_canto.csv",
  row.names = FALSE
)

write.csv(
  char_per_canto_summary,
  "outputs/tables/char_per_canto_summary.csv",
  row.names = FALSE
)

write.csv(
  df_series,
  "outputs/tables/markov_series_by_canto.csv",
  row.names = FALSE
)

saveRDS(
  df_series,
  "outputs/data/markov_series_by_canto.Rds"
)

write.csv(
  md_simple_lm,
  "outputs/tables/md_simple_linear_model.csv",
  row.names = FALSE
)

write.csv(
  md_fourstate_lm,
  "outputs/tables/md_fourstate_linear_model.csv",
  row.names = FALSE
)

write.csv(
  md_spearman,
  "outputs/tables/md_spearman_trends.csv",
  row.names = FALSE
)

write.csv(
  md_kw,
  "outputs/tables/md_kruskal_wallis.csv",
  row.names = FALSE
)

write.csv(
  md_simple_dunn,
  "outputs/tables/md_simple_dunn_posthoc.csv",
  row.names = FALSE
)

write.csv(
  md_fourstate_dunn,
  "outputs/tables/md_fourstate_dunn_posthoc.csv",
  row.names = FALSE
)
