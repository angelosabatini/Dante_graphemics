# -------------------------------------------------------------------
# Token length summaries and association with apostrophe rate
# -------------------------------------------------------------------

source("R/setup.R")

# -------------------------------------------------------------------
# 0) Load data
# -------------------------------------------------------------------

df_tok <- readRDS("data/Divina_Commedia_tokenized.RdS") %>%
  mutate(n_char = nchar(token))

apo_rate_by_canto <- read.csv("outputs/tables/apo_rate_by_canto.csv")

# -------------------------------------------------------------------
# 1) Token-length summaries by cantica
# -------------------------------------------------------------------

token_length_stats <- df_tok %>%
  group_by(cantica) %>%
  summarise(
    n_tokens = n(),
    total_chars = sum(n_char),
    mean_token_length = mean(n_char),
    .groups = "drop"
  )

# -------------------------------------------------------------------
# 2) Mean token length by canto
# -------------------------------------------------------------------

token_length_by_canto <- df_tok %>%
  group_by(cantica, canto, canto_id) %>%
  summarise(
    mean_token_length = mean(n_char),
    .groups = "drop"
  ) %>%
  arrange(cantica, canto_id) %>%
  mutate(canto_global = row_number())

# -------------------------------------------------------------------
# 3) Mean number of tokens per verse by canto
# -------------------------------------------------------------------

n_verse <- readRDS("data/Divina_Commedia.RdS") %>%
  group_by(cantica, canto, canto_id) %>%
  summarise(
    n_verse = n_distinct(verse_id),
    .groups = "drop"
  )

token_number_by_canto <- df_tok %>%
  group_by(cantica, canto, canto_id) %>%
  summarise(
    token_number = n(),
    .groups = "drop"
  ) %>%
  left_join(
    n_verse,
    by = c("cantica", "canto", "canto_id")
  ) %>%
  arrange(cantica, canto_id) %>%
  mutate(
    canto_global = row_number(),
    mean_token_number = token_number / n_verse
  )

# -------------------------------------------------------------------
# 4) Statistical summaries
# -------------------------------------------------------------------

spearman_token_length <- suppressWarnings(
  cor.test(
    token_length_by_canto$canto_global,
    token_length_by_canto$mean_token_length,
    method = "spearman",
    exact = FALSE
  )
)

spearman_token_number <- suppressWarnings(
  cor.test(
    token_number_by_canto$canto_global,
    token_number_by_canto$mean_token_number,
    method = "spearman",
    exact = FALSE
  )
)

cor.test(
  token_length_by_canto$mean_token_length,
  token_number_by_canto$mean_token_number,
  method = "spearman",
  exact = FALSE
)

token_length_trend <- tibble(
  variable = "mean_token_length",
  rho = unname(spearman_token_length$estimate),
  p_value = spearman_token_length$p.value
)

model_token_length <- lm(
  mean_token_length ~ canto_global,
  data = token_length_by_canto
)

token_length_lm <- tidy(model_token_length, conf.int = TRUE)

token_length_kw <- tibble(
  variable = "mean_token_length",
  p_value = kruskal.test(
    mean_token_length ~ cantica,
    data = token_length_by_canto
  )$p.value
)

token_length_dunn <- token_length_by_canto %>%
  dunn_test(mean_token_length ~ cantica, p.adjust.method = "holm")

token_number_kw <- tibble(
  variable = "mean_token_number",
  p_value = kruskal.test(
    mean_token_number ~ cantica,
    data = token_number_by_canto
  )$p.value
)

token_number_dunn <- token_number_by_canto %>%
  dunn_test(mean_token_number ~ cantica, p.adjust.method = "holm")

token_length_summary <- token_length_by_canto %>%
  group_by(cantica) %>%
  summarise(
    n = n(),
    mean = mean(mean_token_length),
    median = median(mean_token_length),
    sd = sd(mean_token_length),
    IQR = IQR(mean_token_length),
    .groups = "drop"
  )

token_number_summary <- token_number_by_canto %>%
  group_by(cantica) %>%
  summarise(
    n = n(),
    mean = mean(mean_token_number),
    median = median(mean_token_number),
    sd = sd(mean_token_number),
    IQR = IQR(mean_token_number),
    .groups = "drop"
  )


spearman_token_length_apo <- suppressWarnings(
  cor.test(
    token_length_by_canto$mean_token_length,
    apo_rate_by_canto$apostrophe_rate,
    method = "spearman",
    exact = FALSE
  )
)

token_length_apo_correlation <- tibble(
  variable_x = "mean_token_length",
  variable_y = "apostrophe_rate",
  rho = unname(spearman_token_length_apo$estimate),
  p_value = spearman_token_length_apo$p.value
)

# -------------------------------------------------------------------
# 4) Save reproducibility outputs
# -------------------------------------------------------------------

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

write.csv(
  token_length_stats,
  "outputs/tables/token_length_stats_by_cantica.csv",
  row.names = FALSE
)

write.csv(
  token_length_by_canto,
  "outputs/tables/token_length_by_canto.csv",
  row.names = FALSE
)

write.csv(
  token_length_trend,
  "outputs/tables/token_length_spearman_trend.csv",
  row.names = FALSE
)

write.csv(
  token_length_lm,
  "outputs/tables/token_length_linear_model.csv",
  row.names = FALSE
)

write.csv(
  token_length_kw,
  "outputs/tables/token_length_kruskal_wallis.csv",
  row.names = FALSE
)

write.csv(
  token_length_dunn,
  "outputs/tables/token_length_dunn_posthoc.csv",
  row.names = FALSE
)

write.csv(
  token_length_apo_correlation,
  "outputs/tables/token_length_apostrophe_correlation.csv",
  row.names = FALSE
)
