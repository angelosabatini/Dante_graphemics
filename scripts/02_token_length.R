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
# 3) Statistical summaries reported in the manuscript
# -------------------------------------------------------------------

spearman_token_length <- suppressWarnings(
  cor.test(
    token_length_by_canto$canto_global,
    token_length_by_canto$mean_token_length,
    method = "spearman",
    exact = FALSE
  )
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
