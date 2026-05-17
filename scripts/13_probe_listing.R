# ------------------------------------------------------------------------------
# Probe listing from V/C trigram occurrences
# ------------------------------------------------------------------------------
#
# Description:
#   Identifies candidate graphemic probes from V/C trigram occurrences using
#   frequency filtering and Spearman trend tests across cantos.
#
# Input:
#   - outputs/data/trigrams_by_canto_short.Rds
#
# Output:
#   - outputs/data/graphemic_probes.Rds
#   - outputs/tables/graphemic_probes.csv
# ------------------------------------------------------------------------------

source("R/setup.R")
source("R/helper.R")

# ------------------------------------------------------------------------------
# 0) Load trigram data generated in 06_trigram_extraction.R
# ------------------------------------------------------------------------------

df_trigrams <- readRDS("outputs/data/trigrams_by_canto_short.Rds") %>%
  mutate(block_id = canto_global)

# ------------------------------------------------------------------------------
# 1) Build trigram visual summary
# ------------------------------------------------------------------------------

trigrams <- trigram_visualizer(
  df_trigrams,
  min_n = 2,
  top_n = 15,
  top_trigrams = NULL,
  return_data = TRUE
)

patterns <- unique(trigrams$data$pattern_str)

# ------------------------------------------------------------------------------
# 2) Analyze pattern trends across cantos
# ------------------------------------------------------------------------------

trend_results <- purrr::map_dfr(
  patterns,
  function(pattern_i) {
    stats_i <- analyze_trigram_trend(
      trigrams$data,
      pattern_i
    )

    tibble(
      probe = pattern_i,
      p_value = stats_i$stats$p_value,
      slope = stats_i$stats$Estimate
    )
  }
)

# ------------------------------------------------------------------------------
# 3) Add V/C type and expected-direction match
# ------------------------------------------------------------------------------

probe_summary <- trend_results %>%
  filter(p_value < 0.1) %>%
  mutate(
    type = purrr::map_chr(
      probe,
      ~ unique(trigrams$data$trigram[trigrams$data$pattern_str == .x])[1]
    ),
    match = case_when(
      type %in% c("CCC", "VVV", "VCC", "CVV") & slope < 0 ~ "yes",
      type %in% c("CCC", "VVV", "VCC", "CVV") & slope >= 0 ~ "no",
      type %in% c("CCV", "VVC", "VCV", "CVC") & slope > 0 ~ "yes",
      type %in% c("CCV", "VVC", "VCV", "CVC") & slope <= 0 ~ "no",
      TRUE ~ NA_character_
    ),
    group = if_else(
      type %in% c("CCC", "CCV", "VVV", "VVC"),
      "self_persistence",
      "cross_transition"
    )
  ) %>%
  arrange(group, p_value)

# ------------------------------------------------------------------------------
# 4) Save outputs
# ------------------------------------------------------------------------------

dir.create("outputs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

saveRDS(
  probe_summary,
  "outputs/data/graphemic_probes.Rds"
)

write.csv(
  probe_summary,
  "outputs/tables/graphemic_probes.csv",
  row.names = FALSE
)
