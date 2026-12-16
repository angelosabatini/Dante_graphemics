# ------------------------------------------------------------------------------
# Graphemic probe context summary
# ------------------------------------------------------------------------------
#
# Description:
#   Builds the final graphemic-probe table by combining selected probe
#   patterns with their single-word / multi-word context distribution.
#
# Inputs:
#   - outputs/data/trigrams_by_canto_short.Rds
#   - outputs/data/graphemic_probes.Rds
#
# Outputs:
#   - outputs/data/graphemic_probe_table.Rds
#   - outputs/tables/graphemic_probe_table.csv
# ------------------------------------------------------------------------------

source("R/setup.R")

# ------------------------------------------------------------------------------
# 0) Load data
# ------------------------------------------------------------------------------

df_trigrams <- readRDS("outputs/data/trigrams_by_canto_short.Rds")
df_probes <- readRDS("outputs/data/graphemic_probes.Rds")

# ------------------------------------------------------------------------------
# 1) Keep probes matching the expected trend direction
# ------------------------------------------------------------------------------

df_selected_probes <- df_probes %>%
  filter(match == "yes") %>%
  mutate(
    class = case_when(
      type %in% c("CCC", "VVV") ~ "0",
      type %in% c("CCV", "VVC") ~ "1E",
      type %in% c("CVV", "VCC") ~ "1S",
      type %in% c("CVC", "VCV") ~ "2",
      TRUE ~ NA_character_
    )
  )

# ------------------------------------------------------------------------------
# 2) Extract contexts for selected probes
# ------------------------------------------------------------------------------

df_probe_context <- df_trigrams %>%
  semi_join(
    df_selected_probes,
    by = c("pattern_str" = "probe")
  ) %>%
  mutate(
    context_type = case_when(
      stringr::str_detect(context, " ") ~ "multi_word",
      stringr::str_detect(context, "'") ~ "multi_word",
      TRUE ~ "single_word"
    )
  ) %>%
  left_join(
    df_selected_probes %>%
      dplyr::select(probe, class),
    by = c("pattern_str" = "probe")
  )

# ------------------------------------------------------------------------------
# 3) Context summaries
# ------------------------------------------------------------------------------

probe_context_summary_by_class <- df_probe_context %>%
  count(class, context_type) %>%
  group_by(class) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

probe_context_breakdown <- df_probe_context %>%
  count(pattern_str, class, context_type) %>%
  group_by(pattern_str) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup() %>%
  arrange(pattern_str, context_type)

single_word_share <- df_probe_context %>%
  count(pattern_str, context_type) %>%
  tidyr::complete(
    pattern_str,
    context_type = c("single_word", "multi_word"),
    fill = list(n = 0)
  ) %>%
  group_by(pattern_str) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup() %>%
  filter(context_type == "single_word") %>%
  transmute(
    probe = pattern_str,
    sw_pct = round(100 * prop, 1)
  )

# ------------------------------------------------------------------------------
# 4) Final probe table
# ------------------------------------------------------------------------------

graphemic_probe_table <- df_selected_probes %>%
  left_join(
    single_word_share,
    by = "probe"
  )

stopifnot(!any(is.na(graphemic_probe_table$sw_pct)))

graphemic_probe_table <- graphemic_probe_table %>%
  mutate(
    match = factor(match, levels = c("yes", "no"))
  )

tab_self <- graphemic_probe_table %>%
  filter(group == "self_persistence") %>%
  arrange(match, desc(sw_pct), p_value)

tab_cross <- graphemic_probe_table %>%
  filter(group == "cross_transition") %>%
  arrange(match, desc(sw_pct), p_value)

graphemic_probe_table_final <- bind_rows(
  tab_self,
  tab_cross
)

# ------------------------------------------------------------------------------
# 5) Save outputs
# ------------------------------------------------------------------------------

dir.create("outputs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

saveRDS(
  graphemic_probe_table_final,
  "outputs/data/graphemic_probe_table.Rds"
)

write.csv(
  graphemic_probe_table_final,
  "outputs/tables/graphemic_probe_table.csv",
  row.names = FALSE
)

write.csv(
  probe_context_summary_by_class,
  "outputs/tables/probe_context_summary_by_class.csv",
  row.names = FALSE
)

write.csv(
  probe_context_breakdown,
  "outputs/tables/probe_context_breakdown.csv",
  row.names = FALSE
)
