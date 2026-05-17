# -------------------------------------------------------------------
# Figure 2 and apostrophe-rate summaries
# -------------------------------------------------------------------

source("R/setup.R")

df_tok <- readRDS("data/Divina_Commedia_tokenized.RdS")

cantica_levels <- c("Inferno", "Purgatorio", "Paradiso")

main_apo_classes <- c(
  "apheresis",
  "apocope",
  "clitic_elision",
  "non_clitic_elision",
  "crasis_contraction",
  "general_elision"
)

combined_apo_classes <- c(
  "apheresis + apocope",
  "apheresis + clitic_elision"
)

# Overall apostrophe rate by canto
apo_rate_by_canto <- df_tok %>%
  mutate(cantica = factor(cantica, levels = cantica_levels)) %>%
  group_by(cantica, canto, canto_id) %>%
  summarise(
    total_tokens = n(),
    apostrophe_tokens = sum(has_apo, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(cantica, canto_id) %>%
  mutate(
    apostrophe_rate = 100 * apostrophe_tokens / total_tokens,
    canto_global = row_number()
  )

# Class-specific apostrophe rates by canto
apo_case_rate_by_canto <- df_tok %>%
  mutate(cantica = factor(cantica, levels = cantica_levels)) %>%
  group_by(cantica, canto, canto_id) %>%
  summarise(
    total_tokens = n(),
    apheresis = sum(case == "apheresis", na.rm = TRUE),
    apocope = sum(case == "apocope", na.rm = TRUE),
    clitic_elision = sum(case == "clitic_elision", na.rm = TRUE),
    non_clitic_elision = sum(case == "non_clitic_elision", na.rm = TRUE),
    crasis_contraction = sum(case == "crasis_contraction", na.rm = TRUE),
    general_elision = sum(case == "general_elision", na.rm = TRUE),
    apostrophe_tokens = sum(has_apo, na.rm = TRUE),
    combined_tokens = sum(case %in% combined_apo_classes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(cantica, canto_id) %>%
  mutate(
    apheresis_rate = 100 * apheresis / total_tokens,
    apocope_rate = 100 * apocope / total_tokens,
    clitic_elision_rate = 100 * clitic_elision / total_tokens,
    non_clitic_elision_rate = 100 * non_clitic_elision / total_tokens,
    crasis_contraction_rate = 100 * crasis_contraction / total_tokens,
    general_elision_rate = 100 * general_elision / total_tokens,
    apostrophe_rate = 100 * apostrophe_tokens / total_tokens,
    canto_global = row_number()
  )

# Save reproducibility outputs
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", recursive = TRUE, showWarnings = FALSE)

write.csv(
  apo_rate_by_canto,
  "outputs/tables/apo_rate_by_canto.csv",
  row.names = FALSE
)

apo_case_rate_long <- apo_case_rate_by_canto %>%
  dplyr::select(
    cantica, canto, canto_id, canto_global,
    apheresis_rate, apocope_rate, clitic_elision_rate,
    non_clitic_elision_rate, crasis_contraction_rate,
    general_elision_rate, apostrophe_rate
  ) %>%
  pivot_longer(
    cols = ends_with("_rate"),
    names_to = "case",
    values_to = "rate"
  ) %>%
  mutate(
    case = recode(
      case,
      apheresis_rate = "apheresis",
      apocope_rate = "apocope",
      clitic_elision_rate = "clitic_elision",
      non_clitic_elision_rate = "non_clitic_elision",
      crasis_contraction_rate = "crasis_contraction",
      general_elision_rate = "general_elision",
      apostrophe_rate = "apostrophe_total"
    )
  )

# Figure 2
apo_case_rate_long_plot <- apo_case_rate_long %>%
  filter(case != "general_elision") %>%
  mutate(
    case_label = factor(
      case,
      levels = c(
        "apostrophe_total",
        "apheresis",
        "apocope",
        "clitic_elision",
        "non_clitic_elision",
        "crasis_contraction"
      ),
      labels = c(
        "Total apostrophe rate",
        "Apheresis",
        "Apocope",
        "Clitic elision",
        "Non-clitic elision",
        "Crasis/contraction"
      )
    )
  )

p_fig_2 <- ggplot(
  apo_case_rate_long_plot,
  aes(x = canto_global, y = rate, colour = cantica)
) +
  scale_colour_manual(
    breaks = c("Inferno", "Purgatorio", "Paradiso"),
    values = c(
      "Inferno" = "#d73027",
      "Purgatorio" = "#fdae01",
      "Paradiso" = "#56B4E9"
    )
  ) +
  geom_point(size = 1.5) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE, colour = "black") +
  geom_vline(xintercept = c(34, 67), linetype = "dashed", colour = "grey50") +
  facet_wrap(~ case_label, scales = "free_y", axes = "all_x") +
  labs(
    x = "Canto",
    y = "Rate (per 100 tokens)",
    colour = "Cantica"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.4),
    axis.ticks = element_line(colour = "black", linewidth = 0.3),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 12),
    strip.text = element_text(size = 11),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 11),
    legend.position = "bottom"
  )

ggsave(
  filename = "figures/Fig_2.png",
  plot = p_fig_2,
  width = 7,
  height = 5,
  dpi = 300
)

# Statistical summaries reported in the manuscript
model_apo_global <- lm(apostrophe_rate ~ canto_global, data = apo_rate_by_canto)

trend_test <- function(data, response_var) {
  out <- suppressWarnings(
    cor.test(data$canto_global, data[[response_var]], method = "spearman", exact = FALSE)
  )

  tibble(
    variable = response_var,
    rho = unname(out$estimate),
    p_value = out$p.value
  )
}

apo_trend_tests <- bind_rows(
  trend_test(apo_case_rate_by_canto, "apostrophe_rate"),
  trend_test(apo_case_rate_by_canto, "apheresis_rate"),
  trend_test(apo_case_rate_by_canto, "apocope_rate"),
  trend_test(apo_case_rate_by_canto, "clitic_elision_rate"),
  trend_test(apo_case_rate_by_canto, "non_clitic_elision_rate"),
  trend_test(apo_case_rate_by_canto, "crasis_contraction_rate"),
  trend_test(apo_case_rate_by_canto, "general_elision_rate")
) %>%
  mutate(p_value_adj = p.adjust(p_value, method = "holm"))

apo_kw_tests <- tibble(
  variable = "apostrophe_rate",
  p_value = kruskal.test(apostrophe_rate ~ cantica, data = apo_case_rate_by_canto)$p.value
)

dunn_apostrophe_total <- apo_case_rate_by_canto %>%
  dunn_test(apostrophe_rate ~ cantica, p.adjust.method = "holm")

write.csv(
  tidy(model_apo_global, conf.int = TRUE),
  "outputs/tables/fig2_linear_model_apostrophe_rate.csv",
  row.names = FALSE
)

write.csv(
  apo_trend_tests,
  "outputs/tables/fig2_spearman_trend_tests.csv",
  row.names = FALSE
)

write.csv(
  apo_kw_tests,
  "outputs/tables/fig2_kruskal_wallis.csv",
  row.names = FALSE
)

write.csv(
  dunn_apostrophe_total,
  "outputs/tables/fig2_dunn_posthoc.csv",
  row.names = FALSE
)
