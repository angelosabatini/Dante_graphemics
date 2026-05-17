# ------------------------------------------------------------------------------
# Classification figures and tables
# ------------------------------------------------------------------------------
#
# Purpose:
#   Reconstruct the classification performance table and confusion matrices
#   used in the manuscript from saved prediction and performance logs.
#
# Inputs:
#   - results/glmnet_metrics_ternary_free.csv
#   - results/glmnet_preds_ternary_free.csv
#   - results/spls_metrics_ternary_free.csv
#   - results/spls_preds_ternary_free.csv
#
# Outputs:
#   - outputs/tables/classification_performance_summary.csv
#   - outputs/tables/confusion_glmnet_ternary_free.csv
#   - outputs/tables/confusion_spls_ternary_free.csv
#   - figures/Fig_5a.png
#   - figures/Fig_5b.png
# ------------------------------------------------------------------------------

source("R/setup.R")

# ------------------------------------------------------------------------------
# 0) Configuration
# ------------------------------------------------------------------------------

TASK <- "ternary"
LEAKAGE <- "free"
N_ITER <- 100

metrics <- c("accuracy", "bal_accuracy", "mcc", "f1_macro")

metric_labels <- c(
  accuracy = "Accuracy",
  bal_accuracy = "Balanced accuracy",
  mcc = "MCC",
  f1_macro = "Macro-F1"
)

model_levels <- c("spls", "glmnet")

model_labels <- c(
  spls = "sPLS-DA",
  glmnet = "EN-MNLR"
)

cantica_levels <- c("Inferno", "Purgatorio", "Paradiso")

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1) Helper functions
# ------------------------------------------------------------------------------

read_metrics_log <- function(model) {
  readr::read_csv(
    paste0("results/", model, "_metrics_", TASK, "_", LEAKAGE, ".csv"),
    show_col_types = FALSE
  ) %>%
    filter(iter <= N_ITER) %>%
    mutate(
      model = factor(model, levels = model_levels),
      model_label = dplyr::recode(as.character(model), !!!model_labels)
    )
}

read_preds_log <- function(model) {
  readr::read_csv(
    paste0("results/", model, "_preds_", TASK, "_", LEAKAGE, ".csv"),
    show_col_types = FALSE
  ) %>%
    filter(iter <= N_ITER) %>%
    mutate(
      model = factor(model, levels = model_levels),
      model_label = dplyr::recode(as.character(model), !!!model_labels),
      truth = factor(truth, levels = cantica_levels),
      pred = factor(pred, levels = cantica_levels)
    )
}

make_confusion_table <- function(preds_df) {
  preds_df %>%
    count(truth, pred, name = "n") %>%
    tidyr::complete(truth, pred, fill = list(n = 0)) %>%
    group_by(truth) %>%
    mutate(prop = n / sum(n)) %>%
    ungroup() %>%
    arrange(truth, pred)
}

plot_confusion <- function(conf_df) {
  ggplot(conf_df, aes(x = pred, y = truth, fill = prop)) +
    geom_tile(color = "white", linewidth = 0.4) +
    geom_text(aes(label = sprintf("%.2f", prop)), size = 3) +
    scale_fill_gradient(low = "white", high = "grey70") +
    labs(
      x = "Predicted class",
      y = "True class"
    ) +
    coord_fixed() +
    theme_minimal() +
    theme(
      axis.title.x = element_text(margin = margin(t = 10)),
      axis.title.y = element_text(margin = margin(r = 10)),
      panel.grid = element_blank(),
      axis.line = element_blank(),
      axis.text = element_text(size = 9),
      axis.title = element_text(size = 10),
      legend.position = "none"
    )
}

# ------------------------------------------------------------------------------
# 2) Load classification logs
# ------------------------------------------------------------------------------

metrics_all <- purrr::map_dfr(model_levels, read_metrics_log)
preds_all <- purrr::map_dfr(model_levels, read_preds_log)

# ------------------------------------------------------------------------------
# 3) Performance summary table
# ------------------------------------------------------------------------------

performance_summary <- metrics_all %>%
  dplyr::select(iter, model, model_label, all_of(metrics)) %>%
  pivot_longer(
    cols = all_of(metrics),
    names_to = "metric",
    values_to = "value"
  ) %>%
  group_by(model, model_label, metric) %>%
  summarise(
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    metric = factor(
      metric,
      levels = metrics,
      labels = metric_labels
    )
  ) %>%
  arrange(model, metric)

performance_summary_wide <- performance_summary %>%
  mutate(
    value = sprintf("%.3f ± %.3f", mean, sd)
  ) %>%
  dplyr::select(model_label, metric, value) %>%
  pivot_wider(
    names_from = metric,
    values_from = value
  )

write.csv(
  performance_summary,
  "outputs/tables/classification_performance_summary_long.csv",
  row.names = FALSE
)

write.csv(
  performance_summary_wide,
  "outputs/tables/classification_performance_summary.csv",
  row.names = FALSE
)

# ------------------------------------------------------------------------------
# 4) Confusion matrices and Fig. 5
# ------------------------------------------------------------------------------

figure_names <- c(
  spls = "Fig_5a.png",
  glmnet = "Fig_5b.png"
)

for (mm in model_levels) {
  conf_mm <- preds_all %>%
    filter(model == mm) %>%
    make_confusion_table()

  write.csv(
    conf_mm,
    paste0("outputs/tables/confusion_", mm, "_", TASK, "_", LEAKAGE, ".csv"),
    row.names = FALSE
  )

  p_conf <- plot_confusion(conf_mm)

  ggsave(
    filename = paste0("figures/", figure_names[[mm]]),
    plot = p_conf,
    width = 3.2,
    height = 2.6,
    dpi = 300,
    bg = "white"
  )
}
