# -------------------------------------------------------------------
# Partial correlations and transition-parameter summaries
# -------------------------------------------------------------------
#
# Description:
#   Computes partial correlations between memory depth (MD) and selected
#   transition parameters of the four-state Markov model. Also performs
#   Kruskal-Wallis and Dunn post-hoc tests for transition parameters
#   across cantiche.
#
# Input:
#   - outputs/data/markov_series_by_canto.Rds
#
# Output:
#   - outputs/tables/markov_partial_correlations.csv
#   - outputs/tables/markov_parameter_kruskal_wallis.csv
#   - outputs/tables/markov_parameter_dunn_posthoc.csv
# -------------------------------------------------------------------

source("R/setup.R")
source("R/compute_partial_corr.R")

# -------------------------------------------------------------------
# 0) Load Markov summary generated in 04_markov_modeling.R
# -------------------------------------------------------------------

params <- readRDS("outputs/data/markov_series_by_canto.Rds") %>%
  mutate(
    MD = md_fourstate,
    q_00 = 1 - p_00,
    q_11 = 1 - p_11
  )

# -------------------------------------------------------------------
# 1) Partial correlations
# -------------------------------------------------------------------

MD_partial_summary <- compute_partial_corr(params)

# -------------------------------------------------------------------
# 2) Kruskal-Wallis and Dunn tests for selected Markov parameters
# -------------------------------------------------------------------

markov_parameters <- c(
  "p_0",
  "p_1",
  "p_00",
  "p_01",
  "p_10",
  "p_11",
  "q_00",
  "q_11",
  "MD"
)

kw_test_parameter <- function(data, variable) {
  fml <- as.formula(paste(variable, "~ cantica"))

  tibble(
    variable = variable,
    p_value = kruskal.test(fml, data = data)$p.value
  )
}

dunn_test_parameter <- function(data, variable) {
  fml <- as.formula(paste(variable, "~ cantica"))

  data %>%
    rstatix::dunn_test(fml, p.adjust.method = "holm") %>%
    mutate(variable = variable) %>%
    dplyr::select(variable, everything())
}

markov_kw_tests <- purrr::map_dfr(
  markov_parameters,
  ~ kw_test_parameter(params, .x)
)

markov_dunn_tests <- purrr::map_dfr(
  markov_parameters,
  ~ dunn_test_parameter(params, .x)
)

# -------------------------------------------------------------------
# 3) Save reproducibility outputs
# -------------------------------------------------------------------

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

write.csv(
  MD_partial_summary,
  "outputs/tables/markov_partial_correlations.csv",
  row.names = FALSE
)

write.csv(
  markov_kw_tests,
  "outputs/tables/markov_parameter_kruskal_wallis.csv",
  row.names = FALSE
)

write.csv(
  markov_dunn_tests,
  "outputs/tables/markov_parameter_dunn_posthoc.csv",
  row.names = FALSE
)
