compute_partial_corr <- function(df) {

  required_cols <- c(
    "MD",
    "p_stationary",
    "p_0",
    "p_1",
    "q_00",
    "p_11",
    "p_10",
    "p_01"
  )

  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  selected_data <- df %>%
    dplyr::select(dplyr::all_of(required_cols))

  pcor_results <- ppcor::pcor(
    selected_data,
    method = "spearman"
  )

  MD_corr <- as.data.frame(pcor_results$estimate)[, "MD", drop = FALSE]
  MD_pval <- as.data.frame(pcor_results$p.value)[, "MD", drop = FALSE]

  MD_partial_summary <- tibble::tibble(
    variable = rownames(MD_corr),
    partial_r = MD_corr[, 1],
    p_value = MD_pval[, 1]
  ) %>%
    dplyr::filter(variable != "MD") %>%
    dplyr::mutate(
      label = dplyr::recode(
        variable,
        "p_stationary" = "p",
        "p_0" = "p_0",
        "p_1" = "p_1",
        "q_00" = "q_00",
        "p_11" = "p_11",
        "p_10" = "p_10",
        "p_01" = "p_01"
      )
    )

  return(MD_partial_summary)
}
