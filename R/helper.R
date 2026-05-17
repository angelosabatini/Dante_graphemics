8i#' Plot trigram counts by block
#'
#' Visualizes the top V/C trigram contexts per block, using a facetted bar plot.
#'
#' @param df_trigram A data frame with trigram information (must include `trigram`, `pattern_str`, `block_id`).
#' @param min_n Minimum number of occurrences per block to include (default: 5).
#' @param top_n Number of top contexts to plot per trigram type (default: 20).
#' @param top_trigrams Optional character vector of specific `pattern_str` to include.
#' @param return_data Logical; if TRUE, returns both plot and filtered data.
#'
#' @return A list with elements: `p` (ggplot), and `data` (filtered tibble); or just `p` if `return_data = FALSE`.
#' @export

trigram_visualizer <- function(df_trigram,
                               min_n = 5,
                               top_n = 20,
                               top_trigrams = NULL,
                               return_data = TRUE) {
  # Step 1 — count occurrences per block_id, trigram type and pattern string
  context_freq <- df_trigram %>%
    count(trigram, pattern_str, block_id) %>%
    filter(n >= min_n)

  # Step 2 — compute total frequency per pattern string
  totals <- context_freq %>%
    group_by(trigram, pattern_str) %>%
    summarise(total = sum(n), .groups = "drop")

  # Step 3 — if specified, filter to only top_trigrams
  if (!is.null(top_trigrams)) {
    # Input protection
    if (!is.character(top_trigrams)) {
      stop("top_trigrams must be a character vector.")
    }
    totals <- totals %>% filter(pattern_str %in% top_trigrams)
  } else {
    # Otherwise take top_n for each trigram type
    totals <- totals %>%
      arrange(desc(total)) %>%
      group_by(trigram) %>%
      slice_head(n = top_n)
  }

  # Step 4 — filter data and join with total counts
  plot_data <- context_freq %>%
    semi_join(totals, by = c("trigram", "pattern_str")) %>%
    left_join(totals, by = c("trigram", "pattern_str")) %>%
    mutate(pattern_str = fct_reorder(pattern_str, total))

  # Step 5 — consistent color palette
  trigram_set <- unique(plot_data$trigram)
  default_colors <- c("VVV" = "deepskyblue", "CCC" = "tomato",
                      "VVC" = "goldenrod", "CCV" = "mediumorchid")
  color_palette <- default_colors[trigram_set]

  # Step 6 — generate plot
  p <- ggplot(plot_data, aes(x = factor(block_id), y = n, fill = trigram)) +
    geom_col(position = "dodge", width = 0.8) +
    facet_wrap(~ pattern_str, scales = "free_y") +
    scale_fill_manual(values = color_palette) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(
      x = "Block",
      y = "Count",
      fill = "Trigram type",
      title = "Top trigram contexts by block"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      strip.text = element_text(size = 11, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )

  if (return_data) {
    return(list(p = p, data = plot_data))
  } else {
    return(p)
  }
}

#' Trend tests for a sequence of counts
#'
#' Performs three trend analyses (Spearman, linear regression, Mann–Kendall).
#'
#' @param counts A numeric vector of counts across blocks or time.
#'
#' @return A tibble with test method, estimate, and p-value.
#' @export

#' Analyze and visualize trend for a trigram pattern
#'
#' Computes Spearman, linear, and Mann-Kendall trend statistics for a given trigram context.
#'
#' @param df A data frame with `pattern_str` and `block_id` columns.
#' @param pattern_str The character string pattern to analyze (e.g., "вст").
#'
#' @return A list with elements: `stats` (trend summary), `plot` (ggplot object), and `raw` (counts).
#' @export

analyze_trigram_trend <- function(df, pattern_str) {

  # Extract block-wise counts for the given pattern
  df_counts <- df %>%
    filter(pattern_str == !!pattern_str)

  # Exit early if fewer than 5 blocks are available
  if (nrow(df_counts) < 5) {
    warning("Too few blocks for trend analysis.")
    return(NULL)
  }

  x <- df_counts$block_id
  y <- df_counts$n

  # Spearman rank correlation
  spearman <- cor.test(x, y, method = "spearman", exact = FALSE)

  # Collect summary statistics
  stats <- tibble(
    Method = "Spearman",
    Estimate = spearman$estimate,
    p_value = spearman$p.value)

  # Return results as list
  list(
    stats = stats,
    raw = df_counts
  )
}