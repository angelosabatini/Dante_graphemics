# ------------------------------------------------------------------------------
# Final classification models and lexical-anchor reservoirs
# ------------------------------------------------------------------------------
#
# Purpose:
#   Fit final full-data EN-MNLR and sPLS-DA models using hyperparameters
#   estimated from the classification reservoirs. The resulting objects are used
#   to reproduce lexical-anchor summaries and Purgatorio trajectory profiles.
#
# Inputs:
#   - data/Divina_Commedia_tokenized.RdS
#   - outputs/data/markov_series_by_canto.Rds
#   - models/stopwords_Dante.txt
#   - results/glmnet_bestparams_ternary_free.csv
#   - results/spls_bestparams_ternary_free.csv
#
# Outputs:
#   - results/Divina_Commedia_glmnet_topterms.RdS
#   - results/Divina_Commedia_splsda_topterms.RdS
#   - results/glmnet_purgatorio_prob_ternary_free.csv
#   - results/spls_purgatorio_delta_ternary_free.csv
#   - outputs/tables/final_model_summary_ternary_free.csv
# ------------------------------------------------------------------------------

source("R/setup.R")

# ------------------------------------------------------------------------------
# 0) Configuration
# ------------------------------------------------------------------------------

config <- list(
  task = "ternary",
  leakage = "free",
  weighting = "tf",
  max_tokens = 500,
  n_final_param = 100
)

class_levels <- c("Inferno", "Purgatorio", "Paradiso")

dir.create("models", recursive = TRUE, showWarnings = FALSE)
dir.create("results", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1) Load inputs
# ------------------------------------------------------------------------------

df_tok <- readRDS("data/Divina_Commedia_tokenized.RdS")

df_series <- readRDS("outputs/data/markov_series_by_canto.Rds") %>%
  mutate(memory = md_fourstate)

stop_dante <- stringi::stri_read_lines("models/stopwords_Dante.txt")

df_tok <- df_tok %>%
  mutate(
    cantica = factor(cantica, levels = class_levels),
    doc_id = paste0(cantica, "_", sprintf("%02d", canto_id))
  )

df_series <- df_series %>%
  mutate(
    cantica = factor(cantica, levels = class_levels),
    doc_id = paste0(cantica, "_", sprintf("%02d", canto_id))
  )

# ------------------------------------------------------------------------------
# 2) Build token counts
# ------------------------------------------------------------------------------

doc_counts <- df_tok %>%
  transmute(
    doc_id,
    cantica,
    canto_id,
    token = stringi::stri_trans_tolower(token)
  ) %>%
  filter(
    !is.na(token),
    token != "",
    stringr::str_detect(token, "^\\p{L}+$"),
    stringr::str_length(token) >= 3,
    !(token %in% stop_dante)
  ) %>%
  count(doc_id, cantica, canto_id, token, name = "tf") %>%
  ungroup()

doc_meta <- df_series %>%
  dplyr::select(doc_id, cantica, canto_id, memory)

common_docs <- intersect(unique(doc_counts$doc_id), unique(doc_meta$doc_id))

doc_counts <- doc_counts %>%
  filter(doc_id %in% common_docs)

doc_meta <- doc_meta %>%
  filter(doc_id %in% common_docs) %>%
  arrange(cantica, canto_id)

# ------------------------------------------------------------------------------
# 3) Helper functions
# ------------------------------------------------------------------------------

build_target_full <- function(doc_meta) {
  factor(doc_meta$cantica, levels = class_levels)
}

fit_text_preprocessor <- function(counts_train, weighting = "tf", max_tokens = 500) {
  stopifnot(weighting %in% c("tf", "tfidf"))

  df_train <- counts_train %>%
    distinct(doc_id, token) %>%
    count(token, name = "df")

  n_docs_train <- n_distinct(counts_train$doc_id)

  prep_table <- counts_train %>%
    left_join(df_train, by = "token") %>%
    mutate(
      idf = log(n_docs_train / df),
      tfidf = tf * idf
    )

  vocab <- prep_table %>%
    group_by(token) %>%
    summarise(w = sum(.data[[weighting]]), .groups = "drop") %>%
    arrange(desc(w), token) %>%
    slice_head(n = max_tokens) %>%
    pull(token)

  idf_lookup <- prep_table %>%
    distinct(token, idf)

  list(
    vocab = vocab,
    idf_lookup = idf_lookup,
    weighting = weighting
  )
}

transform_text <- function(counts_data, prep, doc_ids) {
  tmp <- counts_data %>%
    filter(doc_id %in% doc_ids, token %in% prep$vocab) %>%
    left_join(prep$idf_lookup, by = "token") %>%
    mutate(
      idf = coalesce(idf, 0),
      tfidf = tf * idf
    )

  if (prep$weighting == "tf") {
    tmp <- tmp %>% mutate(w = tf)
  } else {
    tmp <- tmp %>% mutate(w = tfidf)
  }

  wide <- tmp %>%
    dplyr::select(doc_id, token, w) %>%
    tidyr::pivot_wider(
      names_from = token,
      values_from = w,
      values_fill = 0
    )

  wide <- tibble::tibble(doc_id = doc_ids) %>%
    left_join(wide, by = "doc_id")

  wide[is.na(wide)] <- 0

  missing_cols <- setdiff(prep$vocab, names(wide))

  if (length(missing_cols) > 0) {
    for (cc in missing_cols) {
      wide[[cc]] <- 0
    }
  }

  wide <- wide %>%
    dplyr::select(doc_id, all_of(prep$vocab))

  X <- wide %>%
    dplyr::select(-doc_id) %>%
    as.matrix()

  rownames(X) <- wide$doc_id

  list(df_mat = wide, X = X)
}

parse_keepx <- function(x, grid = c(50, 100, 150, 200, 300, 500)) {
  x <- as.character(x)

  if (is.na(x) || x == "") {
    return(integer())
  }

  if (stringr::str_detect(x, ",")) {
    return(as.integer(strsplit(x, ",", fixed = TRUE)[[1]]))
  }

  val <- suppressWarnings(as.integer(x))

  if (!is.na(val) && val %in% grid) {
    return(val)
  }

  s <- x
  out <- integer()
  grid_chr <- as.character(grid)
  grid_chr <- grid_chr[order(nchar(grid_chr), decreasing = TRUE)]

  while (nchar(s) > 0) {
    hit <- grid_chr[stringr::str_starts(s, grid_chr)][1]

    if (is.na(hit)) {
      stop("Cannot parse keepX value: ", x)
    }

    out <- c(out, as.integer(hit))
    s <- substring(s, nchar(hit) + 1)
  }

  out
}

euclid <- function(x, y) {
  sqrt(sum((x - y)^2))
}

# ------------------------------------------------------------------------------
# 4) Full-data document-term matrix
# ------------------------------------------------------------------------------

prep_full <- fit_text_preprocessor(
  counts_train = doc_counts,
  weighting = config$weighting,
  max_tokens = config$max_tokens
)

full_mat <- transform_text(
  counts_data = doc_counts,
  prep = prep_full,
  doc_ids = doc_meta$doc_id
)

X_full <- full_mat$X
Y_full <- build_target_full(doc_meta)

saveRDS(
  prep_full,
  paste0(
    "models/text_preprocessor_final_",
    config$task, "_", config$leakage, ".RdS"
  )
)

# ------------------------------------------------------------------------------
# 5) Load best-parameter reservoirs
# ------------------------------------------------------------------------------

best_glmnet <- readr::read_csv(
  paste0("results/glmnet_bestparams_", config$task, "_", config$leakage, ".csv"),
  show_col_types = FALSE
) %>%
  filter(iter <= config$n_final_param)

best_spls <- readr::read_csv(
  paste0("results/spls_bestparams_", config$task, "_", config$leakage, ".csv"),
  col_types = readr::cols(
    .default = readr::col_guess(),
    keepX = readr::col_character()
  )
) %>%
  filter(iter <= config$n_final_param)

# ------------------------------------------------------------------------------
# 6) Final EN-MNLR model
# ------------------------------------------------------------------------------

final_penalty <- median(best_glmnet$penalty, na.rm = TRUE)
final_mixture <- median(best_glmnet$mixture, na.rm = TRUE)

glmnet_final_params <- tibble::tibble(
  model = "glmnet",
  penalty = final_penalty,
  mixture = final_mixture,
  n_source_iterations = nrow(best_glmnet)
)

df_model_full <- dplyr::bind_cols(
  tibble::tibble(target = Y_full),
  as.data.frame(X_full)
)

rec_full <- recipes::recipe(target ~ ., data = df_model_full) %>%
  recipes::step_zv(recipes::all_predictors()) %>%
  recipes::step_normalize(recipes::all_predictors())

mod_glmnet <- parsnip::multinom_reg(
  penalty = final_penalty,
  mixture = final_mixture
) %>%
  parsnip::set_engine("glmnet") %>%
  parsnip::set_mode("classification")

wf_glmnet <- workflows::workflow() %>%
  workflows::add_recipe(rec_full) %>%
  workflows::add_model(mod_glmnet)

fit_glmnet_final <- parsnip::fit(wf_glmnet, data = df_model_full)

saveRDS(
  fit_glmnet_final,
  paste0(
    "models/glmnet_final_",
    config$task, "_", config$leakage, ".RdS"
  )
)

fit_obj <- workflows::extract_fit_parsnip(fit_glmnet_final)$fit
coef_list <- coef(fit_obj, s = final_penalty)

glmnet_top_terms <- purrr::imap_dfr(coef_list, function(mat, cls) {
  mat <- as.matrix(mat)

  tibble::tibble(
    class = cls,
    term = rownames(mat),
    coef = as.numeric(mat[, 1])
  )
}) %>%
  filter(term != "(Intercept)") %>%
  group_by(class) %>%
  slice_max(order_by = coef, n = 30, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(abs_coef = abs(coef))

saveRDS(
  glmnet_top_terms,
  "results/Divina_Commedia_glmnet_topterms.RdS"
)

write.csv(
  glmnet_top_terms,
  "results/Divina_Commedia_glmnet_topterms.csv",
  row.names = FALSE
)

glmnet_probs <- predict(
  fit_glmnet_final,
  new_data = df_model_full,
  type = "prob"
) %>%
  bind_cols(
    doc_meta %>%
      dplyr::select(doc_id, cantica, canto_id)
  )

glmnet_purgatorio_prob <- glmnet_probs %>%
  filter(cantica == "Purgatorio") %>%
  arrange(canto_id) %>%
  mutate(
    delta_prob = .pred_Paradiso - .pred_Inferno
  )

write.csv(
  glmnet_purgatorio_prob,
  paste0("results/glmnet_purgatorio_prob_", config$task, "_", config$leakage, ".csv"),
  row.names = FALSE
)

saveRDS(
  glmnet_purgatorio_prob,
  paste0("results/glmnet_purgatorio_prob_", config$task, "_", config$leakage, ".RdS")
)

# ------------------------------------------------------------------------------
# 7) Final sPLS-DA model
# ------------------------------------------------------------------------------

keepx_list <- best_spls$keepX %>%
  purrr::discard(is.na) %>%
  lapply(parse_keepx)

max_len <- max(lengths(keepx_list))

keepx_mat <- lapply(keepx_list, function(v) {
  length(v) <- max_len
  v
})

keepx_df <- as.data.frame(do.call(rbind, keepx_mat))

keepX_final <- keepx_df %>%
  summarise(across(everything(), ~ round(mean(.x, na.rm = TRUE)))) %>%
  unlist(use.names = FALSE) %>%
  as.integer()

keepX_final <- pmin(keepX_final, ncol(X_full))
keepX_final <- keepX_final[!is.na(keepX_final)]
keepX_final <- keepX_final[keepX_final > 0]

ncomp_final <- min(
  length(keepX_final),
  nlevels(Y_full) - 1,
  ncol(X_full)
)

ncomp_final <- max(1, ncomp_final)
keepX_final <- keepX_final[seq_len(ncomp_final)]

spls_final_params <- tibble::tibble(
  model = "spls",
  ncomp = ncomp_final,
  keepX = paste(keepX_final, collapse = ","),
  n_source_iterations = nrow(best_spls)
)

fit_spls_final <- mixOmics::splsda(
  X = X_full,
  Y = Y_full,
  ncomp = ncomp_final,
  keepX = keepX_final
)

saveRDS(
  fit_spls_final,
  paste0(
    "models/spls_final_",
    config$task, "_", config$leakage, ".RdS"
  )
)

top_spls_terms <- function(model, comp = 1, n = 30) {
  load <- model$loadings$X[, comp]

  ord <- order(abs(load), decreasing = TRUE)[
    seq_len(min(n, length(load)))
  ]

  tibble::tibble(
    term = names(load)[ord],
    loading = unname(load[ord]),
    abs_loading = abs(unname(load[ord])),
    component = paste0("Component ", comp)
  )
}

spls_top_terms <- purrr::map_dfr(
  seq_len(ncomp_final),
  ~ top_spls_terms(fit_spls_final, comp = .x, n = 30)
)

saveRDS(
  spls_top_terms,
  "results/Divina_Commedia_splsda_topterms.RdS"
)

write.csv(
  spls_top_terms,
  "results/Divina_Commedia_splsda_topterms.csv",
  row.names = FALSE
)

spls_scores <- as.data.frame(fit_spls_final$variates$X)
spls_scores$doc_id <- rownames(spls_scores)

spls_projection <- spls_scores %>%
  left_join(
    doc_meta %>%
      dplyr::select(doc_id, cantica, canto_id),
    by = "doc_id"
  ) %>%
  arrange(cantica, canto_id)

saveRDS(
  spls_projection,
  paste0("results/spls_projection_", config$task, "_", config$leakage, ".RdS")
)

write.csv(
  spls_projection,
  paste0("results/spls_projection_", config$task, "_", config$leakage, ".csv"),
  row.names = FALSE
)

spls_centroids <- spls_projection %>%
  filter(cantica %in% c("Inferno", "Paradiso")) %>%
  group_by(cantica) %>%
  summarise(
    across(starts_with("comp"), mean),
    .groups = "drop"
  )

cent_inferno <- spls_centroids %>%
  filter(cantica == "Inferno") %>%
  dplyr::select(starts_with("comp")) %>%
  as.numeric()

cent_paradiso <- spls_centroids %>%
  filter(cantica == "Paradiso") %>%
  dplyr::select(starts_with("comp")) %>%
  as.numeric()

spls_purgatorio_delta <- spls_projection %>%
  filter(cantica == "Purgatorio") %>%
  arrange(canto_id) %>%
  rowwise() %>%
  mutate(
    d_inferno = euclid(c_across(starts_with("comp")), cent_inferno),
    d_paradiso = euclid(c_across(starts_with("comp")), cent_paradiso),
    delta = -(d_inferno - d_paradiso)
  ) %>%
  ungroup()

write.csv(
  spls_purgatorio_delta,
  paste0("results/spls_purgatorio_delta_", config$task, "_", config$leakage, ".csv"),
  row.names = FALSE
)

saveRDS(
  spls_purgatorio_delta,
  paste0("results/spls_purgatorio_delta_", config$task, "_", config$leakage, ".RdS")
)

# ------------------------------------------------------------------------------
# 8) Final model summary
# ------------------------------------------------------------------------------

final_model_summary <- bind_rows(
  glmnet_final_params %>%
    mutate(
      key_parameter_1 = paste0("penalty = ", round(penalty, 6)),
      key_parameter_2 = paste0("mixture = ", round(mixture, 3))
    ) %>%
    dplyr::select(model, n_source_iterations, key_parameter_1, key_parameter_2),

  spls_final_params %>%
    mutate(
      key_parameter_1 = paste0("ncomp = ", ncomp),
      key_parameter_2 = paste0("keepX = ", keepX)
    ) %>%
    dplyr::select(model, n_source_iterations, key_parameter_1, key_parameter_2)
) %>%
  mutate(
    model_label = dplyr::recode(
      model,
      glmnet = "EN-MNLR",
      spls = "sPLS-DA"
    ),
    .before = 1
  )

write.csv(
  final_model_summary,
  paste0(
    "outputs/tables/final_model_summary_",
    config$task, "_", config$leakage, ".csv"
  ),
  row.names = FALSE
)

cat("\nFinal full-data classification models successfully fitted.\n")
