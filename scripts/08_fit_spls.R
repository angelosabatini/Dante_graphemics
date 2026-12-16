# ------------------------------------------------------------------------------
# Script Name: 09_fit_spls.R
#
# Purpose:
#   Train and evaluate sparse Partial Least Squares Discriminant Analysis
#   classifiers for document-level literary classification using reproducible
#   Monte Carlo splits.
#
#   The script implements:
#     1. train/test separation by externally defined splits;
#     2. leakage-free or intentionally leaky vocabulary construction;
#     3. inner resampling for hyperparameter tuning;
#     4. out-of-sample prediction and performance logging.
#
#   The structure mirrors the glmnet and SVM scripts, so that classifier
#   comparison differs only in the learner and its tuning grid.
# ------------------------------------------------------------------------------

source("R/setup.R")

# ------------------------------------------------------------------------------
# 0) Configuration
# ------------------------------------------------------------------------------

config <- list(
  task = "ternary",    # "binary" or "ternary"
  leakage = "free",    # "free" or "leaky"
  n_iter = 100,
  weighting = "tf",
  max_tokens = 500,
  ncomp = 3,
  keepx_grid = c(50, 100, 150, 200, 300, 500)
)

stopifnot(config$task %in% c("binary", "ternary"))
stopifnot(config$leakage %in% c("free", "leaky"))
stopifnot(config$weighting == "tf")

# ------------------------------------------------------------------------------
# 1) Load inputs
# ------------------------------------------------------------------------------

dante_tokens <- readRDS("data/Dante_tokens.RdS")
dante_doc_meta <- readRDS("data/Dante_doc_meta.RdS")

stop_dante <- stringi::stri_read_lines("models/stopwords_Dante.txt")

splits <- readr::read_csv(
  paste0("models/splits_", config$task, ".csv"),
  show_col_types = FALSE
)

if (config$task == "binary") {
  class_levels <- c("Inferno", "Paradiso")

  dante_tokens <- dante_tokens %>%
    filter(cantica %in% class_levels) %>%
    mutate(cantica = factor(cantica, levels = class_levels))

  dante_doc_meta <- dante_doc_meta %>%
    filter(cantica %in% class_levels) %>%
    mutate(cantica = factor(cantica, levels = class_levels))
}

if (config$task == "ternary") {
  class_levels <- c("Inferno", "Purgatorio", "Paradiso")

  dante_tokens <- dante_tokens %>%
    mutate(cantica = factor(cantica, levels = class_levels))

  dante_doc_meta <- dante_doc_meta %>%
    mutate(cantica = factor(cantica, levels = class_levels))
}

iter_ids <- sort(unique(splits$iter))[seq_len(config$n_iter)]

# ------------------------------------------------------------------------------
# 2) Build token counts
# ------------------------------------------------------------------------------

doc_counts <- dante_tokens %>%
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

doc_meta <- dante_doc_meta %>%
  select(doc_id, cantica, canto_id)

common_docs <- intersect(unique(doc_counts$doc_id), unique(doc_meta$doc_id))

doc_counts <- doc_counts %>%
  filter(doc_id %in% common_docs)

doc_meta <- doc_meta %>%
  filter(doc_id %in% common_docs)

# ------------------------------------------------------------------------------
# 3) Helper functions
# ------------------------------------------------------------------------------

build_target_split <- function(meta_train, meta_test) {
  y_train <- factor(meta_train$cantica)
  y_test <- factor(meta_test$cantica, levels = levels(y_train))

  list(
    y_train = y_train,
    y_test = y_test
  )
}

fit_text_preprocessor <- function(counts_train,
                                  weighting = "tf",
                                  max_tokens = 500) {

  stopifnot(weighting == "tf")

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
      tfidf = tf * idf,
      w = tf
    )

  wide <- tmp %>%
    select(doc_id, token, w) %>%
    tidyr::pivot_wider(
      names_from = token,
      values_from = w,
      values_fill = 0
    )

  # Reinsert all requested documents, including documents with no retained terms.
  wide <- tibble(doc_id = doc_ids) %>%
    left_join(wide, by = "doc_id")

  wide[is.na(wide)] <- 0

  # Ensure that train and test matrices have exactly the same columns.
  missing_cols <- setdiff(prep$vocab, names(wide))

  if (length(missing_cols) > 0) {
    for (cc in missing_cols) wide[[cc]] <- 0
  }

  wide <- wide %>%
    select(doc_id, all_of(prep$vocab))

  X <- wide %>%
    select(-doc_id) %>%
    as.matrix()

  rownames(X) <- wide$doc_id

  list(
    df_mat = wide,
    X = X
  )
}

compute_metrics <- function(truth, pred) {
  truth <- factor(truth, levels = levels(truth))
  pred <- factor(pred, levels = levels(truth))

  tibble(
    accuracy = accuracy_vec(truth, pred),
    bal_accuracy = bal_accuracy_vec(truth, pred),
    mcc = mcc_vec(truth, pred),
    f1_macro = f_meas_vec(truth, pred, estimator = "macro")
  )
}

fit_one_split_from_ids <- function(train_ids,
                                   test_ids,
                                   doc_counts,
                                   doc_meta,
                                   config,
                                   seed = 123) {

  meta_train <- doc_meta %>%
    filter(doc_id %in% train_ids) %>%
    arrange(match(doc_id, train_ids))

  meta_test <- doc_meta %>%
    filter(doc_id %in% test_ids) %>%
    arrange(match(doc_id, test_ids))

  ys <- build_target_split(meta_train, meta_test)

  y_train <- ys$y_train
  y_test <- ys$y_test

  counts_train <- doc_counts %>%
    filter(doc_id %in% train_ids)

  # Core leakage-control step.
  prep_source <- if (config$leakage == "free") {
    counts_train
  } else {
    doc_counts
  }

  prep <- fit_text_preprocessor(
    counts_train = prep_source,
    weighting = config$weighting,
    max_tokens = config$max_tokens
  )

  train_mat <- transform_text(doc_counts, prep, train_ids)
  test_mat <- transform_text(doc_counts, prep, test_ids)

  x_train <- train_mat$X
  x_test <- test_mat$X

  p <- ncol(x_train)

  keepx_grid_use <- config$keepx_grid[config$keepx_grid <= p]

  if (length(keepx_grid_use) == 0) {
    keepx_grid_use <- min(10, p)
  }

  ncomp_use <- min(
    config$ncomp,
    nlevels(y_train) - 1,
    ncol(x_train)
  )

  ncomp_use <- max(1, ncomp_use)

  # sPLS-DA requires at least two classes in the training split.
  if (nlevels(droplevels(y_train)) < 2) {
    pred <- factor(rep(NA_character_, length(y_test)), levels = levels(y_train))

    return(list(
      metrics = tibble(
        accuracy = NA_real_,
        bal_accuracy = NA_real_,
        mcc = NA_real_,
        f1_macro = NA_real_,
        ncomp = ncomp_use,
        keepX = NA_character_,
        n_train = nrow(x_train),
        n_test = nrow(x_test),
        p = p
      ),
      preds = tibble(
        doc_id = meta_test$doc_id,
        truth = factor(y_test, levels = levels(y_train)),
        pred = pred
      ),
      best = tibble(
        ncomp = ncomp_use,
        keepX = NA_character_
      )
    ))
  }

  set.seed(seed)

  # Inner cross-validation is restricted to the training set. The number of folds
  # is capped by the smallest class size to avoid empty-class folds.
  folds_inner <- min(5, min(table(y_train)))
  folds_inner <- max(2, folds_inner)

  tune_res <- suppressMessages(
    mixOmics::tune.splsda(
      X = x_train,
      Y = y_train,
      ncomp = ncomp_use,
      test.keepX = keepx_grid_use,
      validation = "Mfold",
      folds = folds_inner,
      dist = "max.dist",
      progressBar = FALSE
    )
  )

  best_keepX <- tune_res$choice.keepX

  model <- mixOmics::splsda(
    X = x_train,
    Y = y_train,
    ncomp = ncomp_use,
    keepX = best_keepX
  )

  pred_test <- predict(model, x_test, dist = "max.dist")

  pred <- factor(
    pred_test$class$max.dist[, ncomp_use],
    levels = levels(y_train)
  )

  y_test <- factor(y_test, levels = levels(y_train))

  metrics <- compute_metrics(y_test, pred) %>%
    mutate(
      ncomp = ncomp_use,
      keepX = paste(best_keepX, collapse = ","),
      n_train = nrow(x_train),
      n_test = nrow(x_test),
      p = p
    )

  preds_tbl <- tibble(
    doc_id = meta_test$doc_id,
    truth = factor(y_test, levels = levels(y_train)),
    pred = factor(pred, levels = levels(y_train))
  )

  best_tbl <- tibble(
    ncomp = ncomp_use,
    keepX = paste(best_keepX, collapse = ",")
  )

  list(
    metrics = metrics,
    preds = preds_tbl,
    best = best_tbl
  )
}

# ------------------------------------------------------------------------------
# 4) Run Monte Carlo evaluation
# ------------------------------------------------------------------------------

res_list <- purrr::map(iter_ids, function(i) {

  t_start <- Sys.time()

  cat(sprintf(
    "\n[sPLS-DA | %s | %s] iteration %d / %d",
    config$task,
    config$leakage,
    i,
    length(iter_ids)
  ))

  split_i <- splits %>%
    filter(iter == i)

  train_ids <- split_i %>%
    filter(set == "train") %>%
    pull(doc_id)

  test_ids <- split_i %>%
    filter(set == "test") %>%
    pull(doc_id)

  out <- fit_one_split_from_ids(
    train_ids = train_ids,
    test_ids = test_ids,
    doc_counts = doc_counts,
    doc_meta = doc_meta,
    config = config,
    seed = 3000 + i
  )

  t_end <- Sys.time()
  elapsed_sec <- as.numeric(difftime(t_end, t_start, units = "secs"))

  cat(sprintf(" | acc = %.3f | time = %.2f", out$metrics$accuracy, elapsed_sec))

  out
})

metrics_log <- bind_rows(purrr::map(res_list, "metrics")) %>%
  mutate(iter = iter_ids)

preds_log <- bind_rows(
  purrr::map2(res_list, iter_ids, function(res, i) {
    res$preds %>% mutate(iter = i)
  })
)

best_log <- bind_rows(
  purrr::map2(res_list, iter_ids, function(res, i) {
    res$best %>% mutate(iter = i)
  })
)

# ------------------------------------------------------------------------------
# 5) Inspect and save outputs
# ------------------------------------------------------------------------------

metrics_summary <- metrics_log %>%
  summarise(
    accuracy_mean = mean(accuracy, na.rm = TRUE),
    accuracy_sd = sd(accuracy, na.rm = TRUE),
    bal_accuracy_mean = mean(bal_accuracy, na.rm = TRUE),
    bal_accuracy_sd = sd(bal_accuracy, na.rm = TRUE),
    mcc_mean = mean(mcc, na.rm = TRUE),
    mcc_sd = sd(mcc, na.rm = TRUE),
    f1_macro_mean = mean(f1_macro, na.rm = TRUE),
    f1_macro_sd = sd(f1_macro, na.rm = TRUE)
  )

print(metrics_summary)

write_csv(
  metrics_log,
  paste0("results/spls_metrics_", config$task, "_", config$leakage, ".csv")
)

write_csv(
  preds_log,
  paste0("results/spls_preds_", config$task, "_", config$leakage, ".csv")
)

write_csv(
  best_log,
  paste0("results/spls_bestparams_", config$task, "_", config$leakage, ".csv")
)
