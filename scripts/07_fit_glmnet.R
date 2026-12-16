# ------------------------------------------------------------------------------
# Script Name: 08_fit_glmnet.R
#
# Purpose:
#   Train and evaluate elastic net-regularized logistic regression classifiers
#   for document-level literary classification using reproducible Monte Carlo
#   splits.
#
#   The script implements:
#     1. train/test separation by externally defined splits;
#     2. leakage-free or intentionally leaky vocabulary construction;
#     3. inner resampling for hyperparameter tuning;
#     4. out-of-sample prediction and performance logging.
#
#   The same structure is mirrored in the SVM script, so that classifier
#   comparison differs only in the learner and its tuning grid.
# ------------------------------------------------------------------------------

source("R/setup.R")

# ------------------------------------------------------------------------------
# 0) Configuration
# ------------------------------------------------------------------------------

config <- list(
  task = "ternary",   # "binary" or "ternary"
  leakage = "free",   # "free" or "leaky"
  n_iter = 100,
  weighting = "tf",
  max_tokens = 500,
  parallel = FALSE
)

stopifnot(config$task %in% c("binary", "ternary"))
stopifnot(config$leakage %in% c("free", "leaky"))
stopifnot(config$weighting == "tf")

# Optional parallel execution is a computational convenience only.
# It does not change the statistical design of the workflow.
if (isTRUE(config$parallel)) {
  future::plan(future::multisession, workers = parallel::detectCores() - 1)
} else {
  future::plan(future::sequential)
}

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

# The binary task reuses the same split assignments, restricted to the
# Inferno/Paradiso subset. This preserves comparability between binary and
# ternary settings without introducing a second split-generation mechanism.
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

# The input corpus is already tokenized. This script starts from token-level data
# and constructs document-level term-frequency counts. Tokenization is treated as
# an upstream corpus-construction step, not as part of the classifier-comparison
# workflow.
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

# build_target_split()
#
# Creates factor-valued training and test labels with a common level structure.
# This avoids accidental level dropping, especially in small test sets.
build_target_split <- function(meta_train, meta_test) {
  y_train <- factor(meta_train$cantica)
  y_test <- factor(meta_test$cantica, levels = levels(y_train))

  list(
    y_train = y_train,
    y_test = y_test
  )
}

# fit_text_preprocessor()
#
# Learns the text feature space from a supplied corpus.
#
# In leakage-free mode, the supplied corpus is the training set only.
# In leaky mode, the supplied corpus is the full task corpus. This second option
# is intentionally included as a sensitivity condition, not as a recommended
# practice.
#
# The function ranks tokens by total term frequency and keeps the top-k
# vocabulary. IDF values are computed for compatibility with possible extensions,
# although the present protocol uses raw term frequencies.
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

# transform_text()
#
# Applies a learned vocabulary to a specified set of documents and returns a
# document-term matrix.
#
# Importantly, this function does not learn a new vocabulary. It only applies the
# vocabulary already learned by fit_text_preprocessor().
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

# compute_metrics()
#
# Computes a compact set of classification metrics for each Monte Carlo
# replicate. These metrics are later compared across classifiers using paired
# or independent non-parametric tests.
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

# fit_one_split_from_ids()
#
# Executes one complete Monte Carlo iteration:
#
#   split -> vocabulary learning -> matrix construction -> inner tuning
#   -> final training -> test prediction -> metric computation
#
# The external test set is never used for hyperparameter tuning. In leakage-free
# mode, it is also excluded from vocabulary selection.
fit_one_split_from_ids <- function(train_ids,
                                   test_ids,
                                   doc_counts,
                                   doc_meta,
                                   config,
                                   grid,
                                   seed = 123) {

  meta_train <- doc_meta %>%
    filter(doc_id %in% train_ids) %>%
    arrange(match(doc_id, train_ids))

  meta_test <- doc_meta %>%
    filter(doc_id %in% test_ids) %>%
    arrange(match(doc_id, test_ids))

  ys <- build_target_split(meta_train, meta_test)

  counts_train <- doc_counts %>%
    filter(doc_id %in% train_ids)

  # Core leakage-control step.
  #
  # In leakage-free mode, vocabulary selection is performed inside the training
  # split. Test documents remain unseen until final prediction.
  #
  # In leaky mode, vocabulary selection is performed on the full corpus. This is
  # intentionally wrong from a validation perspective and is used only to measure
  # the effect of preprocessing leakage.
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

  df_train <- bind_cols(
    tibble(target = ys$y_train),
    as.data.frame(train_mat$X)
  )

  df_test <- bind_cols(
    tibble(target = ys$y_test),
    as.data.frame(test_mat$X)
  )

  # The recipe is estimated only on the training data.
  #
  # step_zv() removes zero-variance predictors that may appear after vocabulary
  # restriction.
  #
  # step_normalize() standardizes token-frequency variables before glmnet fitting.
  rec <- recipe(target ~ ., data = df_train) %>%
    step_zv(all_predictors()) %>%
    step_normalize(all_predictors())

  # Elastic net-regularized multinomial logistic regression specification.
  # penalty controls the overall strength of regularization:
  # larger values shrink coefficients more aggressively.
  # mixture controls the balance between ridge (mixture = 0)
  # and lasso (mixture = 1) penalization.
  # Keeping the model specification simple helps isolate the effect of the
  # validation design rather than turning the workflow into a model search exercise.
  mod <- multinom_reg(
    penalty = tune(),
    mixture = tune()
  ) %>%
    set_engine("glmnet") %>%
    set_mode("classification")

  # The workflow binds preprocessing and model fitting into a single object.
  # tidymodels then estimates preprocessing steps within the correct resampling
  # context, reducing the risk of manual leakage.
  wf <- workflow() %>%
    add_recipe(rec) %>%
    add_model(mod)

  set.seed(seed)

  # Inner cross-validation is restricted to the training set. The number of folds
  # is capped by the smallest class size to avoid empty-class folds.
  v_inner <- min(5, min(table(df_train$target)))
  v_inner <- max(2, v_inner)

  folds_inner <- vfold_cv(
    df_train,
    v = v_inner,
    strata = target
  )

  # Hyperparameter tuning is nested inside the external train/test split.
  # The test set is not touched during tuning.
  tuned <- tune_grid(
    wf,
    resamples = folds_inner,
    grid = grid,
    metrics = metric_set(accuracy, mn_log_loss),
    control = control_grid(save_pred = FALSE, verbose = FALSE)
  )

  best <- select_best(tuned, metric = "accuracy")

  wf_final <- finalize_workflow(wf, best)

  fit_final <- fit(wf_final, data = df_train)

  pred <- predict(fit_final, new_data = df_test) %>%
    bind_cols(df_test %>% select(target))

  metrics <- compute_metrics(pred$target, pred$.pred_class) %>%
    mutate(
      penalty = best$penalty,
      mixture = best$mixture,
      n_train = nrow(df_train),
      n_test = nrow(df_test),
      p = ncol(df_train) - 1
    )

  preds_tbl <- pred %>%
    transmute(
      truth = factor(target, levels = levels(df_train$target)),
      pred = factor(.pred_class, levels = levels(df_train$target))
    ) %>%
    mutate(doc_id = meta_test$doc_id)

  best_tbl <- tibble(
    penalty = best$penalty,
    mixture = best$mixture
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

# The tuning grid is deliberately small and fixed across all replicates.
# This keeps the comparison focused on validation design rather than exhaustive
# hyperparameter optimization.
grid <- grid_regular(
  penalty(range = c(-6, -2)),
  mixture(),
  levels = 10
)

res_list <- purrr::map(iter_ids, function(i) {

  t_start <- Sys.time()

  cat(sprintf(
    "\n[glmnet | %s | %s] iteration %d / %d",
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
    grid = grid,
    seed = 1000 + i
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
  paste0("results/glmnet_metrics_", config$task, "_", config$leakage, ".csv")
)

write_csv(
  preds_log,
  paste0("results/glmnet_preds_", config$task, "_", config$leakage, ".csv")
)

write_csv(
  best_log,
  paste0("results/glmnet_bestparams_", config$task, "_", config$leakage, ".csv")
)
