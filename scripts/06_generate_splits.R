# ------------------------------------------------------------------------------
# Script Name: 07_generate_splits.R
#
# Purpose:
#   Generate reproducible shared Monte Carlo train/test splits for
#   document-level literary classification.
#
#   Ternary splits are created for the full three-class task
#   (Inferno / Purgatorio / Paradiso).
#
#   Binary splits are then derived by filtering the same split assignments
#   to the Inferno / Paradiso subset, preserving the paired comparison logic
#   across classification settings.
# ------------------------------------------------------------------------------

source("R/setup.R")

# ------------------------------------------------------------------------------
# 0) Configuration
# ------------------------------------------------------------------------------

N_ITER <- 500
PROP_TRAIN <- 0.80
SEED_BASE <- 1234

cantica_levels <- c("Inferno", "Purgatorio", "Paradiso")

# ------------------------------------------------------------------------------
# 1) Load document metadata
# ------------------------------------------------------------------------------

doc_meta <- readRDS("data/Dante_doc_meta.RdS") %>%
  mutate(
    cantica = factor(cantica, levels = cantica_levels),
    doc_id = as.character(doc_id)
  ) %>%
  arrange(cantica, canto_id)

stopifnot(all(c("doc_id", "cantica", "canto_id") %in% names(doc_meta)))
stopifnot(!anyDuplicated(doc_meta$doc_id))

# ------------------------------------------------------------------------------
# 2) Helper: reproduce archived split logic
# ------------------------------------------------------------------------------

make_shared_split_table <- function(doc_meta,
                                    n_iter = 500,
                                    prop_train = 0.80,
                                    seed_base = 1234) {
  out <- vector("list", n_iter)

  for (i in seq_len(n_iter)) {
    set.seed(seed_base + i)

    idx <- seq_len(nrow(doc_meta))

    train_idx <- unlist(
      tapply(idx, doc_meta$cantica, function(ii) {
        sample(
          ii,
          size = max(1, ceiling(length(ii) * prop_train))
        )
      }),
      use.names = FALSE
    )

    train_idx <- sort(unique(train_idx))
    test_idx <- setdiff(idx, train_idx)

    out[[i]] <- bind_rows(
      tibble(
        iter = i,
        doc_id = doc_meta$doc_id[train_idx],
        set = "train"
      ),
      tibble(
        iter = i,
        doc_id = doc_meta$doc_id[test_idx],
        set = "test"
      )
    )
  }

  bind_rows(out)
}

# ------------------------------------------------------------------------------
# 3) Generate ternary splits
# ------------------------------------------------------------------------------

splits_ternary <- make_shared_split_table(
  doc_meta = doc_meta,
  n_iter = N_ITER,
  prop_train = PROP_TRAIN,
  seed_base = SEED_BASE
) %>%
  left_join(
    doc_meta %>% select(doc_id, cantica, canto_id),
    by = "doc_id"
  ) %>%
  mutate(
    task = "ternary",
    set = factor(set, levels = c("train", "test")),
    cantica = factor(cantica, levels = cantica_levels)
  ) %>%
  arrange(iter, set, cantica, canto_id)

# ------------------------------------------------------------------------------
# 4) Derive binary splits from the same assignments
# ------------------------------------------------------------------------------

splits_binary <- splits_ternary %>%
  filter(cantica %in% c("Inferno", "Paradiso")) %>%
  mutate(
    task = "binary",
    cantica = droplevels(cantica)
  ) %>%
  arrange(iter, set, cantica, canto_id)

# ------------------------------------------------------------------------------
# 5) Diagnostics
# ------------------------------------------------------------------------------

cat("\nTernary split counts:\n")

print(
  splits_ternary %>%
    count(iter, set, cantica, name = "n") %>%
    group_by(set, cantica) %>%
    summarise(
      min_n = min(n),
      max_n = max(n),
      .groups = "drop"
    )
)

cat("\nBinary split counts:\n")

print(
  splits_binary %>%
    count(iter, set, cantica, name = "n") %>%
    group_by(set, cantica) %>%
    summarise(
      min_n = min(n),
      max_n = max(n),
      .groups = "drop"
    )
)

# Every split should contain all expected classes in both train and test.
stopifnot(
  all(
    splits_ternary %>%
      count(iter, set, cantica) %>%
      count(iter, set, name = "n_classes") %>%
      pull(n_classes) == 3
  )
)

stopifnot(
  all(
    splits_binary %>%
      count(iter, set, cantica) %>%
      count(iter, set, name = "n_classes") %>%
      pull(n_classes) == 2
  )
)

# ------------------------------------------------------------------------------
# 6) Save outputs
# ------------------------------------------------------------------------------

write_csv(splits_ternary, "models/splits_ternary.csv")
write_csv(splits_binary, "models/splits_binary.csv")

cat("\nSaved:\n")
cat("  models/splits_ternary.csv\n")
cat("  models/splits_binary.csv\n")
