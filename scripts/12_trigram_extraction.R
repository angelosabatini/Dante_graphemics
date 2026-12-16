# -------------------------------------------------------------------
# V/C trigram extraction by canto
# -------------------------------------------------------------------
#
# Description:
#   Extracts V/C trigram occurrences from the tokenized text of Dante's
#   Divina Commedia, preserving readable surface contexts.
#
# Input:
#   - data/Divina_Commedia_tokenized.RdS
#
# Output:
#   - outputs/data/trigrams_by_canto_short.Rds
#   - outputs/data/trigrams_by_canto_extended.Rds
#   - outputs/tables/trigram_counts.csv
# -------------------------------------------------------------------

source("R/setup.R")
source("R/vc_alphabet.R")

# -------------------------------------------------------------------
# 0) Helpers
# -------------------------------------------------------------------

build_text_by_canto <- function(df_tokens) {

  token_column <- case_when(
    "token_surface" %in% names(df_tokens) ~ "token_surface",
    "token_raw" %in% names(df_tokens) ~ "token_raw",
    TRUE ~ "token"
  )

  df_tokens %>%
    mutate(
      cantica = factor(
        cantica,
        levels = c("Inferno", "Purgatorio", "Paradiso")
      )
    ) %>%
    group_by(cantica, canto, canto_id) %>%
    summarise(
      text_surface = stringr::str_c(
        .data[[token_column]],
        collapse = " "
      ),
      .groups = "drop"
    ) %>%
    mutate(
      text_surface = stringi::stri_trans_general(
        text_surface,
        "NFC"
      )
    ) %>%
    arrange(cantica, canto_id) %>%
    mutate(
      canto_global = row_number()
    )
}

prepare_sequences_surface <- function(text_surface, vowels_lat, consonants_lat) {
  char_seq <- strsplit(text_surface, "", fixed = TRUE)[[1]]
  char_low <- stringr::str_to_lower(char_seq)

  vc_seq <- rep(" ", length(char_seq))
  vc_seq[char_low %in% vowels_lat] <- "V"
  vc_seq[char_low %in% consonants_lat] <- "C"

  list(
    char_seq = char_seq,
    vc_seq = vc_seq
  )
}

extract_match_context <- function(char_seq, vc_seq, pattern = "CCC", n_spaces = 1) {
  char_pos <- seq_along(char_seq)
  text_seq <- char_seq

  is_valid <- vc_seq != " "
  vc_ns <- vc_seq[is_valid]
  pos_ns <- char_pos[is_valid]

  n <- length(vc_ns)

  if (n < 3) {
    return(tibble::tibble())
  }

  starts <- which(
    vapply(seq_len(n - 2), function(i) {
      paste0(vc_ns[i:(i + 2)], collapse = "") == pattern
    }, logical(1))
  )

  if (length(starts) == 0) {
    return(tibble::tibble())
  }

  results <- vector("list", length(starts))

  for (i in seq_along(starts)) {
    start_ns <- starts[i]
    mid_ns <- start_ns + 1
    end_ns <- start_ns + 2

    start_pos <- pos_ns[start_ns]
    mid_pos <- pos_ns[mid_ns]
    end_pos <- pos_ns[end_ns]

    if (start_pos > 1) {
      left_spaces <- which(vc_seq[1:(start_pos - 1)] == " ")

      left_space <- if (length(left_spaces) >= n_spaces) {
        left_spaces[length(left_spaces) - n_spaces + 1]
      } else if (length(left_spaces) >= 1) {
        left_spaces[1]
      } else {
        0
      }
    } else {
      left_space <- 0
    }

    if (end_pos < length(vc_seq)) {
      right_seq <- vc_seq[(end_pos + 1):length(vc_seq)]
      right_spaces <- which(right_seq == " ")

      right_space <- if (length(right_spaces) >= n_spaces) {
        end_pos + right_spaces[n_spaces]
      } else if (length(right_spaces) >= 1) {
        end_pos + right_spaces[1]
      } else {
        length(vc_seq) + 1
      }
    } else {
      right_space <- length(vc_seq) + 1
    }

    context_range <- (left_space + 1):(right_space - 1)

    context_str <- stringr::str_squish(
      paste0(text_seq[context_range], collapse = "")
    )

    pattern_str <- stringr::str_to_lower(
      paste0(text_seq[c(start_pos, mid_pos, end_pos)], collapse = "")
    )

    results[[i]] <- tibble::tibble(
      match_id = i,
      match_center_pos = mid_pos,
      vc_index_mid = mid_ns,
      context = context_str,
      pattern_str = pattern_str
    )
  }

  dplyr::bind_rows(results)
}

extract_trigrams_one_canto <- function(
    text_surface,
    cantica,
    canto,
    canto_id,
    canto_global,
    n_spaces = 1
) {
  seqs <- prepare_sequences_surface(
    text_surface = text_surface,
    vowels_lat = vowels_lat,
    consonants_lat = consonants_lat
  )

  char_seq <- seqs$char_seq
  vc_seq <- seqs$vc_seq

  trigram_patterns <- c("CCC", "CCV", "VVV", "VVC", "CVV", "CVC", "VCV", "VCC")

  purrr::map_dfr(
    trigram_patterns,
    function(pattern) {
      extract_match_context(
        char_seq = char_seq,
        vc_seq = vc_seq,
        pattern = pattern,
        n_spaces = n_spaces
      ) %>%
        mutate(trigram = pattern)
    }
  ) %>%
    mutate(
      cantica = cantica,
      canto = canto,
      canto_id = canto_id,
      canto_global = canto_global
    )
}

process_trigrams_by_canto <- function(
    input_path = "data/Divina_Commedia_tokenized.RdS",
    output_path = "outputs/data/trigrams_by_canto.RdS",
    n_spaces = 1
) {
  df_tokens <- readRDS(input_path)

  text_by_canto <- build_text_by_canto(df_tokens)

  df_trigrams <- purrr::pmap_dfr(
    text_by_canto,
    function(cantica, canto, canto_id, text_surface, canto_global) {
      extract_trigrams_one_canto(
        text_surface = text_surface,
        cantica = cantica,
        canto = canto,
        canto_id = canto_id,
        canto_global = canto_global,
        n_spaces = n_spaces
      )
    }
  )

  trigram_patterns <- c("CCC", "CCV", "VVV", "VVC", "CVV", "CVC", "VCV", "VCC")

  stopifnot(all(df_trigrams$trigram %in% trigram_patterns))
  stopifnot(!any(is.na(df_trigrams$context)))
  stopifnot(!any(is.na(df_trigrams$pattern_str)))

  saveRDS(df_trigrams, output_path)

  invisible(df_trigrams)
}

# -------------------------------------------------------------------
# 1) Run short and extended extraction
# -------------------------------------------------------------------

dir.create("outputs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

df_trigrams_short <- process_trigrams_by_canto(
  input_path = "data/Divina_Commedia_tokenized.RdS",
  output_path = "outputs/data/trigrams_by_canto_short.Rds",
  n_spaces = 1
)

df_trigrams_extended <- process_trigrams_by_canto(
  input_path = "data/Divina_Commedia_tokenized.RdS",
  output_path = "outputs/data/trigrams_by_canto_extended.Rds",
  n_spaces = 2
)

# -------------------------------------------------------------------
# 2) Save summary counts
# -------------------------------------------------------------------

trigram_counts <- df_trigrams_short %>%
  count(trigram, sort = TRUE)

trigram_counts_by_canto <- df_trigrams_short %>%
  count(cantica, canto, canto_id, canto_global, trigram, name = "n")

trigram_pattern_counts <- df_trigrams_short %>%
  count(pattern_str, trigram, sort = TRUE)

write.csv(
  trigram_counts,
  "outputs/tables/trigram_counts.csv",
  row.names = FALSE
)

write.csv(
  trigram_counts_by_canto,
  "outputs/tables/trigram_counts_by_canto.csv",
  row.names = FALSE
)

write.csv(
  trigram_pattern_counts,
  "outputs/tables/trigram_pattern_counts.csv",
  row.names = FALSE
)
