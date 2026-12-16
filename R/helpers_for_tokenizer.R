# helpers_for_tokenizer_v2.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(stringr)
  library(stringi)
})

# ------------------------------------------------------------------------------
# 1) Helpers
# ------------------------------------------------------------------------------

normalize_apostrophes_ascii <- function(x) {
  stringi::stri_replace_all_regex(x, "[‘’`´']", "'")
}

clean_text_keep_apostrophe <- function(x) {
  x %>%
    stringi::stri_trans_general("NFC") %>%
    normalize_apostrophes_ascii() %>%
    # Replace punctuation with space, but keep apostrophe and letters
    stringr::str_replace_all("[^\\p{L}'\\s]", " ") %>%
    stringr::str_squish()
}

tokenize_final_whitespace <- function(x, to_lower = TRUE) {
  x2 <- x %>%
    stringr::str_replace_all("'", " ") %>%
    stringr::str_squish()

  if (identical(x2, "")) {
    return(character(0))
  }

  toks <- strsplit(x2, "\\s+")[[1]]

  if (isTRUE(to_lower)) {
    toks <- stringi::stri_trans_tolower(toks)
  }

  toks
}

# ------------------------------------------------------------------------------
# 2) Apostrophe classifier
#    Classifies one apostrophic event from its local left/right segments
# ------------------------------------------------------------------------------

apostrophe_classifier_factory <- function() {
  apocope_lex <- c(
    "va", "da", "sta", "di", "po", "de", "e", "i",
    "a", "se", "ne", "com", "ond", "ver"
  )

  clitics <- c("m", "t", "s", "v", "n", "c", "l", "gl")

  lexical_elide <- c(
    "tant", "quant", "quest", "quell", "sant", "un", "d",
    "diss", "vid", "fec", "rispuos",
    "altr", "mentr", "ogn", "ell", "tutt",
    "grand", "molt", "incontr", "ciascun",
    "sovr", "sanz"
  )

  fusion_targets <- c(
    "ch", "com", "quand", "dov", "cos", "ond", "perch", "ov", "che", "perche",
    "vegg", "poss", "cred", "ebb"
  )

  pronouns <- c("i", "io", "egli", "esso", "ei", "essa", "esse", "essi", "el", "elli", "e'")

  function(left, right) {
    # Apheresis
    if (is.na(left) || left == "") {
      return("apheresis")
    }

    # Apocope
    if (is.na(right) || right == "") {
      return("apocope")
    }

    # Crasis / contraction
    if (left %in% fusion_targets && right %in% pronouns) {
      return("crasis_contraction")
    }

    # Clitic elision
    if (left %in% clitics) {
      return("clitic_elision")
    }

    # Lexical elision
    if (left %in% lexical_elide) {
      return("non_clitic_elision")
    }

    # Forms like ch'era, ch'è, com'altro, ond'ella:
    # not crasis, but still regular non-clitic elision
    if (left %in% fusion_targets) {
      return("non_clitic_elision")
    }

    # Residual fallback
    return("general_elision")
  }
}

# ------------------------------------------------------------------------------
# 3) Extract apostrophe events from one orthographic token
#    Returns one row per apostrophe event
# ------------------------------------------------------------------------------

extract_apostrophe_events_from_token <- function(token_raw, to_lower = TRUE) {
  classify_apostrophe <- apostrophe_classifier_factory()

  token_raw  <- normalize_apostrophes_ascii(token_raw)
  token_norm <- if (isTRUE(to_lower)) stringi::stri_trans_tolower(token_raw) else token_raw

  if (!stringr::str_detect(token_norm, "'")) {
    return(tibble())
  }

  starts_with_apo <- stringr::str_detect(token_norm, "^'")
  ends_with_apo   <- stringr::str_detect(token_norm, "'$")

  parts_raw  <- strsplit(token_raw,  "'", fixed = TRUE)[[1]]
  parts_norm <- strsplit(token_norm, "'", fixed = TRUE)[[1]]

  keep <- parts_norm != ""
  parts_raw  <- parts_raw[keep]
  parts_norm <- parts_norm[keep]

  out <- list()
  k <- 1

  # Initial apostrophe: apheresis
  if (starts_with_apo && length(parts_norm) >= 1) {
    out[[k]] <- tibble(
      event_id    = k,
      token_raw   = token_raw,
      left_raw    = NA_character_,
      right_raw   = parts_raw[1],
      left_norm   = NA_character_,
      right_norm  = parts_norm[1],
      case        = classify_apostrophe(NA_character_, parts_norm[1]),
      attach_side = "right"
    )
    k <- k + 1
  }

  # Internal apostrophes
  if (length(parts_norm) >= 2) {
    for (i in seq_len(length(parts_norm) - 1)) {
      out[[k]] <- tibble(
        event_id    = k,
        token_raw   = token_raw,
        left_raw    = parts_raw[i],
        right_raw   = parts_raw[i + 1],
        left_norm   = parts_norm[i],
        right_norm  = parts_norm[i + 1],
        case        = classify_apostrophe(parts_norm[i], parts_norm[i + 1]),
        attach_side = "left"
      )
      k <- k + 1
    }
  }

  # Final apostrophe: apocope
  if (ends_with_apo && length(parts_norm) >= 1) {
    last_i <- length(parts_norm)
    out[[k]] <- tibble(
      event_id    = k,
      token_raw   = token_raw,
      left_raw    = parts_raw[last_i],
      right_raw   = NA_character_,
      left_norm   = parts_norm[last_i],
      right_norm  = NA_character_,
      case        = classify_apostrophe(parts_norm[last_i], NA_character_),
      attach_side = "left"
    )
  }

  bind_rows(out)
}

# ------------------------------------------------------------------------------
# 4) Reconstruct a surface token with apostrophe restored
#    This is not intended as a philological reconstruction of the original token,
#    but as a functional surface form useful for downstream contextual analyses.
# ------------------------------------------------------------------------------

reconstruct_surface_token <- function(token, has_apo = FALSE, case = NA_character_) {
  if (is.na(token) || token == "") {
    return(token)
  }

  if (isFALSE(has_apo) || is.na(has_apo)) {
    return(token)
  }

  case <- ifelse(is.na(case), "", case)

  # Leading apostrophe
  if (stringr::str_detect(case, "apheresis")) {
    # Rare combined case: preserve both sides if explicitly encoded
    if (stringr::str_detect(case, "apocope|elision|contraction")) {
      return(paste0("'", token, "'"))
    }
    return(paste0("'", token))
  }

  # Default: trailing apostrophe
  paste0(token, "'")
}

# ------------------------------------------------------------------------------
# 5) Tokenize one verse
# ------------------------------------------------------------------------------

tokenize_one_verse <- function(text,
                               meta_row = NULL,
                               to_lower_output = FALSE) {
  verse_raw  <- text
  text_clean <- clean_text_keep_apostrophe(text)

  # Orthographic tokens with apostrophes preserved
  orth_tokens_raw <- if (identical(text_clean, "")) {
    character(0)
  } else {
    strsplit(text_clean, "\\s+")[[1]]
  }

  # Final token stream after replacing apostrophes with whitespace
  final_tokens_raw <- tokenize_final_whitespace(text_clean, to_lower = FALSE)
  final_tokens_out <- if (isTRUE(to_lower_output)) {
    stringi::stri_trans_tolower(final_tokens_raw)
  } else {
    final_tokens_raw
  }
  final_tokens_norm <- stringi::stri_trans_tolower(final_tokens_raw)

  df_tokens <- tibble(
    verse_raw      = verse_raw,
    verse_clean    = text_clean,
    token_in_verse = seq_along(final_tokens_raw),
    token_raw      = final_tokens_raw,
    token_norm     = final_tokens_norm,
    token          = final_tokens_out,
    has_apo        = FALSE,
    case           = NA_character_
  )

  if (length(orth_tokens_raw) == 0) {
    df_tokens <- df_tokens %>%
      mutate(
        token_surface = token_raw
      )

    if (!is.null(meta_row)) {
      df_tokens <- bind_cols(meta_row[rep(1, nrow(df_tokens)), , drop = FALSE], df_tokens)
    }
    return(df_tokens)
  }

  # Walk through orthographic tokens and map apostrophe events
  pointer <- 1L

  for (orth_tok in orth_tokens_raw) {
    pieces_raw  <- tokenize_final_whitespace(orth_tok, to_lower = FALSE)
    pieces_norm <- stringi::stri_trans_tolower(pieces_raw)
    n_pieces    <- length(pieces_raw)

    if (n_pieces == 0) next

    idx_range <- pointer:(pointer + n_pieces - 1L)

    if (stringr::str_detect(orth_tok, "'")) {
      ev <- extract_apostrophe_events_from_token(orth_tok, to_lower = TRUE)

      if (nrow(ev) > 0) {
        for (j in seq_len(nrow(ev))) {
          if (ev$attach_side[j] == "right") {
            target_piece <- ev$right_norm[j]
            hit <- which(df_tokens$token_norm[idx_range] == target_piece)[1]
          } else {
            target_piece <- ev$left_norm[j]
            hits <- which(df_tokens$token_norm[idx_range] == target_piece)
            hit <- if (length(hits) == 0) NA_integer_ else hits[length(hits)]
          }

          if (!is.na(hit)) {
            global_idx <- idx_range[hit]
            df_tokens$has_apo[global_idx] <- TRUE

            if (is.na(df_tokens$case[global_idx])) {
              df_tokens$case[global_idx] <- ev$case[j]
            } else {
              df_tokens$case[global_idx] <- paste(df_tokens$case[global_idx], ev$case[j], sep = " + ")
            }
          }
        }
      }
    }

    pointer <- pointer + n_pieces
  }

  df_tokens <- df_tokens %>%
    mutate(
      token_surface = mapply(
        reconstruct_surface_token,
        token_raw,
        has_apo,
        case,
        USE.NAMES = FALSE
      ),
      token_surface = stringr::str_replace_all(token_surface, "’", "'")
    )

  if (!is.null(meta_row)) {
    df_tokens <- bind_cols(meta_row[rep(1, nrow(df_tokens)), , drop = FALSE], df_tokens)
  }

  df_tokens
}

# ------------------------------------------------------------------------------
# 6) Process full poem
# ------------------------------------------------------------------------------

tokenize_poem_verse_based <- function(df,
                                      text_col = "testo",
                                      id_cols = NULL,
                                      to_lower_output = FALSE) {
  stopifnot(is.data.frame(df))
  stopifnot(text_col %in% names(df))

  if (is.null(id_cols)) {
    id_cols <- character(0)
  }

  purrr::map_dfr(seq_len(nrow(df)), function(i) {
    meta_row <- if (length(id_cols) > 0) df[i, id_cols, drop = FALSE] else NULL

    tokenize_one_verse(
      text = df[[text_col]][i],
      meta_row = meta_row,
      to_lower_output = to_lower_output
    )
  })
}
