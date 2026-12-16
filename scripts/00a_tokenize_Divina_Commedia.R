source("R/helpers_for_tokenizer.R")

# -------------------------------------------------------------------
# 0) Data sample
# -------------------------------------------------------------------

df <- readRDS("data/Divina_Commedia.RdS")

system.time({
  df_tok <- tokenize_poem_verse_based(
    df,
    text_col = "testo",
    id_cols = c("line_id", "verse_id", "canto_id", "cantica", "canto", "terzina", "verso"),
    to_lower_output = FALSE
  )
})

# ------------------------------------------------------------------------------
# 1) Canonical outputs for downstream modelling
# ------------------------------------------------------------------------------

dir.create("data", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

# Classifier-compatible token table
Dante_tokens <- df_tok %>%
  mutate(
    doc_id = paste0(cantica, "_", sprintf("%02d", canto_id))
  ) %>%
  dplyr::select(
    doc_id,
    cantica,
    canto_id,
    token,
  )

# Optional: also keep the JCLS canonical name
saveRDS(
  df_tok,
  "data/Divina_Commedia_tokenized.RdS"
)

saveRDS(
  Dante_tokens,
  "data/Dante_tokens.RdS"
)

# Document metadata, one row per canto
Dante_doc_meta <- Dante_tokens %>%
  distinct(doc_id, cantica, canto_id) %>%
  arrange(
    factor(cantica, levels = c("Inferno", "Purgatorio", "Paradiso")),
    canto_id
  )

saveRDS(
  Dante_doc_meta,
  "data/Dante_doc_meta.RdS"
)
