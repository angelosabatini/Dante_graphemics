# ------------------------------------------------------------------------------
# Script Name: build_stopwords_v2.R
#
# Purpose:
#   Build a data-driven + manual stopword list for Dante's Divina Commedia
#   using tokenizer 2.0 (no left/right logic).
#
# Output:
#   - model/stopwords_Dante_v2.txt
#   - results/stopword_analysis_v2.RdS
# ------------------------------------------------------------------------------

source("R/setup.R")

# ------------------------------------------------------------------------------
# 0) Load data
# ------------------------------------------------------------------------------
source("R/helpers_for_tokenizer.R")

df_tokens_aug <- readRDS("data/Divina_Commedia_tokenized.RdS")

# ------------------------------------------------------------------------------
# 1) Build lexical stream (Tokenizer 2.0 compliant)
# ------------------------------------------------------------------------------
lex_tbl <- df_tokens_aug %>%
  mutate(
    doc_id = paste(cantica, canto_id, sep = "_"),
    tok = stringi::stri_trans_tolower(token)
  ) %>%
  filter(
    !is.na(tok),
    tok != "",
    str_detect(tok, "^\\p{L}+$")
  )

# ------------------------------------------------------------------------------
# 2) Frequency and dispersion
# ------------------------------------------------------------------------------
# Global frequency
freq_tbl <- lex_tbl %>%
  count(tok, name = "n") %>%
  mutate(p = n / sum(n))

# Dispersion across cantos
disp_tbl <- lex_tbl %>%
  distinct(doc_id, tok) %>%
  count(tok, name = "df")

n_docs <- n_distinct(lex_tbl$doc_id)

disp_tbl <- disp_tbl %>%
  mutate(prop_doc = df / n_docs)

# ------------------------------------------------------------------------------
# 3) Candidate ranking
# ------------------------------------------------------------------------------
cand_tbl <- freq_tbl %>%
  inner_join(disp_tbl, by = "tok") %>%
  mutate(
    score = scale(log1p(n))[,1] + scale(prop_doc)[,1]
  ) %>%
  arrange(desc(score))

# ------------------------------------------------------------------------------
# 4) Data-driven stopword candidates
# ------------------------------------------------------------------------------
stop_core <- cand_tbl %>%
  filter(n >= 800, prop_doc >= 0.85) %>%
  pull(tok)

stop_extended <- cand_tbl %>%
  filter(n >= 300, prop_doc >= 0.70) %>%
  pull(tok)

stop_domain_candidates <- cand_tbl %>%
  filter(n >= 200, prop_doc >= 0.70) %>%
  anti_join(tibble(tok = stop_extended), by = "tok") %>%
  slice_head(n = 200)

# ------------------------------------------------------------------------------
# 5) Manual stopword list (cleaned for tokenizer 2.0)
# ------------------------------------------------------------------------------
stop_dante_manual <- c(

  # articles / prepositions / conjunctions
  "e","ed","che","la","il","lo","le","li","un","una","i",
  "di","de","da","in","per","con","tra","su",
  "al","del","dal","nel",
  "ma","se","o","né",

  # pronouns
  "io","tu","me","te","mi","ti","si","sé","ne","noi","voi","lui",
  "mio","mia","tuo","tua","suo","sua","lor","elli",

  # demonstratives / relatives
  "questo","questa","quella","quel","ciò","chi","cui","qual","quanto",
  "tutti","altri",

  # auxiliaries
  "è","era","fu","son","ha","avea","esser",

  # adverbs / general words
  "qui","là","dove","quando","perché"
)

# ------------------------------------------------------------------------------
# 6) Final stopword list (hybrid)
# ------------------------------------------------------------------------------
stop_dante_v2 <- unique(c(
  stop_core,
  stop_dante_manual
))

# ------------------------------------------------------------------------------
# 7) Save outputs (versioned)
# ------------------------------------------------------------------------------
write_lines(stop_dante_v2, "models/stopwords_Dante.txt")

out <- list(
  candidates = cand_tbl,
  stop_core = stop_core,
  stop_extended = stop_extended,
  stop_domain_candidates = stop_domain_candidates,
  stop_final = stop_dante_v2
)

saveRDS(out, "results/stopword_analysis.RdS")

# ------------------------------------------------------------------------------
# 8) Quick diagnostics (optional)
# ------------------------------------------------------------------------------
cat("Total tokens:", nrow(lex_tbl), "\n")
cat("Unique tokens:", n_distinct(lex_tbl$tok), "\n")
cat("Stopwords (v2):", length(stop_dante_v2), "\n")

head(cand_tbl, 20)

stop_dante_v2 <- setdiff(stop_dante_v2, "non")
write_lines(stop_dante_v2, "models/stopwords_Dante.txt")

sum(lex_tbl$tok %in% stop_dante_v2) / nrow(lex_tbl)

n_distinct(lex_tbl$tok)
n_distinct(lex_tbl$tok[!(lex_tbl$tok %in% stop_dante_v2)])

stop_dante_v2_plus <- unique(c(
  stop_dante_v2,
  cand_tbl %>%
    filter(n >= 200, prop_doc >= 0.80) %>%
    pull(tok)
))
stop_dante_v2_plus <- setdiff(stop_dante_v2_plus, c("occhi", "ben"))
sum(lex_tbl$tok %in% stop_dante_v2_plus) / nrow(lex_tbl)
