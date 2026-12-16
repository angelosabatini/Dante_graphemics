audit_class_general <- function(df, target_case) {

  df_case <- df %>%
    group_by(line_id) %>%
    mutate(
      prev_token = lag(token_norm),
      next_token = lead(token_norm)
    ) %>%
    ungroup() %>%
    filter(case == target_case)

  if (target_case %in% c("general_elision", "non_clitic_elision", "clitic_elision", "crasis_contraction")) {

    df_case <- df_case %>%
      mutate(context = paste0(token_norm, "'", next_token))

  } else if (target_case == "apheresis") {

    df_case <- df_case %>%
      mutate(context = paste0("'", token_norm))

  } else if (target_case == "apocope") {

    df_case <- df_case %>%
      mutate(context = paste0(token_norm, "'"))

  } else if (target_case == "apheresis + apocope") {

    df_case <- df_case %>%
      mutate(context = paste0("'", token_norm, "'"))

  } else if (target_case == "apheresis + clitic_elision") {

    df_case <- df_case %>%
      mutate(context = paste0("'", token_norm, "'", next_token))

  } else {

    df_case <- df_case %>%
      mutate(context = NA_character_)
  }

  list(
    n_total = nrow(df_case),
    top_tokens = df_case %>% count(token_norm, sort = TRUE),
    top_contexts = df_case %>% count(context, sort = TRUE),
    sample = df_case %>%
      select(
        cantica, canto, terzina, verso, verse_raw,
        prev_token, token_norm, next_token, context
      ) %>%
      slice_head(n = 40)
  )
}

show_context_examples <- function(df, target_case, target_context, n = 20) {
  df %>%
    group_by(line_id) %>%
    mutate(
      prev_token = lag(token_norm),
      next_token = lead(token_norm)
    ) %>%
    ungroup() %>%
    filter(case == target_case) %>%
    mutate(
      context = paste0(token_norm, "'")
    ) %>%
    filter(context == target_context) %>%
    select(cantica, canto, terzina, verso, verse_raw, prev_token, token_norm, next_token) %>%
    slice_head(n = n)
}


df_tok <- readRDS("data/Divina_Commedia_tokenized.RdS")

res_general <- audit_class_general(df_tok, "general_elision")

res_general$n_total
res_general$top_tokens
res_general$top_contexts
res_general$sample

res_crasis <- audit_class_general(df_tok, "crasis_contraction")

res_crasis$n_total
res_crasis$top_tokens
res_crasis$top_contexts
res_crasis$sample

res_non_clitic_elision <- audit_class_general(df_tok, "non_clitic_elision")

res_non_clitic_elision$n_total
res_non_clitic_elision$top_tokens
res_non_clitic_elision$top_contexts
res_non_clitic_elision$sample

res_clitic <- audit_class_general(df_tok, "clitic_elision")

res_clitic$n_total
res_clitic$top_tokens
res_clitic$top_contexts
res_clitic$sample

res_apocope <- audit_class_general(df_tok, "apocope")

res_apocope$n_total
res_apocope$top_tokens
res_apocope$top_contexts
res_apocope$sample

res_apheresis <- audit_class_general(df_tok, "apheresis")

res_apheresis$n_total
res_apheresis$top_tokens
res_apheresis$top_contexts
res_apheresis$sample

show_context_examples(df_tok, "apocope", "com'")
show_context_examples(df_tok, "apocope", "ond'")
show_context_examples(df_tok, "apocope", "c'")
