source("R/setup.R")

TOP_N <- 30

glmnet_top <- readRDS("results/Divina_Commedia_glmnet_topterms.RdS")
spls_top   <- readRDS("results/Divina_Commedia_splsda_topterms.RdS")

cantica_levels <- c("Inferno", "Purgatorio", "Paradiso")

glmnet_tbl <- glmnet_top %>%
  filter(term != "(Intercept)", term != "s") %>%
  group_by(class) %>%
  arrange(desc(coef), term, .by_group = TRUE) %>%
  slice_head(n = TOP_N) %>%
  mutate(rank_glmnet = row_number()) %>%
  ungroup() %>%
  transmute(
    term,
    cantica = class,
    source = "EN-MNLR",
    rank_glmnet
  )

spls_top2 <- spls_top %>%
  mutate(
    component = case_when(
      component %in% c("1", "Component 1") ~ "Component 1",
      component %in% c("2", "Component 2") ~ "Component 2",
      TRUE ~ as.character(component)
    )
  )

spls_tbl <- bind_rows(
  spls_top2 %>%
    filter(component == "Component 1", loading > 0) %>%
    mutate(abs_loading = abs(loading)) %>%
    arrange(desc(abs_loading), term) %>%
    slice_head(n = TOP_N) %>%
    transmute(term, cantica = "Inferno", source = "sPLS-DA", rank_spls = row_number()),
  
  spls_top2 %>%
    filter(component == "Component 2", loading < 0) %>%
    mutate(abs_loading = abs(loading)) %>%
    arrange(desc(abs_loading), term) %>%
    slice_head(n = TOP_N) %>%
    transmute(term, cantica = "Purgatorio", source = "sPLS-DA", rank_spls = row_number()),
  
  spls_top2 %>%
    filter(component == "Component 1", loading < 0) %>%
    mutate(abs_loading = abs(loading)) %>%
    arrange(desc(abs_loading), term) %>%
    slice_head(n = TOP_N) %>%
    transmute(term, cantica = "Paradiso", source = "sPLS-DA", rank_spls = row_number())
)

top_terms_full <- bind_rows(
  glmnet_tbl %>% mutate(rank_spls = NA_integer_),
  spls_tbl %>% mutate(rank_glmnet = NA_integer_)
) %>%
  distinct(term, cantica, source, rank_glmnet, rank_spls) %>%
  mutate(
    cantica = factor(cantica, levels = cantica_levels)
  ) %>%
  group_by(cantica, term) %>%
  summarise(
    source = paste(sort(unique(source)), collapse = " + "),
    rank_glmnet = {
      x <- rank_glmnet[!is.na(rank_glmnet)]
      if (length(x) == 0) 999 else min(x)
    },
    rank_spls = {
      x <- rank_spls[!is.na(rank_spls)]
      if (length(x) == 0) 999 else min(x)
    },
    .groups = "drop"
  ) %>%
  mutate(
    rank_glmnet = as.integer(rank_glmnet),
    rank_spls = as.integer(rank_spls),
    cantica = factor(cantica, levels = cantica_levels)
  ) %>%
  arrange(cantica, rank_glmnet, rank_spls, term)

table5_long <- top_terms_full %>%
  filter(rank_glmnet <= TOP_N | rank_spls <= TOP_N) %>%
  mutate(
    marker = case_when(
      rank_glmnet <= TOP_N & rank_spls <= TOP_N ~ "$^{\\dagger}$",
      rank_glmnet > TOP_N & rank_spls <= TOP_N ~ "$^{\\ddagger}$",
      TRUE ~ ""
    ),
    term_print = case_when(
      term == "virgilio" ~ "Virgilio",
      term == "cristo" ~ "Cristo",
      term == "bëatrice" ~ "Bëatrice",
      term == "beatrice" ~ "Beatrice",
      term == "pietro" ~ "Pietro",
      TRUE ~ term
    ),
    term_print = paste0(term_print, marker)
  ) %>%
  arrange(cantica, rank_glmnet, rank_spls, term)

table5_wide <- table5_long %>%
  filter(rank_glmnet <= TOP_N) %>%
  mutate(
    cantica = factor(cantica, levels = cantica_levels),
    term_print = case_when(
      term == "virgilio" ~ "Virgilio",
      term == "cristo" ~ "Cristo",
      term == "bëatrice" ~ "Bëatrice",
      term == "beatrice" ~ "Beatrice",
      term == "pietro" ~ "Pietro",
      TRUE ~ term
    ),
    term_print = if_else(
      source == "EN-MNLR + sPLS-DA",
      paste0(term_print, "$^{*}$"),
      term_print
    )
  ) %>%
  arrange(cantica, rank_glmnet) %>%
  group_by(cantica) %>%
  mutate(row_id = row_number()) %>%
  ungroup() %>%
  select(row_id, cantica, term_print) %>%
  pivot_wider(
    names_from = cantica,
    values_from = term_print,
    names_expand = TRUE
  ) %>%
  select(row_id, all_of(cantica_levels)) %>%
  arrange(row_id)

dir.create("outputs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

saveRDS(top_terms_full, "outputs/data/top_terms_full_long.Rds")

write.csv(
  top_terms_full,
  "outputs/tables/top_terms_full_long.csv",
  row.names = FALSE
)

write.csv(
  table5_wide,
  "outputs/tables/table5_lexical_anchors.csv",
  row.names = FALSE
)