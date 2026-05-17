# ------------------------------------------------------------------------------
# Classification latent-space and Purgatorio trajectory figures
# ------------------------------------------------------------------------------

source("R/setup.R")

cantica_levels <- c("Inferno", "Purgatorio", "Paradiso")

cantica_palette <- c(
  "Inferno" = "#d73027",
  "Purgatorio" = "#fdae01",
  "Paradiso" = "#56B4E9"
)

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1) sPLS-DA latent-space projection
# ------------------------------------------------------------------------------

spls_projection <- read.csv("results/spls_projection_ternary_free.csv") %>%
  mutate(
    cantica = factor(cantica, levels = cantica_levels)
  )

stopifnot(all(c("comp1", "comp2", "cantica") %in% names(spls_projection)))

p_spls_projection <- ggplot(
  spls_projection,
  aes(comp1, comp2, color = cantica)
) +
  geom_point(size = 1.7, alpha = 0.85) +
  stat_ellipse(level = 0.95, linewidth = 0.8) +
  scale_color_manual(values = cantica_palette) +
  scale_x_continuous(expand = expansion(mult = c(0.03, 0.03))) +
  scale_y_continuous(expand = expansion(mult = c(0.03, 0.03))) +
  labs(
    x = "Component 1",
    y = "Component 2"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.4),
    axis.ticks = element_line(colour = "black", linewidth = 0.3),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 11),
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    plot.margin = margin(3, 3, 3, 3)
  )

ggsave(
  filename = "figures/Fig_6.png",
  plot = p_spls_projection,
  width = 4.6,
  height = 3.6,
  dpi = 300,
  bg = "white"
)

# ------------------------------------------------------------------------------
# 2) sPLS-DA Purgatorio distance trajectory
# ------------------------------------------------------------------------------

spls_purgatorio_delta <- read.csv("results/spls_purgatorio_delta_ternary_free.csv")

p_spls_delta <- ggplot(
  spls_purgatorio_delta,
  aes(x = canto_id, y = delta)
) +
  geom_point(size = 1.8, color = "#fdae01") +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE, colour = "black") +
  labs(
    x = "Canto",
    y = "Distance difference"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.4),
    axis.ticks = element_line(colour = "black", linewidth = 0.3),
    axis.text = element_text(size = 9),
    axis.title = element_text(size = 10),
    legend.position = "none"
  )

ggsave(
  filename = "figures/Fig_7a.png",
  plot = p_spls_delta,
  width = 3.3,
  height = 2.6,
  dpi = 300,
  bg = "white"
)

spls_delta_lm <- broom::tidy(
  lm(delta ~ canto_id, data = spls_purgatorio_delta),
  conf.int = TRUE
)

write.csv(
  spls_delta_lm,
  "outputs/tables/spls_purgatorio_delta_linear_model.csv",
  row.names = FALSE
)

spearman_spls_delta <- suppressWarnings(
  cor.test(
    spls_purgatorio_delta$canto_id,
    spls_purgatorio_delta$delta,
    method = "spearman",
    exact = FALSE
  )
)

spls_delta_spearman <- tibble(
  variable_x = "canto_id",
  variable_y = "delta",
  rho = unname(spearman_spls_delta$estimate),
  p_value = spearman_spls_delta$p.value
)

write.csv(
  spls_delta_spearman,
  "outputs/tables/spls_purgatorio_delta_spearman.csv",
  row.names = FALSE
)

# ------------------------------------------------------------------------------
# 3) EN-MNLR Purgatorio probability trajectory
# ------------------------------------------------------------------------------

glmnet_purgatorio_prob <- read.csv("results/glmnet_purgatorio_prob_ternary_free.csv")

p_glmnet_prob <- ggplot(
  glmnet_purgatorio_prob,
  aes(x = canto_id, y = delta_prob)
) +
  geom_point(size = 1.8, color = "#fdae01") +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE, colour = "black") +
  labs(
    x = "Canto",
    y = "Probability difference"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.4),
    axis.ticks = element_line(colour = "black", linewidth = 0.3),
    axis.text = element_text(size = 9),
    axis.title = element_text(size = 10),
    legend.position = "none"
  )

ggsave(
  filename = "figures/Fig_7b.png",
  plot = p_glmnet_prob,
  width = 3.3,
  height = 2.6,
  dpi = 300,
  bg = "white"
)

glmnet_prob_lm <- broom::tidy(
  lm(delta_prob ~ canto_id, data = glmnet_purgatorio_prob),
  conf.int = TRUE
)

write.csv(
  glmnet_prob_lm,
  "outputs/tables/glmnet_purgatorio_prob_linear_model.csv",
  row.names = FALSE
)

spearman_glmnet_prob <- suppressWarnings(
  cor.test(
    glmnet_purgatorio_prob$canto_id,
    glmnet_purgatorio_prob$delta_prob,
    method = "spearman",
    exact = FALSE
  )
)

glmnet_prob_spearman <- tibble(
  variable_x = "canto_id",
  variable_y = "delta_prob",
  rho = unname(spearman_glmnet_prob$estimate),
  p_value = spearman_glmnet_prob$p.value
)

write.csv(
  glmnet_prob_spearman,
  "outputs/tables/glmnet_purgatorio_prob_spearman.csv",
  row.names = FALSE
)