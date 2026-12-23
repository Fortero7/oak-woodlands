# Make preliminary figures from the clean restoration vegetation data

library(tidyverse)
library(here)

theme_set(
  theme_classic(base_size = 14) +
    theme(
      strip.background = element_blank(),
      strip.text = element_text(size = 14, face = "bold"),
      panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3)
    )
)

#### Shrub Cover ----

# Average shrub cover at each site, in quadrats sampled in both years
shrub_cover <- read_csv(here("data", "clean", "restoration", "vegetation_understory_cover.csv")) |>
  filter(n_distinct(year) == 2, .by = c(site, treatment, subplot, quadrat)) |>
  summarise(shrubs = mean(shrubs), .by = c(year, site, treatment, mastication)) |>
  summarise(shrubs = mean(shrubs), .by = c(year, site, mastication)) |>
  mutate(
    year = factor(year),
    mastication = if_else(mastication, "Masticated", "Not masticated") |>
      fct_relevel("Not masticated")
  )

# Average across sites
shrub_cover_mean <- shrub_cover |>
  summarise(shrubs = mean(shrubs), .by = c(year, mastication))

# Plot each site in gray and the average in blue
shrub_cover_plot <- ggplot(shrub_cover, aes(year, shrubs)) +
  geom_line(aes(group = site), color = "gray70", linewidth = 0.6) +
  geom_point(color = "gray70", size = 2) +
  geom_line(aes(group = 1), data = shrub_cover_mean, color = "#2f7fbf", linewidth = 1.3) +
  geom_point(data = shrub_cover_mean, color = "#2f7fbf", size = 4) +
  geom_text(
    aes(label = paste0(round(shrubs), "%")),
    data = shrub_cover_mean,
    nudge_x = c(`2025` = -0.22, `2026` = 0.22)[as.character(shrub_cover_mean$year)],
    fontface = "bold"
  ) +
  facet_wrap(vars(mastication)) +
  scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +
  labs(
    x = NULL,
    y = "Shrub cover (%)",
    caption = "Gray lines are the six sites and blue is their average."
  )

shrub_cover_plot

ggsave(
  here("preliminary", "figures", "shrub_cover.png"),
  shrub_cover_plot,
  width = 7, height = 4.5, dpi = 300
)