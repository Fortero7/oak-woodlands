library(ggplot2)
library(dplyr)
library(here)

# Match this to the slide background
bg_col <- "#EAE4D0"

# Illustrative, hypothetical study counts (replace with coded studies later)
treatments <- c("Prescribed fire", "Herbicide", "Thinning", "Mastication",
                "Thinning + fire", "Herbicide + fire", "Mastication + fire",
                "Herbicide + mastication + fire")
families <- c("Fire", "Herbicide", "Mechanical", "Mechanical",
              "Combination", "Combination", "Combination", "Combination")
sites <- c("Dry ridgetop", "Dry-mesic\nslope", "Mesic slope", "Site not\nreported")

counts <- matrix(c(14, 9, 3, 11,
                   3, 2, 1, 4,
                   6, 8, 4, 7,
                   2, 1, 0, 2,
                   8, 6, 2, 5,
                   2, 1, 0, 1,
                   1, 0, 0, 1,
                   0, 0, 0, 0),
                 nrow = length(treatments), byrow = TRUE,
                 dimnames = list(treatments, sites))

# Long format, with each treatment's family attached
map_df <- as.data.frame(as.table(counts)) |>
  rename(treatment = Var1, site = Var2, n = Freq) |>
  mutate(family = families[match(treatment, treatments)],
         family = factor(family, levels = c("Fire", "Herbicide", "Mechanical", "Combination")))

filled <- filter(map_df, n > 0)
gaps <- filter(map_df, n == 0)

# Muted colors by treatment type; bubble size and the number show study count
family_cols <- c("Fire" = "#9E5530", "Herbicide" = "#46698C",
                 "Mechanical" = "#5A8A4F", "Combination" = "#86578A")

evidence_map <- ggplot() +
  geom_point(data = gaps, aes(x = site, y = treatment),
             shape = 21, size = 2.2, fill = NA, colour = "#9C9580", stroke = 0.4) +
  geom_point(data = filled, aes(x = site, y = treatment, size = n, colour = family)) +
  geom_text(data = filled, aes(x = site, y = treatment, label = n),
            size = 2.4, colour = "white", fontface = "bold") +
  scale_colour_manual(values = family_cols, name = NULL) +
  scale_size(range = c(4.5, 11), guide = "none") +
  scale_x_discrete(limits = sites, position = "top") +
  scale_y_discrete(limits = rev(treatments)) +
  labs(x = NULL, y = NULL,
       caption = "Illustrative example with hypothetical counts. Bubble size and number show studies. Open circles are gaps.") +
  guides(colour = guide_legend(override.aes = list(size = 3))) +
  theme_minimal(base_size = 8) +
  theme(
    panel.grid.major = element_line(colour = "#D6CFB8", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "#2E2E2E"),
    legend.position = "bottom",
    legend.text = element_text(colour = "#2E2E2E", size = 6.5),
    legend.key.width = unit(0.35, "cm"),
    legend.margin = margin(0, 0, 0, 0),
    plot.caption = element_text(colour = "#5C5C4C", face = "italic", hjust = 0, size = 6),
    plot.caption.position = "plot",
    plot.background = element_rect(fill = bg_col, colour = NA),
    panel.background = element_rect(fill = bg_col, colour = NA)
  )

# Save to Preliminary/Figures, sized for the slide image area
ggsave(here("Preliminary", "Figures", "evidence_map_example.png"), evidence_map,
       width = 4.4, height = 3.85, dpi = 300, bg = bg_col)