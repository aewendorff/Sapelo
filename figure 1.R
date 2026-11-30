# Figure 1. Flowers, insects and insect taxa along the distance-to-sea ---------
# One point per transect section (insects averaged over the 4 walks)
fig1_data <- sections %>%
  select(site, dist_to_sea_m, flower_cover_pct, insects_walk, taxa_walk) %>%
  pivot_longer(c(flower_cover_pct, insects_walk, taxa_walk), names_to = "measure") %>%
  mutate(measure = recode(measure,
                          flower_cover_pct = "Flowering plant cover (%)",
                          insects_walk     = "Insects on flowers per walk",
                          taxa_walk        = "Insect taxa per walk"),
         measure = factor(measure, levels = c("Flowering plant cover (%)",
                                              "Insects on flowers per walk",
                                              "Insect taxa per walk")))

fig1 <- ggplot(fig1_data, aes(dist_to_sea_m, value, color = site)) +
  geom_point(alpha = 0.6, size = 2) +
  # straight lines for cover; count-model curves for insects (can't go below 0)
  geom_smooth(data = filter(fig1_data, measure == "Flowering plant cover (%)"),
              method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.1) +
  geom_smooth(data = filter(fig1_data, measure != "Flowering plant cover (%)"),
              method = "glm", method.args = list(family = quasipoisson),
              formula = y ~ x, se = FALSE, linewidth = 1.1) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_color_manual(values = site_cols) +
  labs(x = "Distance to sea (m)", y = NULL) +
  theme_report

fig1
ggsave("figures/fig1_flowers_insects_vs_distance.png", fig1, width = 12, height = 4.5, dpi = 300)

