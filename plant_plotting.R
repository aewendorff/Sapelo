# Plotting ----------------------------------------------------------------
quads_plot <- quads %>%
  select(site, transect, richness, flower_rich, bare_sand, flower_cover) %>%
  pivot_longer(-c(site, transect), names_to = "measure") %>%
  mutate(measure = recode(measure,
                          richness = "Species richness (per quadrat)",
                          flower_rich = "Flowering species richness",
                          bare_sand = "Bare sand (%)",
                          flower_cover = "Flowering plant cover (%)"))

ggplot(quads_plot, aes(site, value)) +
  geom_boxplot(outlier.shape = NA, fill = "grey90") +
  geom_jitter(aes(shape = transect), width = 0.15, height = 0.1, alpha = 0.6) +
  facet_wrap(~ measure, scales = "free_y") +
  labs(x = NULL, y = NULL) +
  theme_bw()
