#####################################
### 03 Pollinator figures         ###
#####################################
# Figures for the sea-to-inland and north-to-south questions.

# Packages ---------------------------------------------------------------------
library(tidyverse)
library(vegan)

load("pollinator_objects.RData")
dir.create("figures", showWarnings = FALSE)


# Figure 1. Flowers, insects and insect taxa along the distance-to-sea gradient -----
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


# Figure 2. Functional groups by site and distance zone ---------------------------
fig2_data <- located %>%
  left_join(sections %>% select(transect, seg_start, zone), by = c("transect", "seg_start")) %>%
  count(site, zone, group, wt = quantity) %>%
  group_by(site, zone) %>%
  mutate(percent = 100 * n / sum(n),
         total   = sum(n))

fig2_totals <- fig2_data %>% distinct(site, zone, total)

fig2 <- ggplot(fig2_data, aes(zone, percent, fill = group)) +
  geom_col(width = 0.75, color = "white", linewidth = 0.3) +
  geom_text(data = fig2_totals, aes(zone, 103, label = paste0("n = ", total)),
            inherit.aes = FALSE, size = 3.2) +
  facet_wrap(~ site, scales = "free_x") +      # free_x drops zones a site doesn't have
  scale_fill_manual(values = group_cols) +
  scale_y_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Insects on flowers (%)") +
  theme_report +
  theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  guides(fill = guide_legend(nrow = 1))

fig2
ggsave("figures/fig2_groups_by_site_zone.png", fig2, width = 9, height = 5, dpi = 300)


# Figure 3. Community composition (NMDS ordination) ------------------------------
# Each point is a transect section. Points close together had similar insects.
set.seed(1)
nmds <- metaMDS(sqrt(comm_taxa), distance = "bray", k = 2, trymax = 100, trace = FALSE)
nmds$stress                                       # below 0.2 = a usable 2-D picture

nmds_points <- as.data.frame(scores(nmds, display = "sites"))
nmds_points$site          <- env_taxa$site
nmds_points$dist_to_sea_m <- env_taxa$dist_to_sea_m

# Arrows: which way distance, flowering cover and bare sand increase across the plot
env_fit <- envfit(nmds, env_taxa %>% select(dist_to_sea_m, flower_cover_pct, bare_sand_pct),
                  permutations = 999)
env_fit                                           # r2 and p-value for each arrow

arrows <- as.data.frame(scores(env_fit, display = "vectors")) * ordiArrowMul(env_fit)
arrows$label <- c("Distance to sea", "Flowering cover", "Bare sand")

fig3 <- ggplot(nmds_points, aes(NMDS1, NMDS2)) +
  geom_point(aes(color = site, size = dist_to_sea_m), alpha = 0.8) +
  geom_segment(data = arrows, aes(x = 0, y = 0, xend = NMDS1, yend = NMDS2),
               arrow = arrow(length = unit(0.2, "cm")), color = "grey30") +
  geom_text(data = arrows, aes(NMDS1 * 1.3, NMDS2 * 1.3, label = label),
            size = 3.5, color = "grey20") +
  scale_color_manual(values = site_cols) +
  scale_size_continuous(range = c(1.5, 5), name = "Distance to sea (m)") +
  scale_x_continuous(expand = expansion(mult = 0.2)) +   # room for arrow labels
  coord_equal() +
  labs(caption = paste0("NMDS on Bray-Curtis distances (square-root counts); stress = ",
                        round(nmds$stress, 2))) +
  theme_report +
  theme(legend.title = element_text(size = 10), legend.box = "vertical",
        plot.caption = element_text(color = "grey40", hjust = 0))

fig3
ggsave("figures/fig3_nmds_composition.png", fig3, width = 7, height = 7, dpi = 300)


# Figure 4. The environment at each site -----------------------------------------
# bare sand and flowering cover: one value per 10 m section
# wind: one value per walk (NERR station)
cover_data <- sections %>%
  select(site, bare_sand_pct, flower_cover_pct) %>%
  pivot_longer(-site, names_to = "measure") %>%
  mutate(measure = recode(measure, bare_sand_pct = "Bare sand (%)",
                          flower_cover_pct = "Flowering cover (%)"))

wind_data <- sub %>%
  distinct(site, date, transect, wind) %>%
  transmute(site, measure = "Wind during walk (m/s)", value = wind)

fig4_data <- bind_rows(cover_data, wind_data) %>%
  mutate(measure = factor(measure, levels = c("Bare sand (%)", "Flowering cover (%)",
                                              "Wind during walk (m/s)")))

fig4 <- ggplot(fig4_data, aes(site, value, fill = site)) +
  geom_boxplot(alpha = 0.5, outlier.shape = NA, width = 0.6) +
  geom_jitter(aes(color = site), width = 0.12, height = 0, size = 1.6, alpha = 0.8) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_color_manual(values = site_cols, guide = "none") +
  labs(x = NULL, y = NULL) +
  theme_report

fig4
ggsave("figures/fig4_environment_by_site.png", fig4, width = 9, height = 4.2, dpi = 300)


# Figure 5. Taxa per site, walks + sweeps -----------------------------------------
# Solid = seen on the transect walks; faded = found only in the sweep nets
fig5_data   <- site_taxa %>% count(site, group, source)
fig5_totals <- site_taxa %>% count(site)

fig5 <- ggplot(fig5_data, aes(site, n, fill = group, alpha = source)) +
  geom_col(width = 0.65, color = "white", linewidth = 0.3) +
  geom_text(data = fig5_totals, aes(site, n, label = paste(n, "taxa")),
            inherit.aes = FALSE, vjust = -0.5, size = 3.8) +
  scale_fill_manual(values = group_cols) +
  scale_alpha_manual(values = c("walks" = 1, "sweeps only" = 0.4)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = NULL, y = "Number of taxa") +
  theme_report +
  guides(fill = guide_legend(nrow = 1), alpha = guide_legend(nrow = 1)) +
  theme(legend.box = "vertical")

fig5
ggsave("figures/fig5_site_richness_walks_sweeps.png", fig5, width = 7, height = 5.5, dpi = 300)


# Figure 6. Rarefaction: taxa expected for the same number of insects -------------
# One row per site, one column per taxon (all insects seen on the walks)
site_comm <- poll %>%
  count(site, sci_name, wt = quantity) %>%
  pivot_wider(names_from = sci_name, values_from = n, values_fill = 0)
site_names <- as.character(site_comm$site)
site_comm  <- site_comm %>% select(-site)
rownames(site_comm) <- site_names

rare_curves <- rarecurve(site_comm, step = 5, tidy = TRUE) %>%   # table of the curves, no plot
  rename(site = Site, insects = Sample, taxa = Species) %>%
  mutate(site = factor(site, levels = site_levels))

n_min <- min(rowSums(site_comm))                                  # insects at the smallest site
rare  <- rarefy(site_comm, sample = n_min, se = TRUE)             # row 1 = taxa, row 2 = SE
rare_points <- data.frame(site    = factor(colnames(rare), levels = site_levels),
                          insects = n_min,
                          taxa    = rare[1, ],
                          lower   = rare[1, ] - 1.96 * rare[2, ],
                          upper   = rare[1, ] + 1.96 * rare[2, ])
rare_points

rare_ends <- rare_curves %>% group_by(site) %>% filter(insects == max(insects))

fig6 <- ggplot(rare_curves, aes(insects, taxa, color = site)) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = n_min, linetype = "dashed", color = "grey50") +
  geom_errorbar(data = rare_points, aes(ymin = lower, ymax = upper), width = 12, linewidth = 0.7) +
  geom_point(data = rare_points, size = 2.8) +
  geom_text(data = rare_ends, aes(label = site), hjust = -0.15, size = 3.8) +
  scale_color_manual(values = site_cols, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.2))) +
  labs(x = "Insects counted", y = "Taxa expected",
       caption = paste0("Dashed line = ", n_min, " insects (the smallest site). ",
                        "Points and bars = expected taxa with 95% range at that number.")) +
  theme_report +
  theme(plot.caption = element_text(color = "grey40", hjust = 0))

fig6
ggsave("figures/fig6_rarefaction.png", fig6, width = 8, height = 5.2, dpi = 300)


# Supplementary figure S1. Flowers and bare sand on each transect -------------------
figS1_data <- quadrats %>%
  group_by(site, transect) %>%
  summarise(`In-bloom flower cover (%)`    = mean(bloom_cover),
            `Bare sand (%)`                = mean(bare_sand),
            `In-bloom species per quadrat` = mean(bloom_rich),
            .groups = "drop") %>%
  pivot_longer(-c(site, transect), names_to = "measure") %>%
  mutate(measure  = factor(measure, levels = c("In-bloom flower cover (%)", "Bare sand (%)",
                                               "In-bloom species per quadrat")),
         transect = factor(transect, levels = c("north 1", "north 2", "intermediate 1",
                                                "intermediate 2", "south 1", "south 2")))

figS1 <- ggplot(figS1_data, aes(transect, value, fill = site)) +
  geom_col(width = 0.7) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_fill_manual(values = site_cols) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(x = NULL, y = "Mean per quadrat") +
  theme_report +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))

figS1
ggsave("figures/figS1_floral_by_transect.png", figS1, width = 11, height = 4.5, dpi = 300)