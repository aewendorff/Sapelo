#####################################
### 07 Presentation figures        ###
#####################################
# The paper figures split by site, with bigger text for slides.
# Needs the objects made by 5_figures.R (run 5 first, in the same R session).

dir.create("figures/presentation", recursive = TRUE, showWarnings = FALSE)

# bigger text for slides
theme_slides <- theme_report +
  theme(text          = element_text(size = 18),
        strip.text    = element_text(face = "bold", size = 17),
        plot.title    = element_text(face = "bold", size = 20),
        panel.grid.minor = element_blank())

# p-value label only, in the top-right corner of each panel
fig1_stats$p_label <- p_text(fig1_stats$p)

insect_measures <- c("Insects per walk", "Insect taxa per walk")
floral_measures <- c("Bare sand (%)", "Flowering cover (%)")

for (s in site_levels) {

  # ---- insects vs distance (2 graphs, one above the other) ---------------------------------------------
  slide_insects <- ggplot(filter(fig1_pts, site == s, measure %in% insect_measures),
                          aes(dist_to_sea_m, value)) +
    geom_ribbon(data = filter(fig1_lines, site == s, measure %in% insect_measures),
                aes(ymin = lower, ymax = upper), fill = site_cols[[s]], alpha = 0.15) +
    geom_line(data = filter(fig1_lines, site == s, measure %in% insect_measures),
              aes(linetype = significant), color = site_cols[[s]], linewidth = 1.3) +
    geom_point(color = site_cols[[s]], size = 3, alpha = 0.85) +
    geom_text(data = filter(fig1_stats, site == s, measure %in% insect_measures),
              aes(x = Inf, y = Inf, label = p_label), hjust = 1.1, vjust = 1.5,
              size = 5.5, color = "grey20") +
    facet_wrap(~ measure, scales = "free_y", ncol = 1) +      # ncol = 1: stacked
    scale_linetype_manual(values = c(yes = "solid", no = "dashed"), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.2))) +
    labs(title = s, x = "Distance to sea (m)", y = NULL) +
    theme_slides
  ggsave(paste0("figures/presentation/insects_distance_", s, ".png"), slide_insects,
         width = 6, height = 8, dpi = 300)

  # ---- bare sand and flowering cover vs distance (2 graphs, one above the other) ------------------------
  slide_floral <- ggplot(filter(fig1_pts, site == s, measure %in% floral_measures),
                         aes(dist_to_sea_m, value)) +
    geom_ribbon(data = filter(fig1_lines, site == s, measure %in% floral_measures),
                aes(ymin = lower, ymax = upper), fill = site_cols[[s]], alpha = 0.15) +
    geom_line(data = filter(fig1_lines, site == s, measure %in% floral_measures),
              aes(linetype = significant), color = site_cols[[s]], linewidth = 1.3) +
    geom_point(color = site_cols[[s]], size = 3, alpha = 0.85) +
    geom_text(data = filter(fig1_stats, site == s, measure %in% floral_measures),
              aes(x = Inf, y = Inf, label = p_label), hjust = 1.1, vjust = 1.5,
              size = 5.5, color = "grey20") +
    facet_wrap(~ measure, ncol = 1) +                         # ncol = 1: stacked
    scale_linetype_manual(values = c(yes = "solid", no = "dashed"), guide = "none") +
    scale_y_continuous(limits = c(0, 115), breaks = seq(0, 100, 25)) +
    labs(title = s, x = "Distance to sea (m)", y = NULL) +
    theme_slides
  ggsave(paste0("figures/presentation/sand_flowers_distance_", s, ".png"), slide_floral,
         width = 6, height = 8, dpi = 300)

  # ---- insect make-up along the gradient (1 panel) ---------------------------------
  slide_comp <- ggplot(filter(fig2_data, site == s), aes(band_mid, percent, fill = category)) +
    geom_col(width = bin_width * 0.85, position = position_stack(reverse = TRUE),
             color = "white", linewidth = 0.4) +
    geom_text(data = filter(fig2_stats, site == s), aes(x = Inf, y = 106, label = label),
              inherit.aes = FALSE, hjust = 1.05, size = 5.5, color = "grey20") +
    scale_fill_manual(values = category_cols, name = NULL, drop = FALSE) +
    scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 111), expand = c(0, 0)) +
    labs(title = s, x = "Distance to sea (m)", y = "Insects (%)") +
    theme_slides +
    theme(panel.grid.major.x = element_blank(), legend.position = "right")
  ggsave(paste0("figures/presentation/composition_", s, ".png"), slide_comp,
         width = 11, height = 5.5, dpi = 300)
}
