##############################
### 05 Final Paper Figures ###
##############################
# The main figures for the paper:
#   Figure 1. Bare sand, flowering cover, insects and insect taxa vs distance to sea
#   Figure 2. Insect community make-up along the sea-to-inland gradient (stacked % bars)
#   Figure 3. Who visits which flowers: one web per site
#   Figure 4. Interaction matrix per site (in-bloom plants, number of insects in each cell)
#   Figure 5. Bare sand and in-bloom flowering cover by site (mean +/- SE, Tukey letters)
# Needs pollinator_objects.RData (made by 1_data_cleanup.R)

# Packages ---------------------------------------------------------------------
library(tidyverse)
library(glmmTMB)
library(emmeans)
library(vegan)
library(ggrepel)
# multcomp is not loaded: it would hide dplyr's select(). multcompView is used as multcompView:: below.

load("pollinator_objects.RData")
dir.create("figures/paper", recursive = TRUE, showWarnings = FALSE)

# p-value as text: "p < 0.001" or "p = 0.034"
# (used in the labels on Figures 1 and 2)
p_text <- function(p) ifelse(p < 0.001, "p < 0.001", paste("p =", sprintf("%.3f", p)))


# ===============================================================================
# Figure 1. Bare sand, flowering cover, insects and taxa vs distance to sea
# ===============================================================================

# 1a. Models: one slope per site (the same models as in 2_models.R) -----------------
# Bare sand and flowering cover: one row per floral quadrat
m_sand_x   <- glmmTMB(bare_sand / 100 ~ dist10 * site + (1 | transect),
                      family = ordbeta, data = quadrats)
m_flower_x <- glmmTMB(bloom_cover / 100 ~ dist10 * site + (1 | transect),
                      family = ordbeta, data = quadrats)
# Insects and taxa: one row per 5 m section on one walk
m_abund_x  <- glmmTMB(visits ~ dist10 * site + day + (1 | transect) + (1 | transect:segment),
                      family = nbinom2, data = sub)
m_rich_x   <- glmmTMB(richness ~ dist10 * site + day + (1 | transect) + (1 | transect:segment),
                      family = nbinom2, data = sub)

# 1b. Slope at each site and its p-value --------------------------------------------
# emtrends gives the distance slope at each site; test() adds the p-value (is it different from 0?)
sand_slope   <- as.data.frame(test(emtrends(m_sand_x,   ~ site, var = "dist10")))
flower_slope <- as.data.frame(test(emtrends(m_flower_x, ~ site, var = "dist10")))
abund_slope  <- as.data.frame(test(emtrends(m_abund_x,  ~ site, var = "dist10")))
rich_slope   <- as.data.frame(test(emtrends(m_rich_x,   ~ site, var = "dist10")))

# 1c. One table of labels for every panel (the label is the p-value) -------------------
# change = exp(slope) = how many times the value changes for every 10 m farther from the sea
#   (insects and taxa: x1.5 = 1.5 times as many per 10 m; cover: the odds change that much).
#   Not drawn on the figure, but handy for the text.
fig1_stats <- bind_rows(
  data.frame(measure = "Bare sand (%)",        site = sand_slope$site,   change = exp(sand_slope$dist10.trend),   p = sand_slope$p.value,   unit = "odds "),
  data.frame(measure = "Flowering cover (%)",  site = flower_slope$site, change = exp(flower_slope$dist10.trend), p = flower_slope$p.value, unit = "odds "),
  data.frame(measure = "Insects per walk",     site = abund_slope$site,  change = exp(abund_slope$dist10.trend),  p = abund_slope$p.value,  unit = ""),
  data.frame(measure = "Insect taxa per walk", site = rich_slope$site,   change = exp(rich_slope$dist10.trend),   p = rich_slope$p.value,   unit = "")) %>%
  mutate(label = p_text(p))
fig1_stats                                       # look at the numbers

# 1d. Points: the two transects at each site averaged at each distance -------------
# (the transects at a site line up on 5 m steps, so no binning is needed)
floral_pts <- quadrats %>%
  group_by(site, dist_to_sea_m) %>%
  summarise(`Bare sand (%)`       = mean(bare_sand),
            `Flowering cover (%)` = mean(bloom_cover), .groups = "drop") %>%
  pivot_longer(-c(site, dist_to_sea_m), names_to = "measure")

insect_pts <- sub %>%
  group_by(site, dist_to_sea_m) %>%
  summarise(`Insects per walk`     = mean(visits),
            `Insect taxa per walk` = mean(richness), .groups = "drop") %>%
  pivot_longer(-c(site, dist_to_sea_m), names_to = "measure")

fig1_pts <- bind_rows(floral_pts, insect_pts)

# 1e. Lines: model predictions (averaged over walk days), with 95% confidence bands --
dist_grid <- list(dist10 = seq(1, 11, by = 0.1))     # 10 m to 110 m

sand_line   <- as.data.frame(emmeans(m_sand_x,   ~ dist10 | site, at = dist_grid, type = "response")) %>%
  mutate(measure = "Bare sand (%)",        value = 100 * response, lower = 100 * asymp.LCL, upper = 100 * asymp.UCL)
flower_line <- as.data.frame(emmeans(m_flower_x, ~ dist10 | site, at = dist_grid, type = "response")) %>%
  mutate(measure = "Flowering cover (%)",  value = 100 * response, lower = 100 * asymp.LCL, upper = 100 * asymp.UCL)
abund_line  <- as.data.frame(emmeans(m_abund_x,  ~ dist10 | site, at = dist_grid, type = "response")) %>%
  mutate(measure = "Insects per walk",     value = response, lower = asymp.LCL, upper = asymp.UCL)
rich_line   <- as.data.frame(emmeans(m_rich_x,   ~ dist10 | site, at = dist_grid, type = "response")) %>%
  mutate(measure = "Insect taxa per walk", value = response, lower = asymp.LCL, upper = asymp.UCL)

# keep each line inside the distances sampled at that site;
# solid line = slope significant (p < 0.05), dashed = not significant
pts_range <- fig1_pts %>%
  group_by(site, measure) %>%
  summarise(lo = min(dist_to_sea_m), hi = max(dist_to_sea_m), .groups = "drop")

fig1_lines <- bind_rows(sand_line, flower_line, abund_line, rich_line) %>%
  mutate(dist_to_sea_m = dist10 * 10) %>%
  left_join(pts_range, by = c("site", "measure")) %>%
  filter(dist_to_sea_m >= lo, dist_to_sea_m <= hi) %>%
  left_join(fig1_stats %>% select(site, measure, p), by = c("site", "measure")) %>%
  mutate(significant = ifelse(p < 0.05, "yes", "no"))

# 1f. Same panel order everywhere ---------------------------------------------------
measure_levels <- c("Bare sand (%)", "Flowering cover (%)", "Insects per walk", "Insect taxa per walk")
fig1_pts$measure   <- factor(fig1_pts$measure,   levels = measure_levels)
fig1_lines$measure <- factor(fig1_lines$measure, levels = measure_levels)
fig1_stats$measure <- factor(fig1_stats$measure, levels = measure_levels)
fig1_pts$site      <- factor(fig1_pts$site,      levels = site_levels)
fig1_lines$site    <- factor(fig1_lines$site,    levels = site_levels)
fig1_stats$site    <- factor(fig1_stats$site,    levels = site_levels)

# 1g. Draw it -----------------------------------------------------------------------
fig1 <- ggplot(fig1_pts, aes(dist_to_sea_m, value, color = site, fill = site)) +
  geom_ribbon(data = fig1_lines, aes(ymin = lower, ymax = upper), alpha = 0.15, color = NA) +
  geom_line(data = fig1_lines, aes(linetype = significant), linewidth = 1) +
  geom_point(size = 2, alpha = 0.8) +
  geom_text(data = fig1_stats, aes(x = Inf, y = Inf, label = label),
            hjust = 1.05, vjust = 1.2, size = 3.1, color = "grey20", lineheight = 0.95) +
  facet_grid(measure ~ site, scales = "free", switch = "y") +    # free = own x range per site, own y range per row
  scale_color_manual(values = site_cols, guide = "none") +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_linetype_manual(values = c(yes = "solid", no = "dashed"), guide = "none") +
  # extra room at the top for the labels; no axis ticks above 100 (%)
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.35)),
                     breaks = function(lims) pretty(lims)[pretty(lims) <= 100]) +
  scale_x_continuous(expand = expansion(mult = 0.04)) +          # little space past the data
  labs(x = "Distance to sea (m)", y = NULL) +
  theme_report +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90),
        panel.grid.minor = element_blank())

fig1
ggsave("figures/paper/fig1_gradient_by_site.png", fig1, width = 10, height = 10, dpi = 300)

# ===============================================================================
# Figure 2. Insect community make-up along the sea-to-inland gradient (stacked % bars)
# ===============================================================================

bin_width   <- 10                                 # metres per bar
min_insects <- 5                                  # bands with fewer insects are not drawn

# 2a. Each insect gets its distance to sea, its 10 m band and a bar category -----------
insect_bands <- located %>%
  left_join(sections %>% select(site, transect, seg_start, dist_to_sea_m),
            by = c("site", "transect", "seg_start")) %>%
  mutate(band_mid = floor(dist_to_sea_m / bin_width) * bin_width + bin_width / 2,   # 34 m -> bar at 35
         category = case_when(sci_name == "Dione vanillae" ~ "gulf fritillary",
                              group == "butterfly"          ~ "other butterflies",
                              TRUE                          ~ as.character(group)))

# the six insect groups, with butterflies drawn in two shades
category_levels <- c("gulf fritillary", "other butterflies", "moth", "bee", "wasp", "fly", "other")
category_cols   <- c("gulf fritillary"   = adjustcolor(group_cols[["butterfly"]], alpha.f = 0.3),
                     "other butterflies" = group_cols[["butterfly"]],
                     group_cols[c("moth", "bee", "wasp", "fly", "other")])

# 2b. % of insects in each category in each band (all walks, both transects) ---------
fig2_data <- insect_bands %>%
  count(site, band_mid, category, wt = quantity, name = "insects") %>%
  group_by(site, band_mid) %>%
  mutate(total   = sum(insects),
         percent = 100 * insects / total) %>%
  ungroup() %>%
  filter(total >= min_insects) %>%
  mutate(site     = factor(site, levels = site_levels),
         category = factor(category, levels = category_levels))

# 2c. PERMANOVA on the mix of insect groups -------------------------------------------
# insect groups in each 5 m section (4 walks together); sections with 5+ insects
comm_sections <- insect_bands %>%
  count(site, transect, seg_start, dist_to_sea_m, group, wt = quantity) %>%
  pivot_wider(names_from = group, values_from = n, values_fill = 0) %>%
  filter(rowSums(across(any_of(names(group_cols)))) >= 5)

# counts -> proportions, so the test is about the mix (what the bars show), not how many
comm_prop <- decostand(select(comm_sections, any_of(names(group_cols))), "total")

# all sites: do sites differ, does the mix change inland, and does that change differ by site?
set.seed(1)
perm_fig2 <- adonis2(sqrt(comm_prop) ~ site * dist_to_sea_m, data = comm_sections,
                     permutations = 999, by = "terms")
perm_fig2                                         # report these in the text / figure legend

# within each site: does the mix change with distance? (labels on the panels)
fig2_stats <- data.frame()
for (s in site_levels) {
  keep <- comm_sections$site == s
  set.seed(1)
  perm_s <- adonis2(sqrt(comm_prop[keep, ]) ~ dist_to_sea_m, data = comm_sections[keep, ],
                    permutations = 999)
  fig2_stats <- rbind(fig2_stats, data.frame(site = s, r2 = perm_s$R2[1], p = perm_s$`Pr(>F)`[1]))
}
fig2_stats <- fig2_stats %>%
  mutate(label = paste0("R\u00b2 = ", sprintf("%.2f", r2), ", ", p_text(p)),
         site  = factor(site, levels = site_levels))
fig2_stats

# 2d. Draw it ---------------------------------------------------------------------------
fig2 <- ggplot(fig2_data, aes(band_mid, percent, fill = category)) +
  geom_col(width = bin_width * 0.85, position = position_stack(reverse = TRUE),
           color = "white", linewidth = 0.3) +          # thin white line between groups
  geom_text(data = fig2_stats, aes(x = Inf, y = 106, label = label), inherit.aes = FALSE,
            hjust = 1.05, size = 3.1, color = "grey20") +
  facet_wrap(~ site, scales = "free_x") +
  scale_fill_manual(values = category_cols, name = NULL) +
  scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 111), expand = c(0, 0)) +
  scale_x_continuous(breaks = seq(0, 120, 20)) +
  labs(x = "Distance to sea (m)", y = "Insects (%)") +
  theme_report +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank()) +
  guides(fill = guide_legend(nrow = 1))

fig2
ggsave("figures/paper/fig2_composition_by_distance.png", fig2, width = 10, height = 4.3, dpi = 300)

# ===============================================================================
# Figure 3. Who visits which flowers: one web per site (in-bloom plants only)
# ===============================================================================
# Plants with fewer than 20 insects (all sites) are grouped as "other plants".
# The 12 most common insects keep their own name; the rest are grouped by insect group.
bloom_visits <- flower_visits %>% filter(plant %in% in_bloom)

main_plants <- bloom_visits %>% count(plant_label, wt = quantity) %>% filter(n >= 20) %>% pull(plant_label)
top_taxa    <- bloom_visits %>% count(taxon_label, wt = quantity, sort = TRUE) %>%
  slice_head(n = 12) %>% pull(taxon_label)
other_label <- c(butterfly = "other butterflies", moth = "other moths", bee = "other bees",
                 wasp = "other wasps", fly = "flies", other = "other insects")

web_all <- bloom_visits %>%
  mutate(plant_n = ifelse(plant_label %in% main_plants, plant_label, "other plants"),
         taxon_n = ifelse(taxon_label %in% top_taxa, taxon_label, other_label[as.character(group)]))

for (s in site_levels) {
  
  # 3a. insects per plant-pollinator pair at this site
  web <- web_all %>% filter(site == s) %>% count(plant_n, taxon_n, group, wt = quantity)
  gap <- 0.015 * sum(web$n)                       # space between boxes
  
  # 3b. stack the boxes: flowers on the left, pollinators on the right
  left <- web %>% group_by(plant_n) %>% summarise(n = sum(n)) %>% arrange(n) %>%
    mutate(y1 = cumsum(n + gap) - gap, y0 = y1 - n)
  right <- web %>% group_by(taxon_n, group) %>% summarise(n = sum(n), .groups = "drop") %>%
    arrange(desc(group), n) %>%
    mutate(y1 = cumsum(n + gap) - gap, y0 = y1 - n)
  
  # 3c. centre the shorter column against the taller one
  shift <- (max(left$y1) - max(right$y1)) / 2
  if (shift > 0) right <- right %>% mutate(y0 = y0 + shift, y1 = y1 + shift)
  if (shift < 0) left  <- left  %>% mutate(y0 = y0 - shift, y1 = y1 - shift)
  
  # 3d. where each band starts on its flower and ends on its pollinator
  links <- web %>%
    left_join(left  %>% select(plant_n, l0 = y0), by = "plant_n") %>%
    left_join(right %>% select(taxon_n, r0 = y0), by = "taxon_n") %>%
    mutate(r_rank = match(taxon_n, right$taxon_n), l_rank = match(plant_n, left$plant_n)) %>%
    arrange(plant_n, r_rank) %>% group_by(plant_n) %>%
    mutate(ly1 = l0 + cumsum(n), ly0 = ly1 - n) %>% ungroup() %>%
    arrange(taxon_n, l_rank) %>% group_by(taxon_n) %>%
    mutate(ry1 = r0 + cumsum(n), ry0 = ry1 - n) %>% ungroup() %>%
    mutate(id = row_number())
  
  # 3e. smooth S-shaped band for each link: 60 points along the top edge,
  #     then back along the bottom edge
  curve <- links %>%
    crossing(t = seq(0, 1, length.out = 60)) %>%
    mutate(s = t * t * (3 - 2 * t), x = 0.06 + 0.88 * t,
           top = ly1 + (ry1 - ly1) * s, bottom = ly0 + (ry0 - ly0) * s)
  bands <- bind_rows(curve %>% mutate(y = top,    order = t),
                     curve %>% mutate(y = bottom, order = 2 - t)) %>%
    arrange(id, order)
  
  # 3f. draw it (show.legend = TRUE keeps all six groups in the key, even ones not at this site)
  fig_web <- ggplot() +
    geom_polygon(data = bands, aes(x, y, group = id, fill = group), alpha = 0.55) +
    geom_rect(data = left, aes(xmin = 0, xmax = 0.06, ymin = y0, ymax = y1), fill = "grey35") +
    geom_rect(data = right, aes(xmin = 0.94, xmax = 1, ymin = y0, ymax = y1, fill = group),
              show.legend = TRUE) +
    geom_text(data = left, aes(x = -0.02, y = (y0 + y1) / 2, label = paste0(plant_n, " (", n, ")")),
              hjust = 1, size = 3.6, fontface = ifelse(use_italics, "italic", "plain")) +
    geom_text_repel(data = right, aes(x = 1, y = (y0 + y1) / 2, label = paste0(taxon_n, " (", n, ")")),
                    hjust = 0, size = 3.1, direction = "y", xlim = c(1.04, NA),
                    box.padding = 0.08, min.segment.length = 0.2, segment.color = "grey70",
                    segment.size = 0.3, max.overlaps = Inf, seed = 3,
                    fontface = ifelse(use_italics, "italic", "plain")) +
    annotate("text", x = c(0.03, 0.97), y = max(left$y1, right$y1) + 2 * gap,
             label = c("Flowers", "Pollinators"), fontface = "bold", size = 4.2) +
    scale_fill_manual(values = group_cols, limits = names(group_cols)) +
    scale_x_continuous(limits = c(-0.55, 1.55)) +
    guides(fill = guide_legend(nrow = 1)) +
    theme_void(base_size = 12) +
    theme(legend.position = "bottom", legend.title = element_blank(),
          plot.margin = margin(10, 10, 10, 10))
  
  print(fig_web)
  ggsave(paste0("figures/paper/fig3_web_", s, ".png"), fig_web,
         width = 10, height = 7.5, dpi = 300, bg = "white")
}


# ===============================================================================
# Figure 4. Interaction matrix per site (in-bloom plants only)
# ===============================================================================
# Rows = plants, columns = every pollinator taxon (not grouped),
# number in a cell = insects of that taxon seen on that plant (4 walks, 2 transects).
# Columns are in insect-group order (as in the webs), most insects first within a group.

for (s in site_levels) {
  
  # 4a. insects per plant-taxon pair at this site
  mat <- bloom_visits %>%
    filter(site == s) %>%
    count(plant_label, taxon_label, group, wt = quantity)
  
  # 4b. order of rows and columns
  plant_order <- mat %>% count(plant_label, wt = n, sort = TRUE)
  taxon_order <- mat %>% group_by(taxon_label, group) %>%
    summarise(total = sum(n), .groups = "drop") %>%
    arrange(group, desc(total))
  
  # 4c. every plant x taxon pair (pale grey for pairs never seen)
  all_pairs <- expand_grid(plant_label = plant_order$plant_label, taxon_label = taxon_order$taxon_label)
  
  mat         <- mat %>% mutate(plant_label = factor(plant_label, levels = rev(plant_order$plant_label)),
                                taxon_label = factor(taxon_label, levels = taxon_order$taxon_label),
                                text_col    = ifelse(n >= 10, "white", "black"))
  all_pairs   <- all_pairs %>% mutate(plant_label = factor(plant_label, levels = rev(plant_order$plant_label)),
                                      taxon_label = factor(taxon_label, levels = taxon_order$taxon_label))
  taxon_order <- taxon_order %>% mutate(taxon_label = factor(taxon_label, levels = taxon_label))
  
  # 4d. draw it
  fig_mat <- ggplot(mat, aes(taxon_label, plant_label)) +
    geom_tile(data = all_pairs, fill = "grey95", color = "white", linewidth = 0.6) +
    geom_tile(aes(fill = n), color = "white", linewidth = 0.6) +
    geom_text(aes(label = n, color = text_col), size = 3) +
    scale_color_identity() +                        # use the colors in text_col as they are
    scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                         limits = c(1, 250), breaks = c(1, 10, 100), name = "Insects") +
    # colored strip under each column = insect group (same colors as the webs)
    geom_tile(data = taxon_order, aes(taxon_label, 0.25), height = 0.3, inherit.aes = FALSE,
              fill = group_cols[as.character(taxon_order$group)]) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1, size = 9,
                                     face = ifelse(use_italics, "italic", "plain")),
          axis.text.y = element_text(size = 10, face = ifelse(use_italics, "italic", "plain")),
          panel.grid = element_blank(),
          legend.position = "right",
          plot.margin = margin(5, 5, 5, 40))         # room for long names on the left
  
  print(fig_mat)
  ggsave(paste0("figures/paper/fig4_matrix_", s, ".png"), fig_mat,
         width = 3 + 0.3 * nrow(taxon_order), height = 3.2 + 0.4 * nrow(plant_order),
         dpi = 300, bg = "white", limitsize = FALSE)
}


# ===============================================================================
# Figure 5. Bare sand and in-bloom flowering cover by site (mean +/- SE per quadrat)
# ===============================================================================

# 5a. Do the sites differ? (the same site models as Part E of 2_models.R)
m_sand_site   <- glmmTMB(bare_sand / 100 ~ site + (1 | transect),
                         family = ordbeta, data = quadrats)
m_flower_site <- glmmTMB(bloom_cover / 100 ~ site + (1 | transect),
                         family = ordbeta, data = quadrats)

# 5b. Letters from the Tukey comparisons: sites that share a letter are not different
# Tukey-adjusted p-values for each pair of sites
sand_pairs   <- as.data.frame(pairs(emmeans(m_sand_site,   ~ site)))
flower_pairs <- as.data.frame(pairs(emmeans(m_flower_site, ~ site)))

# multcompLetters wants the p-values named like "north-intermediate" (no spaces)
sand_p   <- setNames(sand_pairs$p.value,   gsub(" - ", "-", sand_pairs$contrast))
flower_p <- setNames(flower_pairs$p.value, gsub(" - ", "-", flower_pairs$contrast))

# turn the p-values into letters (p < 0.05 = different letters)
sand_letters   <- multcompView::multcompLetters(sand_p)$Letters
flower_letters <- multcompView::multcompLetters(flower_p)$Letters

fig5_letters <- bind_rows(
  data.frame(measure = "Bare sand (%)",                site = names(sand_letters),   letter = sand_letters),
  data.frame(measure = "In-bloom flowering cover (%)", site = names(flower_letters), letter = flower_letters))
fig5_letters                                      # look at the letters

# 5c. Mean and standard error of the quadrats at each site
fig5_data <- quadrats %>%
  select(site, `Bare sand (%)` = bare_sand, `In-bloom flowering cover (%)` = bloom_cover) %>%
  pivot_longer(-site, names_to = "measure") %>%
  group_by(site, measure) %>%
  summarise(mean = mean(value),
            se   = sd(value) / sqrt(n()), .groups = "drop") %>%
  mutate(site = as.character(site)) %>%            # match the site names in fig5_letters
  left_join(fig5_letters, by = c("site", "measure")) %>%
  mutate(site = factor(site, levels = site_levels))

# 5d. Draw it (same style as the bar graph in plant_plots.R)
fig5 <- ggplot(fig5_data, aes(site, mean, fill = site)) +
  geom_col(width = 0.65) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.18, linewidth = 0.6) +
  geom_text(aes(y = mean + se, label = letter), vjust = -0.7, size = 4) +   # letter above each error bar
  facet_wrap(~ measure, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Site", y = "Mean per quadrat (%)") +
  theme_report

fig5
ggsave("figures/paper/fig5_sand_flowers_by_site.png", fig5, width = 7, height = 3.6, dpi = 300)