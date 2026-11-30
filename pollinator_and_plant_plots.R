##################################
###Polliantor Summary and Plots###
##################################


# Packages ---------------------------------------------------------------------
library(readxl)
library(tidyverse)
library(ggplot2)
library(forcats)
library(ggridges)
library(ggrepel)
library(RColorBrewer)
    # brewer.pal(n = 8, name = "Dark2")


# Load and Clean Data ---------------------------------------------------------------
poll  <- read_excel("pollinator_data_clean.xlsx", sheet = "pollinator_clean")
walks <- read_excel("pollinator_data_clean.xlsx", sheet = "survey_effort")
sub   <- read_excel("pollinator_subtransects.xlsx", sheet = "subtransects")

site_levels <- c("north", "intermediate", "south")
site_cols <- c("north" = "#014c7aff", "intermediate" = "#43b8c2ff", "south" = "#ffad49ff")
group_cols  <- c(butterfly = "#E7298A", moth = "#7570B3", bee = "#E6AB02",
                 wasp = "#D95F02", fly = "#1B9E77", other = "#666666")

theme_report <- theme_classic(base_size = 12) +
  theme(strip.background = element_blank(),
        strip.text       = element_text(face = "bold", size = 11),
        legend.position  = "bottom",
        legend.title     = element_blank(),
        plot.title       = element_text(face = "bold"),
        plot.caption     = element_text(color = "grey40", hjust = 0))

# True bugs, dragonfly and the unidentified lepidopteran go in other
poll <- poll %>%
  mutate(site  = factor(site, levels = site_levels),
         group = ifelse(group %in% names(group_cols), group, "other"),
         group = factor(group, levels = names(group_cols)))

# Filter for only insects seen on a flower
flower_visits <- poll %>% filter(visit == "flower", !is.na(plant))




# Abundance --------------------------------------------------------------------
# Total insects of each taxon across all 24 walks (records weighted by quantity)
abund <- poll %>%
  filter(!grepl("unidentified", common_name)) %>% # get rid of unidentified
  group_by(common_name, group) %>%
  summarise(insects = sum(quantity), .groups = "drop") %>%
  mutate(common_name = fct_reorder(common_name, insects))

fig_abund <- ggplot(abund, aes(insects, common_name, fill = group)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = insects), hjust = -0.25, size = 3.2) +
  scale_fill_manual(values = group_cols) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(x = "Number of insects (all walks)", y = NULL) +
  theme_report +
  theme(axis.line.y = element_blank(), axis.ticks.y = element_blank())

fig_abund
ggsave("figures/abundance_by_taxon.png", fig_abund, width = 8, height = 10, dpi = 300)




# Taxon richness by insect group -----------------------------------------------
rich <- poll %>%
  distinct(site, group, common_name) %>% # only takes the unique taxa
  count(site, group, name = "taxa") # number of taxa per group

rich_totals <- rich %>% group_by(site) %>% summarise(taxa = sum(taxa))

fig_rich <- ggplot(rich, aes(site, taxa, fill = group)) +
  geom_col(width = 0.65, color = "white", linewidth = 0.6,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(taxa >= 2, taxa, ""), group = group),
            position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.5,
            color = ifelse(rich$group %in% c("bee", "fly", "moth"), "white", "grey10")) +
  geom_text(data = rich_totals, aes(site, taxa, label = paste(taxa, "taxa")),
            inherit.aes = FALSE, vjust = -0.5, size = 3.7) +
  scale_fill_manual(values = group_cols) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(x = NULL, y = "Number of taxa") +
  theme_report

fig_rich
ggsave("figures/taxa_by_group.png", fig_rich, width = 7, height = 5.5, dpi = 300)




# Rarefaction curves ------------------------------------------------------
# How many taxa would we expect if only n insects had been counted at each site?
# Draw n insects at random (999 times) and count the taxa in each draw
# n_min = insects at the smallest site (north), every curve gets a point there
n_min <- min(tapply(poll$quantity, poll$site, sum))

set.seed(1) # sets the random draw to come out the same every time
rare <- data.frame()

for (s in site_levels) {
  site_rows <- poll %>% filter(site == s)
  insects   <- rep(site_rows$common_name, site_rows$quantity)   # one entry per insect
  steps     <- sort(unique(c(seq(1, length(insects), by = 5), n_min, length(insects))))
  
  for (n in steps) {
    draws <- replicate(999, length(unique(sample(insects, n))))
    rare  <- rbind(rare, data.frame(site = s, n = n, taxa = mean(draws),
                                    lower = unname(quantile(draws, 0.025)),
                                    upper = unname(quantile(draws, 0.975))))
  }
}
rare$site <- factor(rare$site, levels = site_levels)

at_min    <- rare %>% filter(n == n_min)
rare_ends <- rare %>% group_by(site) %>% filter(n == max(n))
at_min # expected taxa at n_min insects

fig_rare <- ggplot(rare, aes(n, taxa, color = site, fill = site)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = n_min, linetype = "dashed", color = "grey50") +
  geom_point(data = at_min, size = 2.8) +
  geom_text(data = rare_ends, aes(label = site), hjust = -0.15, size = 3.8) +
  scale_color_manual(values = site_cols, guide = "none") +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.2))) +
  labs(x = "Insects counted", y = "Taxa expected") +
  theme_report

fig_rare
ggsave("figures/rarefaction.png", fig_rare, width = 8, height = 5.2, dpi = 300)



# Pollinator activity by site --------------------------------------------------
walk_stats <- poll %>%
  group_by(date, site, transect) %>%
  summarise(insects = sum(quantity), taxa = n_distinct(common_name), .groups = "drop") %>%
  left_join(walks %>% select(date, transect, survey_minutes), by = c("date", "transect")) %>%
  mutate(per_min = insects / survey_minutes) # calculate insect per minute

activity <- walk_stats %>%
  pivot_longer(c(insects, per_min, taxa), names_to = "measure") %>%
  filter(!is.na(value)) %>%
  group_by(site, measure) %>%
  summarise(mean = mean(value), se = sd(value) / sqrt(n()), .groups = "drop") %>%
  mutate(measure = recode(measure, insects = "Insects per walk",
                          per_min = "Insects per minute", taxa = "Taxa per walk"),
         measure = factor(measure, levels = c("Insects per walk", "Insects per minute", "Taxa per walk")))

fig_activity <- ggplot(activity, aes(site, mean, fill = site)) +
  geom_col(width = 0.65) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.18, linewidth = 0.6) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(x = NULL, y = NULL) +
  theme_report +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

fig_activity
ggsave("figures/activity_by_site.png", fig_activity, width = 8.5, height = 4.5, dpi = 300)



# Where along the gradient each group was seen ----------------------------
# Distance to sea = transect's distance to strand + position on the transect
strand <- sub %>% 
  distinct(transect, dist_to_strand_m)

ridges <- poll %>%
  filter(!is.na(location_m), group != "other") %>%
  left_join(strand, by = "transect") %>%
  mutate(dist_to_sea_m = dist_to_strand_m + location_m) %>%
  uncount(quantity) # one row per insect

ridge_n  <- ridges %>% count(site, group)
ridges   <- ridges %>% left_join(ridge_n, by = c("site", "group"))
ridge_5  <- ridges %>% filter(n >= 5) # enough insects for a curve
ridge_lt <- ridges %>% filter(n < 5)  # too few so shown as dots

fig_ridges <- ggplot(ridge_5, aes(dist_to_sea_m, fct_rev(group), fill = group)) +
  geom_density_ridges(scale = 0.9, alpha = 0.85, color = "white", bandwidth = 6) +
  geom_point(data = ridge_lt, aes(color = group), size = 1.8, alpha = 0.8,
             position = position_nudge(y = 0.15)) +
  geom_text(data = ridge_n, aes(x = -Inf, y = fct_rev(group), label = paste0("n = ", n)),
            hjust = -0.1, vjust = -0.5, size = 3, color = "grey30", inherit.aes = FALSE) +
  facet_wrap(~ site) +
  scale_fill_manual(values = group_cols, guide = "none") +
  scale_color_manual(values = group_cols, guide = "none") +
  labs(x = "Distance to sea (m)", y = NULL) +
  theme_report +
  theme(axis.line.y = element_blank(), axis.ticks.y = element_blank())

fig_ridges
ggsave("figures/group_ridges.png", fig_ridges, width = 9.5, height = 5.5, dpi = 300)



# Who visits which flowers (one web for all sites and one per site)-------------
# Plants with fewer than 20 insects are grouped as "other plants"
# The 12 most common insects their name, the rest are grouped by insect group
main_plants <- flower_visits %>% count(plant, wt = quantity) %>% filter(n >= 20) %>% pull(plant)
top_taxa    <- flower_visits %>% count(common_name, wt = quantity, sort = TRUE) %>%
  slice_head(n = 12) %>% pull(common_name)
other_label <- c(butterfly = "other butterflies", moth = "other moths", bee = "other bees",
                 wasp = "other wasps", fly = "flies", other = "other insects")

web_all <- flower_visits %>%
  mutate(plant_n = ifelse(plant %in% main_plants, plant, "other plants"),
         taxon_n = ifelse(common_name %in% top_taxa, common_name, other_label[as.character(group)]))

title_cols <- c(site_cols, "all sites" = "black")

for (s in c("all sites", site_levels)) {
  
  # 6a. keep this site's insects (or all of them)
  if (s == "all sites") web_site <- web_all else web_site <- web_all %>% filter(site == s)
  
  # 6b. simple network numbers (at species level, before grouping)
  n_insects <- sum(web_site$quantity)
  n_plants  <- n_distinct(web_site$plant)
  n_taxa    <- n_distinct(web_site$common_name)
  n_links   <- n_distinct(paste(web_site$plant, web_site$common_name))
  
  # 6c. insects per plant-pollinator pair
  web <- web_site %>% count(plant_n, taxon_n, group, wt = quantity)
  gap <- 0.015 * sum(web$n)                       # space between boxes
  
  # 6d. stack the boxes: flowers on the left, pollinators on the right
  left <- web %>% group_by(plant_n) %>% summarise(n = sum(n)) %>% arrange(n) %>%
    mutate(y1 = cumsum(n + gap) - gap, y0 = y1 - n)
  right <- web %>% group_by(taxon_n, group) %>% summarise(n = sum(n), .groups = "drop") %>%
    arrange(desc(group), n) %>%
    mutate(y1 = cumsum(n + gap) - gap, y0 = y1 - n)
  
  # 6e. centre the shorter column against the taller one
  shift <- (max(left$y1) - max(right$y1)) / 2
  if (shift > 0) right <- right %>% mutate(y0 = y0 + shift, y1 = y1 + shift)
  if (shift < 0) left  <- left  %>% mutate(y0 = y0 - shift, y1 = y1 - shift)
  
  # 6f. where each band starts on its flower and ends on its pollinator
  links <- web %>%
    left_join(left  %>% select(plant_n, l0 = y0), by = "plant_n") %>%
    left_join(right %>% select(taxon_n, r0 = y0), by = "taxon_n") %>%
    mutate(r_rank = match(taxon_n, right$taxon_n), l_rank = match(plant_n, left$plant_n)) %>%
    arrange(plant_n, r_rank) %>% group_by(plant_n) %>%
    mutate(ly1 = l0 + cumsum(n), ly0 = ly1 - n) %>% ungroup() %>%
    arrange(taxon_n, l_rank) %>% group_by(taxon_n) %>%
    mutate(ry1 = r0 + cumsum(n), ry0 = ry1 - n) %>% ungroup() %>%
    mutate(id = row_number())
  
  # 6g. smooth S-shaped band for each link: 60 points along the top edge,
  #     then back along the bottom edge
  curve <- links %>%
    crossing(t = seq(0, 1, length.out = 60)) %>%
    mutate(s = t * t * (3 - 2 * t), x = 0.06 + 0.88 * t,
           top = ly1 + (ry1 - ly1) * s, bottom = ly0 + (ry0 - ly0) * s)
  bands <- bind_rows(curve %>% mutate(y = top,    order = t),
                     curve %>% mutate(y = bottom, order = 2 - t)) %>%
    arrange(id, order)
  
  # 6h. draw it
  fig_web <- ggplot() +
    geom_polygon(data = bands, aes(x, y, group = id, fill = group), alpha = 0.55) +
    geom_rect(data = left, aes(xmin = 0, xmax = 0.06, ymin = y0, ymax = y1), fill = "grey35") +
    geom_rect(data = right, aes(xmin = 0.94, xmax = 1, ymin = y0, ymax = y1, fill = group)) +
    geom_text(data = left, aes(x = -0.02, y = (y0 + y1) / 2, label = paste0(plant_n, " (", n, ")")),
              hjust = 1, size = 3.6) +
    geom_text_repel(data = right, aes(x = 1, y = (y0 + y1) / 2, label = paste0(taxon_n, " (", n, ")")),
                    hjust = 0, size = 3.1, direction = "y", xlim = c(1.04, NA),
                    box.padding = 0.08, min.segment.length = 0.2, segment.color = "grey70",
                    segment.size = 0.3, max.overlaps = Inf, seed = 3) +
    annotate("text", x = c(0.03, 0.97), y = max(left$y1, right$y1) + 2 * gap,
             label = c("Flowers", "Pollinators"), fontface = "bold", size = 4.2) +
    scale_fill_manual(values = group_cols, breaks = names(group_cols), drop = FALSE) +
    scale_x_continuous(limits = c(-0.55, 1.55)) +
    guides(fill = guide_legend(nrow = 1)) +
    theme_void(base_size = 12) +
    theme(legend.position = "bottom", legend.title = element_blank(),
          plot.title = element_text(face = "bold", color = title_cols[s]),
          plot.subtitle = element_text(color = "grey30"),
          plot.caption = element_text(color = "grey40", hjust = 0),
          plot.margin = margin(10, 10, 10, 10))
  
  print(fig_web)
  ggsave(paste0("figures/web_", gsub(" ", "_", s), ".png"), fig_web,
         width = 10, height = 7.5, dpi = 300, bg = "white")
}


# Interaction Matrix ------------------------------------------------------
# Rows = plants, columns = pollinator taxa, cell = number of insects (all sites and days).
# Sorted by number of partners, so the most generalist plants and insects sit top-left.
mat <- flower_visits %>%
  mutate(plant = recode(plant, "unknown plant" = "unidentified plant")) %>%
  count(plant, common_name, group, wt = quantity)

plant_order <- mat %>% group_by(plant) %>%
  summarise(partners = n(), insects = sum(n)) %>% arrange(desc(partners), desc(insects))
taxon_order <- mat %>% group_by(common_name, group) %>%
  summarise(partners = n(), insects = sum(n), .groups = "drop") %>% arrange(desc(partners), desc(insects))

# every plant x taxon pair (pale grey background for pairs never seen)
all_pairs <- expand_grid(plant = plant_order$plant, common_name = taxon_order$common_name)

mat         <- mat %>% mutate(plant = factor(plant, levels = rev(plant_order$plant)),
                              common_name = factor(common_name, levels = taxon_order$common_name))
all_pairs   <- all_pairs %>% mutate(plant = factor(plant, levels = rev(plant_order$plant)),
                                    common_name = factor(common_name, levels = taxon_order$common_name))
taxon_order <- taxon_order %>% mutate(common_name = factor(common_name, levels = common_name))

fig_matrix <- ggplot(mat, aes(common_name, plant)) +
  geom_tile(data = all_pairs, fill = "grey96", color = "white", linewidth = 0.6) +
  geom_tile(aes(fill = n), color = "white", linewidth = 0.6) +
  scale_fill_gradient(low = "#C6DBEF", high = "#08306B", trans = "log10",
                      breaks = c(1, 3, 10, 30, 100), name = "Insects") +
  # coloured strip under the columns = insect group
  geom_point(data = taxon_order, aes(common_name, 0.25, color = group),
             shape = 15, size = 4.2, inherit.aes = FALSE) +
  scale_color_manual(values = group_cols, breaks = names(group_cols), name = NULL)+
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1, size = 8.5),
        panel.grid = element_blank(),
        plot.title = element_text(face = "bold", size = 14),
        plot.caption = element_text(color = "grey40", hjust = 0),
        legend.position = "right")

fig_matrix
ggsave("figures/interaction_matrix.png", fig_matrix, width = 13, height = 6.5, dpi = 300, bg = "white")
