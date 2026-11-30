####################
###Plant Plotting###
####################

# Packages ----------------------------------------------------------------
library(forcats)
library(tidyverse)
library(RColorBrewer)
# brewer.pal(n = 11, name = "PiYG")
# brewer.pal(n = 8, name = "Dark2")

# Set up ------------------------------------------------------------------
# Load the cleaned floral objects (micro_long, macro_long, quads, chunks)
# saved at the end of the cleanup script. Re-run that script only if the raw data change.
load("floral_objects.RData")

# Make a folder for figures (does nothing if it already exists)
dir.create("figures", showWarnings = FALSE)

# Set the order these appear in within the figures, otherwise it would be alphabetical
site_levels <- c("north", "intermediate", "south")
transect_levels <- c("north 1", "north 2", "intermediate 1", "intermediate 2",
                     "south 1", "south 2")

grasses <- c("sea oat", "hairawn muhly", "prairie cordgrass", "saltgrass",
             "american beachgrass", "unknown grass")


# Set color palettes: flower = warm, grass = cool
site_cols <- c("north" = "#014c7aff", "intermediate" = "#43b8c2ff", "south" = "#ffad49ff")

species_cols <- c(
  "narrowleaf silkgrass"        = "#8E0152",
  "beach croton"                = "#C51B7D",
  "camphorweed"                 = "#DE77AE",
  "bramble"                     = "#F1B6DA",
  "other flowering plants"      = "#FDE0EF",
  "sea oat"                     = "#276419",
  "hairawn muhly"               = "#4D9221",
  "prairie cordgrass"           = "#7FBC41",
  "other non-flowering plants"  = "#B8E186",
  "dead"                        = "#A6761D",
  "bare sand"                   = "#E6D5A8")

group_cols <- c("bare sand"            = "#E6D5A8",
                "dead"                 = "#A6761D",
                "non-flowering plants" = "#7FBC41",
                "flowering plants"     = "#C51B7D")

# Dark enough colors to need white text
dark_fills <- c("narrowleaf silkgrass", "sea oat")



# Create Figure Theme ----------------------------------------------------------
# Save the figure style as an object
theme_report <- theme_bw(base_size = 12) +
  theme(strip.background = element_blank(),
        strip.text       = element_text(face = "bold", size = 11),
        legend.position  = "bottom",
        legend.title     = element_blank())

# Column names into readable titles for the figures
measure_names <- c(richness     = "Species richness",
                   flower_rich  = "Flowering species richness",
                   bare_sand    = "Bare sand (%)",
                   flower_cover = "Flowering plant cover (%)")

quads_long <- quads %>%
  select(site, transect, all_of(names(measure_names))) %>%
  pivot_longer(all_of(names(measure_names)), names_to = "measure") %>%
  mutate(measure = factor(measure_names[measure], levels = measure_names))


# Bar graph: mean +/- SE by site -----------------------------------------------
# Calculate SE and mean for each site
site_summary <- quads_long %>%
  group_by(site, measure) %>%
  summarise(mean = mean(value),
            se   = sd(value) / sqrt(n()), .groups = "drop")

bar_graph <- ggplot(site_summary, 
                    aes(site, mean, fill = site)) +
  geom_col(width = 0.65) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.18, linewidth = 0.6) +
  facet_wrap(~ measure, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  theme_report

bar_graph
ggsave("figures/bars_by_site.png", bar_graph, width = 7.5, height = 6.5, dpi = 300)



# Cover for Each Transect -------------------------------------------------
zone <- micro_long %>%
  mutate(group = case_when(type == "bare sand" ~ "bare sand",
                           type == "dead"      ~ "dead",
                           flowering %in% TRUE ~ "flowering plants",
                           TRUE                ~ "non-flowering plants")) %>%
  group_by(site, transect, mark, side, group) %>%
  summarise(cover = sum(cover), .groups = "drop") %>%
  complete(nesting(site, transect, mark, side), group, fill = list(cover = 0)) %>%
  group_by(transect, mark, group) %>%                  # average left + right sides
  summarise(cover = mean(cover), .groups = "drop") %>%
  mutate(group    = factor(group, levels = names(group_cols)),
         transect = factor(transect, levels = transect_levels))

cover_transect <- ggplot(zone, aes(mark, cover, fill = group)) +
  geom_area(color = "white", linewidth = 0.3) +
  facet_wrap(~ transect, ncol = 2) +
  scale_fill_manual(values = group_cols) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0), breaks = c(0, 50, 100)) +
  labs(x = "Distance along transect (m)", y = "Cover (%)")+
  theme_report +
  theme(panel.spacing = unit(1, "lines"))

cover_transect
ggsave("figures/transect_cover.png", cover_transect, width = 8, height = 7, dpi = 300)



# Species composition of transect -----------------------------------------
top_flowering <- c("narrowleaf silkgrass", "beach croton", "camphorweed")
top_grasses   <- c("sea oat", "hairawn muhly")
comp_levels   <- c(top_flowering, "other flowering plants",
                   top_grasses, "other non-flowering plants", "dead", "bare sand")

comp_long <- micro_long %>%
  mutate(cat = case_when(type == "bare sand" ~ "bare sand",
                         type == "dead" ~ "dead",
                         species %in% c(top_flowering, top_grasses) ~ species,
                         flowering %in% TRUE ~ "other flowering plants",
                         TRUE ~ "other non-flowering plants"))

comp_bar <- function(data, y) {
  ggplot(data, aes(mean_cover, {{ y }}, fill = cat)) +
    geom_col(width = 0.7, color = "white", linewidth = 0.6,
             position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = ifelse(mean_cover >= 7, paste0(round(mean_cover), "%"), ""),
                  color = cat %in% dark_fills, group = cat),   # group keeps labels on their bars
              position = position_stack(vjust = 0.5, reverse = TRUE), size = 3.3) +
    scale_fill_manual(values = species_cols, drop = FALSE) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey10"), guide = "none") +
    scale_x_continuous(expand = c(0, 0), labels = function(x) paste0(x, "%")) +
    guides(fill = guide_legend(nrow = 3, byrow = FALSE)) +
    labs(x = "Mean cover per quadrat", y = NULL) +
    theme_report +
    theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(),
          plot.margin = margin(5.5, 20, 5.5, 5.5))          # room for "100%"
}

# By site: mean % cover per quadrat
comp_site <- comp_long %>%
  group_by(site, cat) %>%
  summarise(total = sum(cover), .groups = "drop") %>%
  left_join(count(quads, site, name = "n_quads") %>% mutate(site = as.character(site)),
            by = "site") %>%
  mutate(mean_cover = total / n_quads,
         cat  = factor(cat, levels = comp_levels),
         site = factor(site, levels = rev(site_levels)))

spcomp_site <- comp_bar(comp_site, site)
spcomp_site

ggsave("figures/site_sp_composition.png", spcomp_site, width = 8.5, height = 4.3, dpi = 300)

# By transect (grouped by site)
comp_transect <- comp_long %>%
  group_by(site, transect, cat) %>%
  summarise(total = sum(cover), .groups = "drop") %>%
  left_join(count(quads, transect, name = "n_quads"), by = "transect") %>%
  mutate(mean_cover = total / n_quads,
         cat      = factor(cat, levels = comp_levels),
         transect = factor(transect, levels = rev(transect_levels)),
         site     = factor(site, levels = site_levels))

spcomp_transect <- comp_bar(comp_transect, transect) +
  facet_grid(site ~ ., scales = "free_y", space = "free_y") +
  theme(strip.text.y = element_blank(), panel.spacing = unit(0.9, "lines"))

spcomp_transect
ggsave("figures/transect_sp_composition.png", spcomp_transect, width = 8.5, height = 5.5, dpi = 300)



# Species Frequency per site ----------------------------------------------
n_quads <- quads %>% 
  count(site, name = "n_quads") %>% 
  mutate(site = as.character(site))

freq <- micro_long %>%
  filter(type == "live plant") %>%
  distinct(site, transect, mark, side, species, flowering) %>%
  count(site, species, flowering, name = "n_present") %>%
  left_join(n_quads, by = "site") %>%
  mutate(pct = 100 * n_present / n_quads) %>%
  select(site, species, flowering, pct) %>%
  complete(site, nesting(species, flowering), fill = list(pct = 0)) %>%
  mutate(group = case_when(flowering %in% TRUE ~ "Flowering plants",
                           species %in% grasses ~ "Grasses",
                           TRUE                 ~ "Other plants"),
         group   = factor(group, levels = c("Flowering plants", "Grasses", "Other plants")),
         site    = factor(site, levels = site_levels),
         species = fct_reorder(species, pct, .fun = sum),     # most common at top
         pct_fill = ifelse(pct == 0, NA, pct))

freq_plot <- ggplot(freq, aes(site, species, fill = pct_fill)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = ifelse(pct > 0, round(pct), ""), color = pct > 35), size = 3.2) +
  scale_fill_viridis_c(option = "mako", direction = -1, begin = 0.08, end = 0.9,
                       limits = c(0, 70), na.value = "grey96", name = "% of quadrats") +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey10"), guide = "none") +
  scale_x_discrete(position = "top") +
  facet_grid(group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  theme_report +
  theme(legend.position = "right", legend.title = element_text(size = 10),
        axis.line = element_blank(), axis.ticks = element_blank(),
        strip.placement = "outside", panel.spacing = unit(0.8, "lines"))

freq_plot
ggsave("figures/species_heatmap.png", freq_plot, width = 6.8, height = 8, dpi = 300)



# Macro Survey -----------------------------------------------------------------
macro_tiles <- macro_long %>%
  separate(chunk, into = c("from", "to"), sep = "-", convert = TRUE) %>%
  group_by(transect, side, from) %>%
  mutate(k = n(), i = row_number()) %>%               # split a section if 2 species
  ungroup() %>%
  mutate(row  = ifelse(side == "left", 1, 0),
         ymin = row + (i - 1) / k * 0.9,
         ymax = row + i / k * 0.9,
         transect = factor(transect, levels = transect_levels),
         species  = recode(species, "sand" = "bare sand"),
         species  = factor(species, levels = names(species_cols)))

# Plot dominant species in each 10 meter section
macro_plot <- ggplot(macro_tiles) +
  geom_rect(aes(xmin = from, xmax = to, ymin = ymin, ymax = ymax, fill = species),
            color = "white", linewidth = 0.6) +
  facet_wrap(~ transect, ncol = 1) +
  scale_fill_manual(values = species_cols) +
  scale_x_continuous(expand = c(0, 0), breaks = seq(0, 80, 10)) +
  scale_y_continuous(breaks = c(0.45, 1.45), labels = c("right", "left")) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Distance along transect (m)") +
  theme_report +
  theme(axis.line.y = element_blank(), axis.ticks.y = element_blank())

macro_plot
ggsave("figures/macro_transects_notfinal.png", macro_plot, width = 8, height = 7, dpi = 300)




#  Species Richness -------------------------------------------------------

# Total species per site (bar) and per transect (dots)
site_total <- micro_long %>%
  filter(type == "live plant") %>%
  group_by(site) %>%
  summarise(Species = n_distinct(species),
            `Flowering species` = n_distinct(species[flowering %in% TRUE])) %>%
  pivot_longer(-site, names_to = "measure", values_to = "total") %>%
  mutate(site = factor(site, levels = site_levels))

transect_total <- micro_long %>%
  filter(type == "live plant") %>%
  group_by(site, transect) %>%
  summarise(Species = n_distinct(species),
            `Flowering species` = n_distinct(species[flowering %in% TRUE]), .groups = "drop") %>%
  pivot_longer(-c(site, transect), names_to = "measure", values_to = "total") %>%
  mutate(site = factor(site, levels = site_levels))

total_rich <- ggplot(site_total, aes(site, total, fill = site)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = total), vjust = -0.5, size = 3.6) +
  facet_wrap(~ measure) +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = NULL, y = "Total number of species")+
  theme_report

total_rich
ggsave("figures/total_richness_by_site.png", total_rich, width = 7, height = 4.5, dpi = 300)
