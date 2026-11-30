##########################################
### 01 Pollinator data: build and save ###
##########################################

# Packages ---------------------------------------------------------------------
library(readxl)
library(tidyverse)


# ===============================================================================
# SET-UP
# ===============================================================================

# Section length for the distance analyses, quadrats are every 5 m
section_length <- 5

# Names on figures: "common" or "scientific"
name_type <- "common"

# Leave gulf fritillaries out of everything? TRUE = leave out, FALSE = keep
drop_gulf_fritillary <- FALSE

# Flowering plants counted as "in bloom" (all had insect visits during the walks).
# Bramble, southern dewberry, rose family and greenbriar are flowering species but
# had no visits, so they are treated as not blooming in October. Edit if needed.
in_bloom <- c("camphorweed", "goldentop", "narrowleaf silkgrass", "opuntia")


# Colors and figure theme ------------------------------------------------------
site_levels  <- c("north", "intermediate", "south")
group_levels <- c("butterfly", "moth", "bee", "wasp", "fly", "other")

site_cols  <- c("north" = "#014c7aff", "intermediate" = "#43b8c2ff", "south" = "#ffad49ff")
group_cols <- c("butterfly" = "#EDA100", "moth" = "#E34948", "bee" = "#6250D6",
                "wasp" = "#E87BA4", "fly" = "#008300", "other" = "#9B9B9B")

theme_report <- theme_bw(base_size = 12) +
  theme(strip.background = element_blank(),
        strip.text       = element_text(face = "bold", size = 11),
        legend.position  = "bottom",
        legend.title     = element_blank())


# Scientific names for the plants ------------------------------------------------
# Check goldentop and opuntia: change "Euthamia sp." / "Opuntia sp." if you know the species.
plant_key <- tribble(
  ~plant,                 ~plant_sci,
  "camphorweed",          "Heterotheca subaxillaris",
  "goldentop",            "Euthamia sp.",
  "narrowleaf silkgrass", "Pityopsis graminifolia",
  "beach croton",         "Croton punctatus",
  "purple passionflower", "Passiflora incarnata",
  "opuntia",              "Opuntia sp.",
  "sea oat",              "Uniola paniculata",
  "wax myrtle",           "Morella cerifera",
  "unidentified grass",   "Poaceae (unidentified)",
  "unknown plant",        "Unidentified plant")


# Transect information --------------------------------------------------------------
# Transect length = the last floral quadrat mark
transect_length <- tribble(
  ~transect,        ~length_m,
  "north 1",        65,
  "north 2",        75,
  "intermediate 1", 60,
  "intermediate 2", 60,
  "south 1",        77,
  "south 2",        55)

# Walks: day, wind, temperature, dune height, distance to strand
walks <- read_excel("pollinator_subtransects.xlsx", sheet = "subtransects") %>%
  distinct(date, day, region, transect, dune_height, dist_to_strand_m, stn_wind_ms, stn_temp_C)

strand <- walks %>% distinct(transect, dist_to_strand_m, dune_height)


# Insect records ---------------------------------------------------------------
poll <- read_excel("pollinator_data_clean.xlsx", sheet = "pollinator_clean") %>%
  mutate(group = ifelse(group %in% group_levels, group, "other"),   # bugs, dragonfly -> other
         group = factor(group, levels = group_levels),
         site  = factor(site, levels = site_levels)) %>%
  left_join(plant_key, by = "plant") %>%                            # adds plant_sci
  # insect scientific name: species known -> "Dione vanillae"; genus only -> "Xylocopa sp.";
  # higher group only -> "Anthophila (unidentified)"
  mutate(sci_name = case_when(!is.na(species) ~ scientific_name,
                              !is.na(genus)   ~ paste(scientific_name, "sp."),
                              TRUE            ~ paste(scientific_name, "(unidentified)")))

if (drop_gulf_fritillary) {
  poll <- poll %>% filter(common_name != "gulf fritillary")
}

# the names figures will use
poll <- poll %>%
  mutate(plant_label = if (name_type == "scientific") plant_sci else plant,
         taxon_label = if (name_type == "scientific") sci_name else common_name,
         plant_label = recode(plant_label, "unknown plant" = "unidentified plant"))
use_italics <- name_type == "scientific"     # TRUE/FALSE, used by the figure scripts

# only insects seen on a flower
flower_visits <- poll %>%
  filter(visit == "flower", !is.na(plant))


# Floral quadrats --------------------------------------------------------------
micro_long <- read_excel("floral_long_corrected.xlsx", sheet = "micro_long")

# in-bloom cover and number of in-bloom species in each quadrat
bloom <- micro_long %>%
  filter(species %in% in_bloom) %>%
  group_by(transect, mark, side) %>%
  summarise(bloom_cover = sum(cover, na.rm = TRUE),
            bloom_rich  = n_distinct(species), .groups = "drop")

quadrats <- read_excel("floral_long_corrected.xlsx", sheet = "micro_quadrats") %>%
  left_join(bloom, by = c("transect", "mark", "side")) %>%
  left_join(strand, by = "transect") %>%
  mutate(bloom_cover = replace_na(bloom_cover, 0),     # quadrats with nothing in bloom = 0
         bloom_rich  = replace_na(bloom_rich, 0),
         dist_to_sea_m = dist_to_strand_m + mark,
         dist10 = dist_to_sea_m / 10,
         site   = factor(site, levels = site_levels))


# Transect sections ---------------------------------------------------------------
# start, end and middle
grid <- transect_length %>%
  mutate(last_start = floor((length_m - 1) / section_length) * section_length) %>%
  reframe(seg_start = seq(0, last_start, by = section_length),
          .by = c(transect, length_m, last_start)) %>%
  mutate(seg_end   = pmin(seg_start + section_length, length_m),
         seg_mid_m = (seg_start + seg_end) / 2,
         segment   = paste0(seg_start, "-", seg_end))

# Floral cover in each section (mean of quadrats)
floral_sections <- quadrats %>%
  left_join(grid %>% distinct(transect, last_start), by = "transect") %>%
  mutate(seg_start = pmin(floor(mark / section_length) * section_length, last_start)) %>%
  group_by(transect, seg_start) %>%
  summarise(flower_cover_pct = mean(bloom_cover),
            bare_sand_pct    = mean(bare_sand),
            plant_cover_pct  = mean(veg_cover),
            n_quadrats       = n(),
            .groups = "drop")

# Put each flower-visiting insect into its section
located <- flower_visits %>%
  filter(!is.na(location_m)) %>%
  left_join(grid %>% distinct(transect, last_start), by = "transect") %>%
  mutate(seg_start = pmin(floor(location_m / section_length) * section_length, last_start))
# e.g. with 5 m sections, 37 m -> 35; the end mark goes in the last section

# insects and taxa in each section on each walk
insect_sections <- located %>%
  group_by(date, transect, seg_start) %>%
  summarise(visits              = sum(quantity),
            richness            = n_distinct(sci_name),
            visits_est_location = sum(quantity[location_estimated]),
            .groups = "drop")


# Sections on each walk --------------------------------------------------------
sub <- walks %>%
  inner_join(grid, by = "transect", relationship = "many-to-many") %>%   # every section on every walk
  left_join(floral_sections, by = c("transect", "seg_start")) %>%
  left_join(insect_sections, by = c("date", "transect", "seg_start")) %>%
  mutate(visits              = replace_na(visits, 0),        # sections with no insects = 0
         richness            = replace_na(richness, 0),
         visits_est_location = replace_na(visits_est_location, 0),
         dist_to_sea_m = dist_to_strand_m + seg_mid_m,        # distance to sea at the section middle
         site     = factor(region, levels = site_levels),
         day      = factor(day),
         dist10   = dist_to_sea_m / 10,      # distance to sea, 10 m units
         flower10 = flower_cover_pct / 10,   # in-bloom flower cover, 10% units
         sand10   = bare_sand_pct / 10,      # bare sand, 10% units
         wind     = stn_wind_ms)             # NERR station wind during the walk (m/s)


# Sections with the 4 walks combined ----------------------------------------------
sections <- sub %>%
  group_by(site, transect, segment, seg_start, dist_to_sea_m, flower_cover_pct, bare_sand_pct) %>%
  summarise(insects       = sum(visits),     # insects on flowers, 4 walks combined
            insects_walk  = mean(visits),    # insects on flowers per walk
            taxa_walk     = mean(richness),  # insect taxa per walk
            .groups = "drop") %>%
  mutate(zone = cut(dist_to_sea_m, breaks = c(0, 40, 70, Inf),
                    labels = c("front (<40 m)", "middle (40-70 m)", "back (>70 m)")))


# Community tables for composition by section ---------------------------------------
# Only sections with 5 or more insects
taxa_counts <- located %>%
  count(transect, seg_start, common_name, wt = quantity) %>%
  pivot_wider(names_from = common_name, values_from = n, values_fill = 0)

comp_taxa  <- sections %>%
  filter(insects >= 5) %>%
  inner_join(taxa_counts, by = c("transect", "seg_start"))
comm_taxa  <- comp_taxa %>% select(all_of(unique(located$common_name)))
env_taxa   <- comp_taxa %>% select(site:zone)                           

group_counts <- located %>%
  count(transect, seg_start, group, wt = quantity) %>%
  pivot_wider(names_from = group, values_from = n, values_fill = 0)

comp_groups <- sections %>%
  filter(insects >= 5) %>%
  inner_join(group_counts, by = c("transect", "seg_start"))
comm_groups <- comp_groups %>% select(any_of(group_levels))
env_groups  <- comp_groups %>% select(site:zone)


# Whole walks ------------------------------------------------------------------
# For questions about sites only, every insect seen on each walk
walk_counts <- poll %>%
  group_by(date, transect) %>%
  summarise(insects = sum(quantity), taxa = n_distinct(sci_name), .groups = "drop")

walk_totals <- walks %>%
  left_join(walk_counts, by = c("date", "transect")) %>%
  mutate(insects = replace_na(insects, 0),
         taxa    = replace_na(taxa, 0),
         site    = factor(region, levels = site_levels),
         day     = factor(day))

# Community tables per walk
walk_taxa_counts <- poll %>%
  count(date, transect, sci_name, wt = quantity) %>%
  pivot_wider(names_from = sci_name, values_from = n, values_fill = 0)

walk_comp  <- walk_totals %>% inner_join(walk_taxa_counts, by = c("date", "transect"))
comm_walk  <- walk_comp %>% select(all_of(unique(poll$sci_name)))
env_walk   <- walk_comp %>% select(date, transect, site, day, insects, taxa)

walk_group_counts <- poll %>%
  count(date, transect, group, wt = quantity) %>%
  pivot_wider(names_from = group, values_from = n, values_fill = 0)

walk_comp_groups  <- walk_totals %>% inner_join(walk_group_counts, by = c("date", "transect"))
comm_walk_groups  <- walk_comp_groups %>% select(any_of(group_levels))
env_walk_groups   <- walk_comp_groups %>% select(date, transect, site, day, insects, taxa)


# Sweep-net taxa (presence only) -----------------------------------------------
sweeps <- read_excel("pollinator_data_clean.xlsx", sheet = "sweeps_clean") %>%
  filter(common_name != "none collected") %>%                     
  mutate(group = ifelse(group %in% group_levels, group, "other"),   # bugs, grasshopper -> other
         group = factor(group, levels = group_levels),
         site  = factor(site, levels = site_levels),
         sci_name = case_when(!is.na(species) ~ scientific_name,
                              !is.na(genus)   ~ paste(scientific_name, "sp."),
                              TRUE            ~ paste(scientific_name, "(unidentified)")))

# Taxa lists: walks + sweeps
walk_taxa  <- poll   %>% distinct(site, transect, sci_name, common_name, group) %>% mutate(method = "walks")
sweep_taxa <- sweeps %>% distinct(site, transect, sci_name, common_name, group) %>% mutate(method = "sweeps")
all_taxa   <- bind_rows(walk_taxa, sweep_taxa)

# one row per taxon per site
site_taxa <- all_taxa %>%
  group_by(site, sci_name, common_name, group) %>%
  summarise(source = ifelse(any(method == "walks"), "walks", "sweeps only"), .groups = "drop")

# number of taxa on each transect (walks + sweeps) for the site richness test
transect_taxa <- all_taxa %>%
  group_by(site, transect) %>%
  summarise(taxa = n_distinct(sci_name), .groups = "drop")


# Save --------------------------------------------------------------------------
save(poll, flower_visits, sub, sections, located, quadrats, micro_long, plant_key, walks,
     comm_taxa, env_taxa, comm_groups, env_groups,
     walk_totals, comm_walk, env_walk, comm_walk_groups, env_walk_groups,
     sweeps, all_taxa, site_taxa, transect_taxa,
     section_length, name_type, use_italics, drop_gulf_fritillary, in_bloom,
     site_levels, group_levels, site_cols, group_cols, theme_report,
     file = "pollinator_objects.RData")