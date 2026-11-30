#####################################
### 05 Summary tables             ###
#####################################
# Descriptive tables (no models). Saved as .csv files in the "tables" folder.
# Needs pollinator_objects.RData (made by 01_pollinator_data.R)

# Packages ---------------------------------------------------------------------
library(tidyverse)

load("pollinator_objects.RData")
dir.create("tables", showWarnings = FALSE)


# ===============================================================================
# Table 1. Insects by group, for each site
# ===============================================================================
# taxa_walks       = taxa seen on the walks
# taxa_with_sweeps = taxa seen on the walks or caught in the sweeps
# unique_taxa      = taxa (walks or sweeps) found at this site and no other site
# insects          = number of insects seen on the walks (sweeps have no counts)

# how many sites each taxon was found at
taxon_sites <- all_taxa %>% distinct(site, sci_name) %>% count(sci_name, name = "n_sites")

site_walks <- poll %>%
  group_by(site, group) %>%
  summarise(taxa_walks = n_distinct(sci_name), insects = sum(quantity), .groups = "drop")

site_all <- all_taxa %>%
  distinct(site, group, sci_name) %>%
  left_join(taxon_sites, by = "sci_name") %>%
  group_by(site, group) %>%
  summarise(taxa_with_sweeps = n(), unique_taxa = sum(n_sites == 1), .groups = "drop")

table_site <- site_all %>%
  left_join(site_walks, by = c("site", "group")) %>%
  mutate(taxa_walks = replace_na(taxa_walks, 0),
         insects    = replace_na(insects, 0)) %>%
  select(site, group, taxa_walks, taxa_with_sweeps, unique_taxa, insects) %>%
  arrange(site, group)

# add a total row for each site
site_totals <- table_site %>%
  group_by(site) %>%
  summarise(group = "all insects", across(taxa_walks:insects, sum))

table_site <- bind_rows(table_site, site_totals) %>% arrange(site)
table_site
write.csv(table_site, "tables/table1_insects_by_site.csv", row.names = FALSE)


# ===============================================================================
# Table 2. Insects by group, for each transect, and the site average of its two transects
# ===============================================================================
# unique_taxa here = found on this transect and no other transect
taxon_transects <- all_taxa %>% distinct(transect, sci_name) %>% count(sci_name, name = "n_transects")

transect_walks <- poll %>%
  group_by(site, transect, group) %>%
  summarise(taxa_walks = n_distinct(sci_name), insects = sum(quantity), .groups = "drop")

transect_all <- all_taxa %>%
  distinct(site, transect, group, sci_name) %>%
  left_join(taxon_transects, by = "sci_name") %>%
  group_by(site, transect, group) %>%
  summarise(taxa_with_sweeps = n(), unique_taxa = sum(n_transects == 1), .groups = "drop")

table_transect <- transect_all %>%
  left_join(transect_walks, by = c("site", "transect", "group")) %>%
  mutate(taxa_walks = replace_na(taxa_walks, 0),
         insects    = replace_na(insects, 0)) %>%
  select(site, transect, group, taxa_walks, taxa_with_sweeps, unique_taxa, insects)

transect_totals <- table_transect %>%
  group_by(site, transect) %>%
  summarise(group = "all insects", across(taxa_walks:insects, sum), .groups = "drop")

table_transect <- bind_rows(table_transect, transect_totals) %>% arrange(site, transect, group)
table_transect
write.csv(table_transect, "tables/table2_insects_by_transect.csv", row.names = FALSE)

# Site average of the two transects (a group missing from one transect counts as 0)
table_transect_mean <- table_transect %>%
  complete(nesting(site, transect), group,
           fill = list(taxa_walks = 0, taxa_with_sweeps = 0, unique_taxa = 0, insects = 0)) %>%
  group_by(site, group) %>%
  summarise(across(taxa_walks:insects, mean), .groups = "drop") %>%
  arrange(site, group)
table_transect_mean
write.csv(table_transect_mean, "tables/table2b_insects_transect_average.csv", row.names = FALSE)


# ===============================================================================
# Table 3. Taxa found at only one site (walks or sweeps)
# ===============================================================================
table_unique <- all_taxa %>%
  left_join(taxon_sites, by = "sci_name") %>%
  filter(n_sites == 1) %>%
  group_by(site, group, common_name, sci_name) %>%
  summarise(found_by = paste(sort(unique(method)), collapse = " + "), .groups = "drop") %>%
  arrange(site, group, common_name)
table_unique
write.csv(table_unique, "tables/table3_unique_taxa_by_site.csv", row.names = FALSE)


# ===============================================================================
# Table 4. Flowers and bare sand for each transect (floral quadrats)
# ===============================================================================
# in-bloom species = the in_bloom list set in 01_pollinator_data.R
bloom_species <- micro_long %>%
  filter(species %in% in_bloom, cover > 0) %>%
  group_by(transect) %>%
  summarise(bloom_species = n_distinct(species),
            bloom_list    = paste(sort(unique(species)), collapse = ", "))

table_floral <- quadrats %>%
  group_by(site, transect) %>%
  summarise(quadrats             = n(),
            bloom_cover_pct      = mean(bloom_cover),
            bare_sand_pct        = mean(bare_sand),
            plant_cover_pct      = mean(veg_cover),
            bloom_sp_per_quadrat = mean(bloom_rich),
            .groups = "drop") %>%
  left_join(bloom_species, by = "transect") %>%
  mutate(bloom_species = replace_na(bloom_species, 0),
         across(bloom_cover_pct:bloom_sp_per_quadrat, ~ round(.x, 1)))
table_floral
write.csv(table_floral, "tables/table4_floral_by_transect.csv", row.names = FALSE)

# The same for each site
bloom_species_site <- micro_long %>%
  filter(species %in% in_bloom, cover > 0) %>%
  group_by(site) %>%
  summarise(bloom_species = n_distinct(species),
            bloom_list    = paste(sort(unique(species)), collapse = ", "))

table_floral_site <- quadrats %>%
  group_by(site) %>%
  summarise(quadrats             = n(),
            bloom_cover_pct      = mean(bloom_cover),
            bare_sand_pct        = mean(bare_sand),
            plant_cover_pct      = mean(veg_cover),
            bloom_sp_per_quadrat = mean(bloom_rich)) %>%
  mutate(site = as.character(site)) %>%
  left_join(bloom_species_site, by = "site") %>%
  mutate(across(bloom_cover_pct:bloom_sp_per_quadrat, ~ round(.x, 1)))
table_floral_site
write.csv(table_floral_site, "tables/table4b_floral_by_site.csv", row.names = FALSE)


# ===============================================================================
# Table 5. Site conditions (possible explanations for site differences)
# ===============================================================================
table_env <- walks %>%
  group_by(site = region) %>%
  summarise(dune_height       = paste(sort(unique(dune_height)), collapse = ", "),
            dist_to_strand_m  = paste(sort(unique(dist_to_strand_m)), collapse = ", "),
            wind_walks_ms     = round(mean(stn_wind_ms), 1),
            temp_walks_C      = round(mean(stn_temp_C), 1)) %>%
  left_join(table_floral_site %>% select(site, bloom_cover_pct, bare_sand_pct), by = "site") %>%
  arrange(factor(site, levels = site_levels))
table_env
write.csv(table_env, "tables/table5_site_conditions.csv", row.names = FALSE)


# ===============================================================================
# Table 6. Bees on each flower (walks) and bee taxa in the sweeps
# ===============================================================================
table_bees <- flower_visits %>%
  group_by(site, plant) %>%
  summarise(insects   = sum(quantity),
            bees      = sum(quantity[group == "bee"]),
            bee_taxa  = n_distinct(sci_name[group == "bee"]),
            .groups = "drop") %>%
  mutate(percent_bees = round(100 * bees / insects, 1)) %>%
  arrange(site, desc(insects))
table_bees
write.csv(table_bees, "tables/table6_bees_by_flower.csv", row.names = FALSE)

sweep_bees <- sweeps %>%
  filter(group == "bee") %>%
  group_by(site) %>%
  summarise(bee_taxa_in_sweeps = n_distinct(sci_name),
            bee_taxa           = paste(sort(unique(common_name)), collapse = ", "))
sweep_bees
write.csv(sweep_bees, "tables/table6b_bees_in_sweeps.csv", row.names = FALSE)