###################################################
###Micro and Macro Data Cleanup and Basic Models###
###################################################

# Packages ---------------------------------------------------------------------
library(tidyverse)
library(writexl)
library(readxl)
library(emmeans)
library(glmmTMB)

# Load Data
# file is just the file name (a text string); read_excel() opens it below.
# (read_xlsx("Datasheet.xlsx") read the first sheet into a table, which caused
#  "Error: `path` must be a string" when it was passed to read_excel())
file <- "Datasheet.xlsx"


# Species-name cleanup + flowering plant designation ---------------------------
fix_names <- c(
  "sea oats"             = "sea oat",
  "croton"               = "beach croton",
  "narrowleaf grass"     = "narrowleaf silkgrass",
  "narowleaf silkgrass"  = "narrowleaf silkgrass",
  "salt grass"           = "saltgrass",
  "greenbriars"          = "greenbriar",
  "cordgrass"            = "prairie cordgrass",
  "apuntia"              = "opuntia",
  "unknown bramble"      = "bramble",                
  "camporweed"           = "camphorweed",
  "american mawan grass" = "american beachgrass"
)

# flowering = TRUE for insect-pollinated flowering plants
# grasses = FALSE 
flower_key <- tribble(
  ~species,                 ~flowering,
  "camphorweed",            TRUE,
  "narrowleaf silkgrass",   TRUE,   
  "beach croton",           TRUE,
  "goldentop",              TRUE,
  "purple passionflower",   TRUE,
  "southern dewberry",      TRUE,
  "bramble",                TRUE,
  "rose family",            TRUE,
  "greenbriar",             TRUE,
  "opuntia",                TRUE,
  "dog fennel",             FALSE,  
  "wax myrtle",             FALSE,
  "russian thistle",        FALSE,
  "sea oat",                FALSE,
  "saltgrass",              FALSE,
  "prairie cordgrass",      FALSE,
  "hairawn muhly",          FALSE,
  "american beachgrass",    FALSE,
  "unknown grass",          FALSE,
  "cone river caperose",    FALSE      # species is not in north america, so I will treat it as unknown
)

clean_species <- function(x) {
  x <- str_squish(str_to_lower(x))
  ifelse(x %in% names(fix_names), fix_names[x], x)
}


# Micro Floral -----------------------------------------------------------------
# Rename columns 
micro_wide <- read_excel(file, sheet = "micro floral", skip = 1, 
                         col_names = c("transect", "mark", "side", "pct_1", "sp_1", 
                                       "pct_2", "sp_2", "pct_3", "sp_3", "pct_4", 
                                       "sp_4", "pct_5", "sp_5"))        

# Move all sand % or other to pct_5/sp_5
micro_wide <- micro_wide %>%
  mutate(move  = is.na(sp_4) & !is.na(pct_4) & is.na(pct_5) & sp_5 %in% "sand",
         pct_5 = ifelse(move, pct_4, pct_5),
         pct_4 = ifelse(move, NA, pct_4)) %>%
  select(-move)

# Create long-format table
micro_long <- micro_wide %>%
  mutate(transect = str_squish(transect)) %>% # removes extra spaces from transect names
  pivot_longer(cols = -c(transect, mark, side), # keeps these columns as keys
               names_to = c(".value", "slot"), # pct/sp goes into value, no. goes into slot
               names_sep = "_") %>% # split names at the "_"
  filter(!is.na(pct) | !is.na(sp)) %>%                   # drop missing cells
  mutate(species = clean_species(sp), # runs cleanup function from above
         species = ifelse(is.na(species), "unidentified", species), # if species name is missing, call it unidentified
         site    = word(transect, 1),  # creates site column using transect                   # north / intermediate / south
         type    = case_when(species == "sand"            ~ "bare sand",
                             str_starts(species, "dead")  ~ "dead",
                             TRUE                         ~ "live plant")) %>%
  left_join(flower_key, by = "species") %>% # adds a flowering value based on key I made
  select(site, transect, mark, side, species, type, flowering, cover = pct)

micro_long


# Fix Sand Column --------------------------------------------------------------
# Some rows didn't add to 100, probably me doing bad math in google sheets

# Quadrats that don't add to 100
micro_long %>%
  group_by(transect, mark, side) %>%
  summarise(total = sum(cover, na.rm = TRUE), .groups = "drop") %>%
  filter(total != 100)

# plant cover (live + dead) in each quadrat
veg <- micro_long %>%
  filter(type != "bare sand") %>%
  group_by(site, transect, mark, side) %>%
  summarise(veg_cover = sum(cover, na.rm = TRUE), .groups = "drop")

# New sand value = 100 - plant cover
new_sand <- micro_long %>%
  distinct(site, transect, mark, side) %>%
  left_join(veg, by = c("site", "transect", "mark", "side")) %>%
  mutate(veg_cover = coalesce(veg_cover, 0),        # quadrats with only sand
         species = "sand", type = "bare sand", flowering = NA,
         cover = pmax(100 - veg_cover, 0)) %>%      # never below 0
  filter(cover > 0) %>%
  select(-veg_cover)

# Swap the old sand rows for the new ones
micro_long <- micro_long %>%
  filter(type != "bare sand") %>%
  bind_rows(new_sand) %>%
  arrange(transect, side, mark)


# Micro Summary ----------------------------------------------------------------
quads <- micro_long %>%
  group_by(site, transect, mark, side) %>%
  summarise(
    # Calculate overall richness by site and flowering richness
    richness     = n_distinct(species[type == "live plant"]), 
    flower_rich  = n_distinct(species[type == "live plant" & flowering %in% TRUE]),
    
    # Calculate cover of flower, vegetation (live/dead), and sand
    flower_cover = sum(cover[type == "live plant" & flowering %in% TRUE], na.rm = TRUE),
    veg_cover    = sum(cover[type != "bare sand"], na.rm = TRUE),   # live + dead
    sand_recorded = sum(cover[type == "bare sand"], na.rm = TRUE),
    .groups = "drop") %>%
  
  # bare sand = recorded sand %, fix any columns where sand was left blank (rest of the quadrat is sand)
  mutate(bare_sand = ifelse(sand_recorded > 0, sand_recorded, 100 - veg_cover),
         site = factor(site, levels = c("north", "intermediate", "south")))

# Summary by site
quads %>%
  group_by(site) %>%
  summarise(n_quadrats = n(),
            mean_richness = mean(richness),
            mean_flower_rich = mean(flower_rich),
            mean_bare_sand = mean(bare_sand),
            mean_flower_cover = mean(flower_cover))

# Total species found at each site (all quadrats pooled)
micro_long %>% filter(type == "live plant") %>%
  group_by(site) %>% summarise(total_species = n_distinct(species))



# Micro: Does richness differ between sites? -----------------------------------
# Quadrats are not independent, so they are a random effect in transects
# Anova isn't as good as GLM because of count data and lack of independence
# running a one-way anova with the 2 values per site has very little power

# Species richness per quadrat (count -> Poisson)
m_rich <- glmmTMB(richness ~ site + (1 | transect), 
                  family = poisson, 
                  data = quads)
# testing site as the independent variable, 1|transect is a random effect

# Flowering-plant richness per quadrat
m_frich <- glmmTMB(flower_rich ~ site + (1 | transect), 
                   family = poisson,
                   data = quads)

# Bare sand %
m_sand <- glmmTMB(bare_sand / 100 ~ site + (1 | transect), 
                  family = ordbeta, 
                  data = quads)
# uses ordbeta because it is a 0 to 100 value

# Flowering-plant % cover
m_fcov <- glmmTMB(flower_cover / 100 ~ site + (1 | transect), 
                  family = ordbeta, 
                  data = quads)

# Overall site effect and pairwise comparisons
for (m in list(m_rich, m_frich, m_sand, m_fcov)) {
  print(formula(m))
  print(anova(update(m, . ~ . - site), m)) # fits model without site for comparison
  print(emmeans(m, pairwise ~ site, type = "response"))  # tests which sites differ
}


# Macro ------------------------------------------------------------------------
macro_long <- read_excel(file, sheet = "macro floral", col_types = "text") %>% 
  # fixes columns as text, excel thinks they are dates
  mutate(chunk = ifelse(str_detect(chunk, "-"), chunk, "10-20"),
         transect = str_squish(transect),
         
         # north 1 and north 2 labels were swapped on this sheet
         transect = case_when(transect == "north 1" ~ "north 2",
                              transect == "north 2" ~ "north 1",
                              TRUE ~ transect),
         site     = factor(word(transect, 1), levels = c("north", "intermediate", "south"))) %>%
  
  # Makes one species column
  pivot_longer(c(`species 1`, `species 2`), values_to = "species", values_drop_na = TRUE) %>%
  mutate(species = clean_species(species)) %>%
  left_join(flower_key, by = "species") %>%
  select(site, transect, chunk, side, species, flowering)

macro_long

# Species list per site
macro_long %>% filter(species != "sand") %>%
  group_by(site) %>% summarise(n_species = n_distinct(species),
                               species = paste(sort(unique(species)), collapse = ", "))



# Macro: what is the dominant cover type? --------------------------------------
# Per chunk
chunks <- macro_long %>%
  group_by(site, transect, chunk, side) %>%
  summarise(sand_dom   = any(species == "sand"),
            flower_dom = any(flowering %in% TRUE), .groups = "drop")

chunks %>% group_by(site) %>%
  summarise(n_chunks = n(), pct_sand = 100 * mean(sand_dom), pct_flower = 100 * mean(flower_dom))

# Binomial Model with yes/no data
m_macro <- glmmTMB(flower_dom ~ site + (1 | transect), 
                   family = binomial, 
                   data = chunks)
anova(update(m_macro, . ~ . - site), m_macro) # test without site again


# Save corrected datafiles -----------------------------------------------------
writexl::write_xlsx(list(micro_long = micro_long, macro_long = macro_long, micro_quadrats = quads),
                    "floral_long_corrected.xlsx")

# Save the R objects so the plotting script can load them without re-running this one.
# Unlike Excel, an .RData file keeps factor orders (north, intermediate, south).
save(micro_long, macro_long, quads, chunks, file = "floral_objects.RData")