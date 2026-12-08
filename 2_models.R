#################
### 02 Models ###
#################
# Parts A-D: sea-to-inland questions (uses transect sections or quadrats, with distance)
# Part E: site questions (uses the raw records: whole walks, sweeps)
# Part F: which insects, where (PERMANOVA)
# Parts G-H: is bare sand behind the patterns?

# Packages ---------------------------------------------------------------------
library(tidyverse)
library(glmmTMB)
library(emmeans)
library(vegan)

load("pollinator_objects.RData")
drop_gulf_fritillary                 # FALSE = gulf fritillaries included, TRUE = left out


# ==============================================================================
# PART A. Are there more insects, and more kinds, farther inland?
# ==============================================================================
# visits = insects on flowers, richness = insect taxa.

# A1. Abundance ----------------------------------------------------------------
# General Model
m_abund <- glmmTMB(visits ~ dist10 + site + day + (1 | transect) + (1 | transect:segment),
                   family = nbinom2, data = sub)

summary(m_abund)
drop1(m_abund, test = "Chisq") # tests for distance, site and day
exp(fixef(m_abund)$cond) # effects as multipliers

# Is the distance slope different at each site?
m_abund_x <- glmmTMB(visits ~ dist10 * site + day + (1 | transect) + (1 | transect:segment),
                     family = nbinom2, data = sub)
anova(m_abund, m_abund_x)

abund_slopes <- as.data.frame(emtrends(m_abund_x, ~ site, var = "dist10"))
abund_slopes$per_10m <- exp(abund_slopes$dist10.trend) # multiplier per 10 m inland
abund_slopes$lower   <- exp(abund_slopes$asymp.LCL) # 95% CI
abund_slopes$upper   <- exp(abund_slopes$asymp.UCL)
abund_slopes


# A2. Richness -----------------------------------------------------------------
m_rich <- glmmTMB(richness ~ dist10 + site + day + (1 | transect) + (1 | transect:segment),
                  family = nbinom2, data = sub)

summary(m_rich)
drop1(m_rich, test = "Chisq")
exp(fixef(m_rich)$cond)

m_rich_x <- glmmTMB(richness ~ dist10 * site + day + (1 | transect) + (1 | transect:segment),
                    family = nbinom2, data = sub)
anova(m_rich, m_rich_x)

rich_slopes <- as.data.frame(emtrends(m_rich_x, ~ site, var = "dist10"))
rich_slopes$per_10m <- exp(rich_slopes$dist10.trend)
rich_slopes$lower   <- exp(rich_slopes$asymp.LCL)
rich_slopes$upper   <- exp(rich_slopes$asymp.UCL)
rich_slopes


# ==============================================================================
# PART B. Is there more flowering plant cover farther inland?
# ==============================================================================
# One row per floral quadrat, bloom_cover = % cover of in-bloom flowering plants

# B1. In-bloom cover (0-1,ordered beta)
m_flower <- glmmTMB(bloom_cover / 100 ~ dist10 + site + (1 | transect),
                    family = ordbeta, data = quadrats)

summary(m_flower)
drop1(m_flower, test = "Chisq")
exp(fixef(m_flower)$cond["dist10"]) # odds of cover multiplied by this per 10 m

m_flower_x <- glmmTMB(bloom_cover / 100 ~ dist10 * site + (1 | transect),
                      family = ordbeta, data = quadrats)
anova(m_flower, m_flower_x) # does the slope differ by site?

# B2. Number of in-bloom species per quadrat
m_bloom_rich <- glmmTMB(bloom_rich ~ dist10 + site + (1 | transect),
                        family = poisson, data = quadrats)

summary(m_bloom_rich)
drop1(m_bloom_rich, test = "Chisq")
exp(fixef(m_bloom_rich)$cond["dist10"])


# ===============================================================================
# PART C. Intermediate disturbance: does diversity peak in the middle of the dune?
# ===============================================================================
# intermediate disturbance hypothesis predicts diversity is highest at middle distances
# Test: add a curved term, dist10^2. A significant NEGATIVE curve = a peak in the middle.

# C1. Insect richness ----------------------------------------------------------
m_rich_curve <- glmmTMB(richness ~ dist10 + I(dist10^2) + site + day + (1 | transect) + (1 | transect:segment),
                        family = nbinom2, data = sub)
anova(m_rich, m_rich_curve)                     # straight line vs curve
fixef(m_rich_curve)$cond["I(dist10^2)"]         # negative = hump, positive = U-shape

# C2. Insect abundance ---------------------------------------------------------
m_abund_curve <- glmmTMB(visits ~ dist10 + I(dist10^2) + site + day + (1 | transect) + (1 | transect:segment),
                         family = nbinom2, data = sub)
anova(m_abund, m_abund_curve)
fixef(m_abund_curve)$cond["I(dist10^2)"]

# C3. Plant species per quadrat (all plant species) ----------------------------
m_plant_rich       <- glmmTMB(richness ~ dist10 + site + (1 | transect), family = poisson, data = quadrats)
m_plant_rich_curve <- glmmTMB(richness ~ dist10 + I(dist10^2) + site + (1 | transect), family = poisson, data = quadrats)
anova(m_plant_rich, m_plant_rich_curve)
fixef(m_plant_rich_curve)$cond["I(dist10^2)"]


# ===============================================================================
# PART D. Why more insects inland? Flowering cover, bare sand and wind
# ===============================================================================

# D1. How related are the possible explanations? -------------------------------
cor(sub %>% select(dist_to_sea_m, flower_cover_pct, bare_sand_pct, wind))

# D2. Abundance explained by the environment instead of distance
m_abund_env <- glmmTMB(visits ~ flower10 + sand10 + wind + site + (1 | transect) + (1 | transect:segment),
                       family = nbinom2, data = sub)

summary(m_abund_env)
drop1(m_abund_env, test = "Chisq") # each variable, with the others held constant
exp(fixef(m_abund_env)$cond)

# Does distance still matter once the environment is in the model? -------------
m_abund_env_d <- glmmTMB(visits ~ flower10 + sand10 + wind + dist10 + site + (1 | transect) + (1 | transect:segment),
                         family = nbinom2, data = sub)
anova(m_abund_env, m_abund_env_d)

# D3. Same for richness --------------------------------------------------------
m_rich_env <- glmmTMB(richness ~ flower10 + sand10 + wind + site + (1 | transect) + (1 | transect:segment),
                      family = nbinom2, data = sub)

summary(m_rich_env)
drop1(m_rich_env, test = "Chisq")
exp(fixef(m_rich_env)$cond)

m_rich_env_d <- glmmTMB(richness ~ flower10 + sand10 + wind + dist10 + site + (1 | transect) + (1 | transect:segment),
                        family = nbinom2, data = sub)
anova(m_rich_env, m_rich_env_d)


# ===============================================================================
# PART E. Do the sites differ?
# ===============================================================================

# E1. Insects per walk ---------------------------------------------------------
# ALL insects including the flybys
m_walk_abund <- glmmTMB(insects ~ site + day + (1 | transect), family = nbinom2, data = walk_totals)

summary(m_walk_abund)
drop1(m_walk_abund, test = "Chisq")
emmeans(m_walk_abund, pairwise ~ site, type = "response")

# E2. Taxa per walk ------------------------------------------------------------
m_walk_rich <- glmmTMB(taxa ~ site + day + (1 | transect), family = poisson, data = walk_totals)

summary(m_walk_rich)
drop1(m_walk_rich, test = "Chisq")
emmeans(m_walk_rich, pairwise ~ site, type = "response")

# E3. Total taxa per transect, walks + sweeps ----------------------------------
count(site_taxa, site, source)
transect_taxa

m_site_rich <- glm(taxa ~ site, family = poisson, data = transect_taxa)
anova(m_site_rich, test = "Chisq")
emmeans(m_site_rich, pairwise ~ site, type = "response")
deviance(m_site_rich) / df.residual(m_site_rich) # spread check: well above 1 = too variable

# E4. Rarefied richness --------------------------------------------------------
# expected richness if everything had the same count obs. as the North sites
site_comm <- poll %>%
  count(site, sci_name, wt = quantity) %>%
  pivot_wider(names_from = sci_name, values_from = n, values_fill = 0)
site_names <- as.character(site_comm$site)
site_comm  <- site_comm %>% select(-site) %>% as.data.frame()   # plain data frame, so it can have row names
rownames(site_comm) <- site_names

rowSums(site_comm)                                   # insects per site
n_min <- min(rowSums(site_comm))                     # the smallest site
rare  <- rarefy(site_comm, sample = n_min, se = TRUE)
rare                                                 # row 1 = expected taxa, row 2 = SE

# E5. Flowering cover, bare sand and in-bloom species by site ------------------
# Pairwise comparisons on the model
m_flower_site <- glmmTMB(bloom_cover / 100 ~ site + (1 | transect), family = ordbeta, data = quadrats)
drop1(m_flower_site, test = "Chisq")
emmeans(m_flower_site, pairwise ~ site)

m_sand_site <- glmmTMB(bare_sand / 100 ~ site + (1 | transect), family = ordbeta, data = quadrats)
drop1(m_sand_site, test = "Chisq")
emmeans(m_sand_site, pairwise ~ site)

m_bloom_rich_site <- glmmTMB(bloom_rich ~ site + (1 | transect), family = poisson, data = quadrats)
drop1(m_bloom_rich_site, test = "Chisq")
emmeans(m_bloom_rich_site, pairwise ~ site, type = "response")


# ===============================================================================
# PART F. Are different insects seen in different sites, and closer to the sea?
# ===============================================================================
# All composition tests use PROPORTIONS: decostand(..., "total") turns each row's counts
# into proportions, so the tests compare the MIX of insects, not how many there are
# (numbers are tested in Parts A and E). Same approach as Figure 2 in 5_figures.R.
# sqrt() softens the effect of very common species so rarer insects also count.
prop_walk        <- decostand(comm_walk, "total")          # whole walks, taxa
prop_walk_groups <- decostand(comm_walk_groups, "total")   # whole walks, insect groups
prop_taxa        <- decostand(comm_taxa, "total")          # sections (5+ insects), taxa
prop_groups      <- decostand(comm_groups, "total")        # sections (5+ insects), insect groups

set.seed(1)    # PERMANOVA uses random shuffles; this makes the p-values repeatable

# F1. By site, whole walks
adonis2(sqrt(prop_walk) ~ site + day, data = env_walk,
        method = "bray", by = "margin", permutations = 999)
adonis2(sqrt(prop_walk_groups) ~ site + day, data = env_walk_groups,
        method = "bray", by = "margin", permutations = 999)
anova(betadisper(vegdist(sqrt(prop_walk), method = "bray"), env_walk$site))   # equal spread?

# F2. By site and distance, sections (5+ insects)

# each term after the other (by = "margin")
adonis2(sqrt(prop_taxa) ~ site + dist_to_sea_m, data = env_taxa,
        method = "bray", by = "margin", permutations = 999)
adonis2(sqrt(prop_groups) ~ site + dist_to_sea_m, data = env_groups,
        method = "bray", by = "margin", permutations = 999)

# does the sea-to-inland change differ between sites? (site x distance, terms in order)
set.seed(1)
adonis2(sqrt(prop_taxa) ~ site * dist_to_sea_m, data = env_taxa,
        method = "bray", by = "terms", permutations = 999)
set.seed(1)
adonis2(sqrt(prop_groups) ~ site * dist_to_sea_m, data = env_groups,
        method = "bray", by = "terms", permutations = 999)

anova(betadisper(vegdist(sqrt(prop_taxa), method = "bray"), env_taxa$site))   # equal spread?

# F3. Does composition follow flowering cover and bare sand (after site)?
adonis2(sqrt(prop_taxa) ~ site + flower_cover_pct + bare_sand_pct, data = env_taxa,
        method = "bray", by = "margin", permutations = 999)


# ===============================================================================
# PART G. One site at a time: is bare sand behind the distance effect?
# ===============================================================================
focus_site <- "south"                       # change to "north" or "intermediate"

site_sub  <- sub      %>% filter(site == focus_site)    # sections on each walk
site_quad <- quadrats %>% filter(site == focus_site)    # floral quadrats

# G1. Does bare sand change with distance at this site?
m_h_sand_dist <- glmmTMB(bare_sand / 100 ~ dist10 + transect, family = ordbeta, data = site_quad)
drop1(m_h_sand_dist, test = "Chisq")
fixef(m_h_sand_dist)$cond["dist10"]          # negative = less sand farther inland
cor(site_sub$dist10, site_sub$sand10)        # how closely sand and distance travel together

# G2. Insects: distance only, sand only, then both
m_h_dist <- glmmTMB(visits ~ dist10 + transect + day + (1 | transect:segment),
                    family = nbinom2, data = site_sub)
drop1(m_h_dist, test = "Chisq")
exp(fixef(m_h_dist)$cond["dist10"])

m_h_sand <- glmmTMB(visits ~ sand10 + transect + day + (1 | transect:segment),
                    family = nbinom2, data = site_sub)
drop1(m_h_sand, test = "Chisq")
exp(fixef(m_h_sand)$cond["sand10"])

m_h_both <- glmmTMB(visits ~ dist10 + sand10 + transect + day + (1 | transect:segment),
                    family = nbinom2, data = site_sub)
drop1(m_h_both, test = "Chisq")
exp(fixef(m_h_both)$cond[c("dist10", "sand10")])

# G3. Same for insect taxa
m_h_rich_both <- glmmTMB(richness ~ dist10 + sand10 + transect + day + (1 | transect:segment),
                         family = nbinom2, data = site_sub)
drop1(m_h_rich_both, test = "Chisq")
exp(fixef(m_h_rich_both)$cond[c("dist10", "sand10")])


# ===============================================================================
# PART H. Is bare sand why the insect communities differ?
# ===============================================================================
set.seed(1)

# H1. Does the site difference in composition shrink once sand is accounted for?
#     by = "terms" tests in order: sand first, then site on what's left
#     (proportions, as in Part F)
adonis2(sqrt(prop_taxa) ~ site, data = env_taxa,
        method = "bray", permutations = 999)                       # site alone
adonis2(sqrt(prop_taxa) ~ bare_sand_pct, data = env_taxa,
        method = "bray", permutations = 999)                       # sand alone
adonis2(sqrt(prop_taxa) ~ bare_sand_pct + site, data = env_taxa,
        method = "bray", by = "terms", permutations = 999)         # site after sand

# Same for functional groups
adonis2(sqrt(prop_groups) ~ site, data = env_groups,
        method = "bray", permutations = 999)
adonis2(sqrt(prop_groups) ~ bare_sand_pct + site, data = env_groups,
        method = "bray", by = "terms", permutations = 999)

# H2. Within one site: does sand change which insects you see?
focus_site <- "intermediate"                          # change to "south" or "north"
keep       <- env_taxa$site == focus_site
site_comm  <- comm_taxa[keep, ]
site_comm  <- site_comm[, colSums(site_comm) > 0]     # drop taxa not seen at this site
site_prop  <- decostand(site_comm, "total")           # proportions, as in Part F
adonis2(sqrt(site_prop) ~ bare_sand_pct + transect, data = env_taxa[keep, ],
        method = "bray", by = "margin", permutations = 999)

# H3. Share of visitors that are bees or wasps, in each section
bee_wasp <- located %>%
  group_by(transect, seg_start) %>%
  summarise(bee_wasp = sum(quantity[group %in% c("bee", "wasp")]),
            insects  = sum(quantity), .groups = "drop") %>%
  left_join(sections %>% select(site, transect, seg_start, bare_sand_pct, dist_to_sea_m),
            by = c("transect", "seg_start")) %>%
  mutate(sand10 = bare_sand_pct / 10,
         dist10 = dist_to_sea_m / 10)

m_bw <- glmmTMB(cbind(bee_wasp, insects - bee_wasp) ~ sand10 + dist10 + site + (1 | transect),
                family = binomial, data = bee_wasp)
drop1(m_bw, test = "Chisq")
exp(fixef(m_bw)$cond)          # odds multipliers: per 10% sand, per 10 m, site vs north