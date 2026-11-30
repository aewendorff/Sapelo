#####################
###Distance to Sea###
#####################


# Load Packages -----------------------------------------------------------
library(readxl)
library(tidyverse)
library(glmmTMB)
library(emmeans)


# Color Scheme and figure theme
site_levels <- c("north", "intermediate", "south")
site_cols   <- c("north" = "#014c7aff", "intermediate" = "#43b8c2ff", "south" = "#ffad49ff")

theme_report <- theme_bw(base_size = 12) +
  theme(strip.background = element_blank(),
        strip.text       = element_text(face = "bold", size = 11),
        legend.position  = "bottom",
        legend.title     = element_blank())


# Data -------------------------------------------------------------------------
sub <- read_excel("pollinator_subtransects.xlsx", sheet = "subtransects") %>%
  mutate(site     = factor(region, levels = site_levels),
         day      = factor(day),                 # walk day 1-4
         dist10   = dist_to_sea_m / 10,          # distance in 10 m units
         flower10 = flower_cover_pct / 10)       # flowering cover in 10% units to match the distance

# Average the 4 walks for each 10 m section
sections <- sub %>%
  group_by(site, transect, segment, dist_to_sea_m) %>%
  summarise(insects      = mean(visits), # insects on flowers per walk
            taxa         = mean(richness), # insect taxa on flowers per walk
            flower_cover = first(flower_cover_pct), # plant cover doesn't change
            plant_cover  = first(plant_cover_pct),
            .groups = "drop")


# Models: insects vs distance to sea ---------------------------------------------
# repsonse = no of insects on flowers in one section on one walk (visit)
# independent = dist10, change for every 10 m from the sea
# nbinom2 = negative binomial, a count model
# (1 | transect) = sections on the same transect may be alike
# (1 | transect:segment) = the same section is walked 4 times (repeated measures)
# day = fixed effect, because weather and time differed between the 4 days


m_ins   <- glmmTMB(visits ~ dist10 + site + day + (1 | transect) + (1 | transect:segment),
                   family = nbinom2, data = sub)

# Null model, without dist10
m_ins0  <- glmmTMB(visits ~          site + day + (1 | transect) + (1 | transect:segment),
                   family = nbinom2, data = sub)
anova(m_ins0, m_ins)  # does distance matter?
summary(m_ins)
exp(fixef(m_ins)$cond["dist10"])  # times more insects per 10 m farther from sea


# Is the distance effect different at each site?
m_ins_x <- glmmTMB(visits ~ dist10 * site + day + (1 | transect) + (1 | transect:segment),
                   family = nbinom2, data = sub)
anova(m_ins, m_ins_x)
emtrends(m_ins_x, ~ site, var = "dist10")  # slope at each site (log scale)


# Does distance still matter once flowering cover is in the model?
m_ins_f  <- glmmTMB(visits ~ dist10 + flower10 + site + day + (1 | transect) + (1 | transect:segment),
                    family = nbinom2, data = sub)
m_ins_f0 <- glmmTMB(visits ~          flower10 + site + day + (1 | transect) + (1 | transect:segment),
                    family = nbinom2, data = sub)
anova(m_ins_f0, m_ins_f)                   # distance, after flowers
anova(m_ins, m_ins_f)                      # flowers, after distance

# Same models for number of insect taxa (swap visits for richness)
m_tax  <- glmmTMB(richness ~ dist10 + site + day + (1 | transect) + (1 | transect:segment),
                  family = nbinom2, data = sub)
m_tax0 <- glmmTMB(richness ~          site + day + (1 | transect) + (1 | transect:segment),
                  family = nbinom2, data = sub)
anova(m_tax0, m_tax)
exp(fixef(m_tax)$cond["dist10"])


# Insects along the gradient ---------------------------------------------------
ins_long <- sections %>%
  select(site, dist_to_sea_m, insects, taxa) %>%
  pivot_longer(c(insects, taxa), names_to = "measure") %>%
  mutate(measure = recode(measure, insects = "Insects on flowers per walk",
                          taxa = "Insect taxa on flowers per walk"),
         measure = factor(measure, levels = c("Insects on flowers per walk",
                                              "Insect taxa on flowers per walk")))

fig_insects <- ggplot(ins_long, aes(dist_to_sea_m, value, color = site)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "glm", method.args = list(family = quasipoisson),
              formula = y ~ x, se = FALSE, linewidth = 1.1) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_color_manual(values = site_cols) +
  labs(x = "Distance to sea (m)", y = NULL) +
  theme_report +
  theme(plot.caption = element_text(color = "grey40", hjust = 0))

fig_insects
ggsave("figures/insects_vs_distance_to_sea.png", fig_insects, width = 9, height = 4.5, dpi = 300)


# Plants and insects stacked ---------------------------------------------------
stack_long <- sections %>%
  select(site, dist_to_sea_m, plant_cover, flower_cover, insects, taxa) %>%
  pivot_longer(c(plant_cover, flower_cover, insects, taxa), names_to = "measure") %>%
  mutate(measure = recode(measure,
                          plant_cover  = "Plant cover (%)",
                          flower_cover = "Flowering cover (%)",
                          insects      = "Insects per walk",
                          taxa         = "Insect taxa per walk"),
         measure = factor(measure, levels = c("Plant cover (%)", "Flowering cover (%)",
                                              "Insects per walk", "Insect taxa per walk")))

# straight lines for plant cover; count-model curves for insects (so they can't go below 0)
fig_stack <- ggplot(stack_long, aes(dist_to_sea_m, value, color = site)) +
  geom_point(alpha = 0.6, size = 1.8) +
  geom_smooth(data = filter(stack_long, grepl("cover", measure)),
              method = "lm", formula = y ~ x, se = FALSE, linewidth = 1) +
  geom_smooth(data = filter(stack_long, grepl("Insect", measure)),
              method = "glm", method.args = list(family = quasipoisson),
              formula = y ~ x, se = FALSE, linewidth = 1) +
  facet_grid(measure ~ site, scales = "free_y", switch = "y") +
  scale_color_manual(values = site_cols, guide = "none") +
  labs(x = "Distance to sea (m)", y = NULL) +
  theme_report +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90),
        plot.caption = element_text(color = "grey40", hjust = 0))

fig_stack
ggsave("figures/plants_insects_stacked_distance.png", fig_stack, width = 10, height = 9, dpi = 300)


# Plants and insects on the same axes ------------------------------------------
# Cover (%) and insect counts have different units, so each is shown as a percentage of
# its own highest section value. This compares the SHAPE of the trends, not the amounts.
same_long <- sections %>%
  mutate(`Plant cover`     = 100 * plant_cover  / max(plant_cover),
         `Flowering cover` = 100 * flower_cover / max(flower_cover),
         `Insects on flowers` = 100 * insects   / max(insects)) %>%
  select(site, dist_to_sea_m, `Plant cover`, `Flowering cover`, `Insects on flowers`) %>%
  pivot_longer(-c(site, dist_to_sea_m), names_to = "measure") %>%
  mutate(measure = factor(measure, levels = c("Plant cover", "Flowering cover", "Insects on flowers")))

measure_cols <- c("Plant cover" = "#4D9221", "Flowering cover" = "#C51B7D",
                  "Insects on flowers" = "#4B3FB5")

fig_same <- ggplot(same_long, aes(dist_to_sea_m, value, color = measure, shape = measure)) +
  geom_point(alpha = 0.55, size = 1.9) +
  geom_smooth(data = filter(same_long, measure != "Insects on flowers"),
              method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.1) +
  geom_smooth(data = filter(same_long, measure == "Insects on flowers"),
              method = "glm", method.args = list(family = quasipoisson),
              formula = y ~ x, se = FALSE, linewidth = 1.1) +
  facet_wrap(~ site) +
  scale_color_manual(values = measure_cols) +
  scale_shape_manual(values = c(16, 17, 15)) +
  labs(x = "Distance to sea (m)", y = "% of highest section value") +
  theme_report +
  theme(plot.caption = element_text(color = "grey40", hjust = 0))

fig_same
ggsave("figures/plants_insects_same_axes_distance.png", fig_same, width = 10, height = 4.5, dpi = 300)
