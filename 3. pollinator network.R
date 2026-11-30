#####################################
### 03 Plant-pollinator networks  ###
#####################################
# Exploratory. One network for all sites together, and one per site
# (the two transects at each site pooled). Ideas from "Visualising
# plant-pollinator networks with Dash" (Rob, Medium 2024):
#   web drawing, sorted heatmap, number of partners per species,
#   pollinators that share plants (one-mode projection), and filtering.
# Names (common or scientific) are set by name_type in 01_pollinator_data.R.
# Needs pollinator_objects.RData (made by 01_pollinator_data.R)

# Packages ---------------------------------------------------------------------
library(igraph)       # network drawing; loaded first so dplyr wins any name clashes
library(tidyverse)
library(bipartite)

load("pollinator_objects.RData")
dir.create("figures/networks", recursive = TRUE, showWarnings = FALSE)


# Data with the chosen names --------------------------------------------------------
visits <- flower_visits %>%
  transmute(site, group, quantity,
            plant = plant_label,        # e.g. camphorweed (or Heterotheca subaxillaris)
            taxon = taxon_label)        # e.g. gulf fritillary (or Dione vanillae)

name_face <- ifelse(use_italics, "italic", "plain")   # font for names in ggplot figures

# Colors: each pollinator taxon gets the color of its insect group
taxon_groups <- visits %>% distinct(taxon, group)
taxon_cols   <- group_cols[as.character(taxon_groups$group)]
names(taxon_cols) <- taxon_groups$taxon


# 1. Build the networks ------------------------------------------------------------
# A network is a table: rows = plants, columns = pollinator taxa,
# cells = number of insects of that taxon seen on that plant.
# frame2webs() makes one table per value of webID.
all_web <- visits %>%
  transmute(lower = plant, higher = taxon, webID = "all sites", freq = quantity) %>%
  as.data.frame() %>%
  frame2webs(type.out = "list")

site_webs <- visits %>%
  transmute(lower = plant, higher = taxon, webID = as.character(site), freq = quantity) %>%
  as.data.frame() %>%
  frame2webs(type.out = "list")

webs <- c(all_web, site_webs[site_levels])   # list of 4: all sites, north, intermediate, south
names(webs)
webs[["north"]]                              # look at one


# 2. Web drawing for each network --------------------------------------------------
for (w in names(webs)) {
  web <- webs[[w]]
  png(paste0("figures/networks/web_", gsub(" ", "_", w), ".png"),
      width = 2000, height = 2200, res = 200)
  plotweb(web,
          sorting       = "dec",                         # most insects at the top
          horizontal    = TRUE,                          # pollinators left, plants right
          higher_color  = taxon_cols[colnames(web)],     # pollinators colored by group
          lower_color   = "grey30",
          higher_italic = use_italics,                   # italics only for scientific names
          lower_italic  = use_italics,
          main          = paste0(w, ": ", sum(web), " insects"),
          mar           = c(4, 1, 3, 1))
  legend("bottom", legend = names(group_cols), fill = group_cols, horiz = TRUE,
         bty = "n", cex = 0.8, inset = -0.06, xpd = TRUE)
  dev.off()
}


# 3. Heatmap of the same network (all sites) ----------------------------------------
# Sorted by number of insects, so the busiest plants and pollinators are top-left.
heat <- visits %>% count(plant, taxon, wt = quantity)

plant_order <- heat %>% count(plant, wt = n, sort = TRUE)
taxon_order <- heat %>% count(taxon, wt = n, sort = TRUE)

heat <- heat %>%
  mutate(plant = factor(plant, levels = rev(plant_order$plant)),
         taxon = factor(taxon, levels = taxon_order$taxon))

heat_fig <- ggplot(heat, aes(taxon, plant, fill = n)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       breaks = c(1, 10, 100), name = "Insects") +
  labs(x = NULL, y = NULL) +
  theme_report +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, face = name_face, size = 8),
        axis.text.y = element_text(face = name_face),
        panel.grid  = element_blank(),
        legend.position = "right", legend.title = element_text(size = 10))

heat_fig
ggsave("figures/networks/heatmap_all_sites.png", heat_fig, width = 13, height = 5.5, dpi = 300)


# 4. Number of partners per species (distinct interactions) --------------------------
# Pollinators (all sites): how many different plants each taxon visited
taxon_partners <- visits %>%
  distinct(taxon, group, plant) %>%
  count(taxon, group, name = "plants")

partner_fig <- ggplot(taxon_partners, aes(plants, reorder(taxon, plants), fill = group)) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = group_cols) +
  scale_x_continuous(breaks = 1:7, expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Number of plant species visited", y = NULL) +
  theme_report +
  theme(axis.text.y = element_text(face = name_face, size = 8)) +
  guides(fill = guide_legend(nrow = 1))

partner_fig
ggsave("figures/networks/partners_per_pollinator.png", partner_fig, width = 7, height = 9, dpi = 300)

# Plants, at each site: how many different pollinator taxa visited each plant
plant_partners <- visits %>%
  group_by(site, plant) %>%
  summarise(taxa = n_distinct(taxon), insects = sum(quantity), .groups = "drop")

plant_fig <- ggplot(plant_partners, aes(taxa, reorder(plant, taxa), fill = site)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0("n = ", insects)), hjust = -0.1, size = 3) +
  facet_wrap(~ site, scales = "free_y") +
  scale_fill_manual(values = site_cols, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.45))) +
  labs(x = "Number of pollinator taxa visiting", y = NULL) +
  theme_report +
  theme(axis.text.y = element_text(face = name_face))

plant_fig
ggsave("figures/networks/partners_per_plant_by_site.png", plant_fig, width = 11, height = 4, dpi = 300)


# 5. Which pollinators share plants? (one-mode projection, all sites) ------------------
# Two taxa are linked if they visited the same plant. The link weight is the total
# insects of both taxa on their shared plants (how much they share resources).
# Only taxa with 5+ insects, so the figure stays readable.
web  <- webs[["all sites"]]
web5 <- web[, colSums(web) >= 5]

visited <- (web5 > 0) * 1               # 1 = taxon visited that plant, 0 = not
shared  <- t(web5) %*% visited          # [i, j] = insects of taxon i on plants that taxon j also visited
shared  <- shared + t(shared)           # add taxon j's insects on the same plants
diag(shared) <- 0                       # a taxon isn't linked to itself
dimnames(shared) <- list(colnames(web5), colnames(web5))   # plain taxon names on rows and columns
shared

# 5a. Heatmap of shared resources, sorted so the biggest sharers are top-left
share_order <- names(sort(rowSums(shared), decreasing = TRUE))

share_long <- as.data.frame(as.table(shared)) %>%
  rename(taxon1 = Var1, taxon2 = Var2, insects = Freq) %>%
  filter(insects > 0) %>%
  mutate(taxon1 = factor(taxon1, levels = rev(share_order)),
         taxon2 = factor(taxon2, levels = share_order))

share_fig <- ggplot(share_long, aes(taxon2, taxon1, fill = insects)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       name = "Insects on\nshared plants") +
  labs(x = NULL, y = NULL) +
  coord_equal() +
  theme_report +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, face = name_face, size = 8),
        axis.text.y = element_text(face = name_face, size = 8),
        panel.grid  = element_blank(),
        legend.position = "right", legend.title = element_text(size = 10))

share_fig
ggsave("figures/networks/shared_plants_heatmap.png", share_fig, width = 9, height = 8, dpi = 300)

# 5b. Network drawing of the same thing: thicker line = more sharing,
#     bigger circle = more insects of that taxon; weaker half of links hidden
g <- graph_from_adjacency_matrix(shared, mode = "undirected", weighted = TRUE, diag = FALSE)
g <- delete_edges(g, E(g)[weight < median(E(g)$weight)])   # keep the stronger half of the links so the pattern shows
n_taxa      <- vcount(g)
label_angle <- -2 * pi * (0:(n_taxa - 1)) / n_taxa      # labels point outward around the circle

png("figures/networks/shared_plants_network.png", width = 2400, height = 2400, res = 200)
par(mar = c(2, 2, 2, 2))
plot(g,
     layout             = layout_in_circle(g),
     margin             = 0.25,                           # room around the circle for long names
     vertex.color       = taxon_cols[V(g)$name],
     vertex.size        = 3 + sqrt(colSums(web5)[V(g)$name]) / 2,
     vertex.frame.color = "white",
     vertex.label.font  = ifelse(use_italics, 3, 1),      # 3 = italics, 1 = plain
     vertex.label.cex   = 0.75,
     vertex.label.color = "black",
     vertex.label.dist  = 2.2,
     vertex.label.degree = label_angle,
     edge.width         = 0.3 + 8 * E(g)$weight / max(E(g)$weight),
     edge.color         = adjustcolor("grey40", alpha.f = 0.45))
legend("bottomleft", legend = names(group_cols), fill = group_cols, bty = "n", cex = 0.8)
dev.off()


# 6. Filter: a web for one insect group only (like the article's dropdown) -----------
focus_group <- "bee"            # change to "wasp", "butterfly", "moth" or "fly"

focus_web <- visits %>%
  filter(group == focus_group) %>%
  transmute(lower = plant, higher = taxon, webID = focus_group, freq = quantity) %>%
  as.data.frame() %>%
  frame2webs(type.out = "list")

png(paste0("figures/networks/web_", focus_group, "s_only.png"), width = 2000, height = 1600, res = 200)
plotweb(focus_web[[1]], sorting = "dec", horizontal = TRUE,
        higher_color = group_cols[focus_group], lower_color = "grey30",
        higher_italic = use_italics, lower_italic = use_italics,
        main = paste0(focus_group, "s only: ", sum(focus_web[[1]]), " insects"))
dev.off()


# 7. Network-level numbers ----------------------------------------------------------
network_table <- data.frame()

for (w in names(webs)) {
  web     <- webs[[w]]
  metrics <- networklevel(web, index = c("connectance", "H2", "weighted NODF",
                                         "interaction evenness"))
  network_table <- rbind(network_table,
                         data.frame(network     = w,
                                    insects     = sum(web),
                                    plants      = nrow(web),
                                    pollinators = ncol(web),
                                    links       = sum(web > 0),
                                    connectance = metrics["connectance"],
                                    H2          = metrics["H2"],
                                    nestedness  = metrics["weighted NODF"],
                                    evenness    = metrics["interaction evenness"]))
}

rownames(network_table) <- NULL
network_table
write.csv(network_table, "figures/networks/network_metrics.csv", row.names = FALSE)


# 8. Species-level numbers -----------------------------------------------------------
# degree           = number of partners
# species.strength = how much the other level depends on this species
# d                = how selective it is (0 = uses partners as they are available,
#                    1 = picks partners no one else uses)
plant_roles  <- data.frame()
insect_roles <- data.frame()

for (w in names(webs)) {
  web <- webs[[w]]
  
  p <- specieslevel(web, index = c("degree", "species strength", "d"), level = "lower")
  p$network <- w
  p$plant   <- rownames(p)
  p$insects <- rowSums(web)
  plant_roles <- rbind(plant_roles, p)
  
  i <- specieslevel(web, index = c("degree", "species strength", "d"), level = "higher")
  i$network <- w
  i$taxon   <- rownames(i)
  i$insects <- colSums(web)
  insect_roles <- rbind(insect_roles, i)
}

rownames(plant_roles)  <- NULL
rownames(insect_roles) <- NULL
plant_roles
insect_roles %>% filter(network == "all sites") %>% arrange(desc(insects))

write.csv(plant_roles,  "figures/networks/plant_roles.csv",  row.names = FALSE)
write.csv(insect_roles, "figures/networks/insect_roles.csv", row.names = FALSE)