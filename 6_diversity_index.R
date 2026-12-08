#############################
### 06 Diversity indices  ###
#############################
# Table 7. Shannon diversity and evenness of each site
# Needs pollinator_objects.RData (made by 1_data_cleanup.R)

# Packages ---------------------------------------------------------------------
library(tidyverse)
library(iNEXT)

load("pollinator_objects.RData")
dir.create("tables", showWarnings = FALSE)

# ===============================================================================
# Table 7. Shannon diversity and evenness of each site, at the same number of insects
# ===============================================================================
# richness   = number of taxa
# shannon_H  = Shannon index, H (natural log)
# evenness_J = Shannon equitability (Pielou's J) = H / ln(richness):
#              1 = every taxon equally common, near 0 = one taxon dominates
# All three are worked out as if each site had the same number of insects
# (the smallest site's total), so sites with more insects aren't favoured.
# Run once with gulf fritillaries and once without
# (with drop_gulf_fritillary = TRUE in 01, both versions are without them).


# insects of each taxon at each site (walks)
site_counts <- poll %>% count(site, sci_name, wt = quantity)

# a) gulf fritillaries included
counts_all <- split(site_counts$n, site_counts$site)          # one vector of counts per site
n_all      <- site_counts %>% count(site, wt = n) %>% pull(n) %>% min()   # smallest site
set.seed(1)                                                   # the CIs use random resampling
div_all    <- estimateD(counts_all, q = c(0, 1), datatype = "abundance",
                        base = "size", level = n_all)

# b) gulf fritillaries left out
site_counts_nogf <- site_counts %>% filter(sci_name != "Dione vanillae")
counts_nogf <- split(site_counts_nogf$n, site_counts_nogf$site)
n_nogf      <- site_counts_nogf %>% count(site, wt = n) %>% pull(n) %>% min()
set.seed(1)
div_nogf    <- estimateD(counts_nogf, q = c(0, 1), datatype = "abundance",
                         base = "size", level = n_nogf)

# c) one table
# estimateD gives richness (q = 0) and exp(H) (q = 1), so log(exp(H)) = H.
table_shannon <- bind_rows(div_all  %>% mutate(gulf_fritillary = "included"),
                           div_nogf %>% mutate(gulf_fritillary = "excluded")) %>%
  select(gulf_fritillary, site = Assemblage, insects_rarefied_to = m, coverage = SC,
         Order.q, qD, qD.LCL, qD.UCL) %>%
  pivot_wider(names_from = Order.q, values_from = c(qD, qD.LCL, qD.UCL)) %>%   # q = 0 and q = 1 side by side
  mutate(richness   = sprintf("%.1f (%.1f-%.1f)", qD_0, qD.LCL_0, qD.UCL_0),
         shannon_H  = sprintf("%.2f (%.2f-%.2f)", log(qD_1), log(qD.LCL_1), log(qD.UCL_1)),
         evenness_J = round(log(qD_1) / log(qD_0), 2),
         coverage   = round(coverage, 2)) %>%
  select(gulf_fritillary, site, insects_rarefied_to, coverage, richness, shannon_H, evenness_J)
table_shannon
write.csv(table_shannon, "tables/table7_shannon_diversity.csv", row.names = FALSE)

