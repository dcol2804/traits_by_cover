## Numbers comparing the main (NVIS) and alternative (Voronoi) methods for inferring vegetation cover,
## and total cover vs herbarium record counts. Run after voronoi_alternative.R.
## Figure S3 itself is drawn in supplementary_figures.R.
library(tidyverse)

cover_group = function(pct) case_when(pct < 10 ~ "0-10%", pct < 50 ~ "10-50%", pct < 90 ~ "50-90%", TRUE ~ "90-100%")

cov_sp = read_csv("cleaned plot data/species_percent_cover.csv", show_col_types = FALSE)
cov_sp_v = read_csv("cleaned plot data/species_percent_cover_v.csv", show_col_types = FALSE)
avh = read_csv("Data standardisation/manual standardisation input files/occurrence_counts_AVH.csv", show_col_types = FALSE) %>%
  group_by(species_name) %>% summarise(count = max(count))

rankings = cov_sp %>% select(species, rank = rowid, cov_log, percent_total) %>% mutate(prop_group = cover_group(percent_total))
rank = rankings %>% left_join(cov_sp_v %>% select(species, rank_v = rowid, cov_log_v = cov_log), by = "species") %>%
  left_join(avh, by = c("species" = "species_name"))

# Numbers for the text (Methods 'Method checks' and Discussion caveats)
r = rank %>% filter(!is.na(rank_v)) %>% mutate(shift = abs(rank - rank_v))
fit = lm(cov_log_v ~ cov_log, data = r)
stats = tibble(
  item = c("Species in both methods", "Species missing from the Voronoi ranking",
           "Spearman rho, ranks (all species)", "Spearman rho, ranks (species making up 90% of cover)",
           "Pearson r, log10 cover", "Residual SE of log10 Voronoi cover on log10 NVIS cover",
           "Median rank change (all species)", "Median rank change (species making up 90% of cover)",
           "Species changing rank by > 2000 places", "  of which in the species making up 90% of cover",
           "Largest rank change", "Top 7 species (10%) also top 7 with Voronoi", "Overlap of the 50% lists (NVIS 127)",
           "Spearman rho, total cover vs AVH record count (Fig S3 C)"),
  value = c(nrow(r), sum(is.na(rank$rank_v)),
            round(cor(r$rank, r$rank_v, method = "spearman"), 3),
            round(with(filter(r, percent_total < 90), cor(rank, rank_v, method = "spearman")), 3),
            round(cor(r$cov_log, r$cov_log_v), 3), round(summary(fit)$sigma, 3),
            median(r$shift), median(r$shift[r$percent_total < 90]),
            sum(r$shift > 2000), sum(r$shift > 2000 & r$percent_total < 90),
            max(r$shift), sum(r$rank <= 7 & r$rank_v <= 7),
            length(intersect(cov_sp$species[cov_sp$percent_total < 50], cov_sp_v$species[cov_sp_v$percent_total < 50])),
            round(cor(rank$cov_log, log10(rank$count), method = "spearman", use = "complete.obs"), 2)) %>% as.character()
)
stats = bind_rows(stats, tibble(item = "Species making up 50% of cover with Voronoi", value = as.character(sum(cov_sp_v$percent_total < 50))),
                  tibble(item = "Species making up 90% of cover with Voronoi", value = as.character(sum(cov_sp_v$percent_total < 90))))
write_csv(stats, "figures/manuscript_numbers/Figure_S3_stats.csv")
print(stats, n = Inf)
