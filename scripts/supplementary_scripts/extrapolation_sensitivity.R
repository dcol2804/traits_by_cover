
## How much do the results depend on area far from any plot?
# 1. Diagnostic: for each plot, how far is the area assigned to it (nearest plot of the same NVIS veg type,
#    as in "1_Infer coverage of each species.R")? Then, per species, what share of its cover comes from far area.
# 2. Sensitivity: recalculate species cover with each plot's area capped (by size, or by distance) and compare
#    rankings, the 10/50/90% groups and growth form shares with the main result.
# Distances are calculated on the NVIS raster aggregated to 1 km, and expressed as the fraction of each plot's
# assigned area in each distance band; these fractions are then applied to area_per_plot from script 1.
# Supplementary analysis: run any time after 2_Calculate percentiles.R; nothing in the main scripts depends on it.

library(terra)
library(FNN)
library(sf)
library(tidyverse)

dist_file = "cleaned plot data/plot_distance_bands.csv"
bands = c(0, 10, 50, 100, 250, Inf) # km

#### 1a. Distance from each 1 km cell to its assigned plot (slow, cached) ####
if (!file.exists(dist_file)) {
  r = rast("Veg_data/NVIS_V7_0_AUST_RASTERS_EXT_ALL/NVIS_V7_0_AUST_EXT.gdb", lyrs = 2)
  r1 = crop(r, c(-300000,2122100, -4350000, -1003900))
  levels(r1) = NULL
  r_km = aggregate(r1, fact = 10, fun = "modal", na.rm = TRUE)

  cells = as.data.frame(r_km, xy = TRUE, na.rm = TRUE)
  names(cells) = c("x", "y", "veg_type")

  plots = read_csv("cleaned plot data/plot_level_data.csv") %>%
    filter(!is.na(veg_type)) %>%
    distinct(unique_coordinates_no, decimalLongitude, decimalLatitude, veg_type)
  plots = plots %>% st_as_sf(coords = c("decimalLongitude", "decimalLatitude"), crs = 4283, remove = F) %>%
    st_transform(crs = crs(r1))
  plots = plots %>% cbind(st_coordinates(plots)) %>% st_drop_geometry()

  out = list()
  for (v in intersect(unique(cells$veg_type), unique(plots$veg_type))) {
    cv = cells[cells$veg_type == v, ]
    pv = plots[plots$veg_type == v, ]
    nn = get.knnx(pv[, c("X", "Y")], cv[, c("x", "y")], k = 1)
    out[[as.character(v)]] = tibble(unique_coordinates_no = pv$unique_coordinates_no[nn$nn.index[, 1]],
                                    veg_type = v,
                                    band = cut(nn$nn.dist[, 1]/1000, bands, right = FALSE))
  }

  dist_bands = bind_rows(out) %>% count(unique_coordinates_no, veg_type, band) %>%
    group_by(unique_coordinates_no, veg_type) %>% mutate(frac = n/sum(n)) %>% ungroup() %>%
    select(-n) %>% pivot_wider(names_from = band, values_from = frac, values_fill = 0)

  write_csv(dist_bands, dist_file)
}

dist_bands = read_csv(dist_file)
band_names = setdiff(names(dist_bands), c("unique_coordinates_no", "veg_type"))

#### 1b. Share of each species' cover coming from far area ####
df = read_csv("cleaned plot data/individual_species_data.csv",
              col_select = c(plotID, unique_coordinates_no, veg_group, veg_type, genus, species,
                             native_anywhere_in_aus, cover, growth_form, area_per_plot)) %>%
  filter(!veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings"), !is.na(veg_group), !is.na(area_per_plot)) %>%
  left_join(dist_bands, by = c("unique_coordinates_no", "veg_type")) %>%
  mutate(across(all_of(band_names), ~ replace_na(., 0)),
         within_50 = `[0,10)` + `[10,50)`,
         within_100 = within_50 + `[50,100)`,
         within_250 = within_100 + `[100,250)`,
         total_area_obs = replace_na(area_per_plot*cover/100, 0))

# Share of the mapped (non-cleared) area by distance to its plot
area_by_band = df %>% distinct(across(c(plotID, area_per_plot, all_of(band_names)))) %>%
  summarise(across(all_of(band_names), ~ sum(.*area_per_plot))) %>%
  pivot_longer(everything(), names_to = "distance_km", values_to = "area_km2") %>%
  mutate(percent_area = area_km2/sum(area_km2)*100)
area_by_band

sp = read_csv("cleaned plot data/species_percent_cover.csv") %>%
  select(rowid, growth_form, genus, species, native_anywhere_in_aus, total_cov, percent_total, n)

far_share = df %>% group_by(growth_form, genus, species, native_anywhere_in_aus) %>%
  summarise(total_cov = sum(total_area_obs),
            pct_cover_beyond_50km = sum(total_area_obs*(1 - within_50))/total_cov*100,
            pct_cover_beyond_100km = sum(total_area_obs*(1 - within_100))/total_cov*100,
            pct_cover_beyond_250km = sum(total_area_obs*(1 - within_250))/total_cov*100,
            .groups = "drop") %>%
  right_join(sp %>% select(-total_cov), by = c("growth_form", "genus", "species", "native_anywhere_in_aus")) %>%
  arrange(rowid) %>%
  mutate(prop_group = case_when(percent_total <10~ "0-10%",
                                percent_total >10& percent_total < 50~ "10-50%",
                                percent_total >50& percent_total < 90 ~"50-90%",
                                percent_total > 90 ~"90-100%"))

write_csv(far_share, "cleaned plot data/species_far_cover_share.csv")

far_share %>% group_by(prop_group) %>%
  summarise(species = n(),
            median_pct_beyond_100km = median(pct_cover_beyond_100km, na.rm = T),
            species_over_half_beyond_100km = sum(pct_cover_beyond_100km > 50, na.rm = T))

#### 2. Sensitivity: cap the area each plot represents ####
group_levels = c("0-10%", "10-50%", "50-90%", "90-100%")

summarise_scenario = function(area) {
  out = df %>% mutate(total_area_obs = replace_na(area*cover/100, 0)) %>%
    group_by(growth_form, genus, species, native_anywhere_in_aus) %>%
    summarise(total_cov = sum(total_area_obs), .groups = "drop") %>%
    arrange(desc(total_cov)) %>% mutate(rank = row_number(),
                                        percent_total = cumsum(total_cov)/sum(total_cov)*100,
                                        prop_group = case_when(percent_total <10~ "0-10%",
                                                               percent_total >10& percent_total < 50~ "10-50%",
                                                               percent_total >50& percent_total < 90 ~"50-90%",
                                                               percent_total > 90 ~"90-100%"))
  out
}

scenarios = list(
  "main result" = df$area_per_plot,
  "area capped at 10,000 km2" = pmin(df$area_per_plot, 10000),
  "area capped at 5,000 km2" = pmin(df$area_per_plot, 5000),
  "area capped at 1,000 km2" = pmin(df$area_per_plot, 1000),
  "only area within 250 km" = df$area_per_plot*df$within_250,
  "only area within 100 km" = df$area_per_plot*df$within_100,
  "only area within 50 km" = df$area_per_plot*df$within_50
)

# total area per scenario, using one row per plot
plot_rows = !duplicated(df$plotID)

res = imap(scenarios, function(area, name) summarise_scenario(area) %>% mutate(scenario = name))
base = res[["main result"]]

compare = imap_dfr(res, function(s, name) {
  m = base %>% select(species, genus, growth_form, native_anywhere_in_aus, rank_base = rank, group_base = prop_group) %>%
    left_join(s %>% select(species, genus, growth_form, native_anywhere_in_aus, rank, prop_group),
              by = c("species", "genus", "growth_form", "native_anywhere_in_aus"))
  top = function(k) length(intersect(m$species[m$rank_base <= k], m$species[m$rank <= k]))/k*100
  tibble(scenario = name,
         percent_area_kept = sum(scenarios[[name]][plot_rows])/sum(df$area_per_plot[plot_rows])*100,
         spearman_rank = cor(m$rank_base, m$rank, method = "spearman"),
         top10_overlap = top(10),
         top100_overlap = top(100),
         top1000_overlap = top(1000),
         same_group = mean(m$group_base == m$prop_group, na.rm = T)*100,
         n_0_10 = sum(s$prop_group == "0-10%", na.rm = T),
         n_10_50 = sum(s$prop_group == "10-50%", na.rm = T),
         n_50_90 = sum(s$prop_group == "50-90%", na.rm = T))
})
compare

# Growth form shares per group, recoded as in 4_Abundance_curve.R
gf_shares = imap_dfr(res, function(s, name) s %>%
                       mutate(growth_form = case_when(growth_form %in% c("climber_herbaceous", "fern") ~ "forb",
                                                      growth_form == "climber_woody" ~ "shrub",
                                                      growth_form %in% c("palmoid", "shrub tree") ~ "tree",
                                                      TRUE ~ growth_form)) %>%
                       filter(!is.na(growth_form), !is.na(prop_group)) %>%
                       group_by(prop_group, growth_form) %>% summarise(total = sum(total_cov), .groups = "drop") %>%
                       group_by(prop_group) %>% mutate(percent = total/sum(total)*100) %>% ungroup() %>%
                       mutate(scenario = name)) %>%
  select(-total) %>% pivot_wider(names_from = scenario, values_from = percent)
gf_shares

# Top 10 species under each scenario
top10 = map_dfc(res, ~ .x$species[1:10])
top10

write_csv(compare, "cleaned plot data/extrapolation_sensitivity_summary.csv")
write_csv(gf_shares, "cleaned plot data/extrapolation_sensitivity_growth_form.csv")
