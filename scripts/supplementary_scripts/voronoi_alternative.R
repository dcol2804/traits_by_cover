#############################################################
# Alternative estimate of species cover without NVIS (Figure S3 A and B)
# Each plot location is given the land area closest to it (Voronoi tiles), regardless of vegetation type.
# Uses the same plots and the same observations as the main analysis (scripts 1 and 2); only the area per plot differs.
# Run after scripts/2_Calculate percentiles.R
#############################################################

library(sf)
library(tidyverse)
library(deldir)
library(ozmaps)

excluded_veg = c("Unknown/no data", "Cleared, non-native vegetation, buildings")  # as in scripts 2-6

# One row per plot location (the cleaning keeps one survey per location)
plots = read_csv("cleaned plot data/plot_level_data.csv",
                 col_select = c(unique_coordinates_no, decimalLongitude, decimalLatitude), show_col_types = FALSE) %>%
  distinct(unique_coordinates_no, .keep_all = TRUE)
stopifnot(!any(duplicated(plots[, c("decimalLongitude", "decimalLatitude")])))

# Study area: mainland states east of Western Australia (Tasmania excluded), as in the main analysis
bbox = c(xmin = 129, xmax = 153.7, ymin = -39.3, ymax = -10.4)
plots = plots %>% filter(decimalLongitude > bbox["xmin"], decimalLongitude < bbox["xmax"],
                         decimalLatitude > bbox["ymin"], decimalLatitude < bbox["ymax"])
country = ozmap_data("country") %>% st_transform(4326) %>% st_make_valid()
country = st_crop(country, st_bbox(bbox, crs = st_crs(4326)))

# Voronoi tiles around every plot location, clipped to the coastline
vor = deldir(plots$decimalLongitude, plots$decimalLatitude, rw = unname(bbox))
tiles = tile.list(vor)
pt = sapply(tiles, function(t) t$ptNum)          # which plot each tile belongs to
polys = lapply(tiles, function(t) { xy = cbind(t$x, t$y); st_polygon(list(rbind(xy, xy[1, ]))) })
vor_sf = st_sf(unique_coordinates_no = plots$unique_coordinates_no[pt], geometry = st_sfc(polys, crs = 4326))

sf_use_s2(FALSE)                                  # planar clipping of tiles in lon/lat is fine for clipping
vor_clip = st_intersection(st_make_valid(vor_sf), st_geometry(country))
sf_use_s2(TRUE)
vor_clip$area_around_plot = as.numeric(st_area(vor_clip))/1e6   # km2 (geodesic)
area_v = vor_clip %>% st_drop_geometry() %>% group_by(unique_coordinates_no) %>%
  summarise(area_around_plot = sum(area_around_plot))
cat("Total land area in Voronoi tiles (km2):", round(sum(area_v$area_around_plot)), "\n")

write_csv(area_v, "Data standardisation/manual standardisation input files/plot_level_data_voronoi.csv")

################# Equivalent of scripts/2_Calculate percentiles.R ###############

# Same observations as the main analysis: assigned an NVIS area, outside Cleared / Unknown classes
obs = read_csv("cleaned plot data/individual_species_data.csv",
               col_select = c(unique_coordinates_no, veg_group, species, genus, growth_form, cover, area_per_plot),
               show_col_types = FALSE) %>%
  filter(!is.na(veg_group), !veg_group %in% excluded_veg, !is.na(area_per_plot)) %>%
  left_join(area_v, by = "unique_coordinates_no") %>%
  mutate(total_area_obs = area_around_plot*cover/100)
cat("Observations in the analysis set:", nrow(obs), "; without a Voronoi area:", sum(is.na(obs$area_around_plot)), "\n")

# ~550 coastal plots get no tile: their tiles lie outside the coarse ozmaps coastline (0.17% of NVIS land area).
# Species recorded only in those plots have no Voronoi cover and are left out of the Voronoi ranking.
rank_cover = function(d) d %>% filter(total_cov > 0) %>% arrange(desc(total_cov)) %>% rowid_to_column() %>%
  mutate(cov_log = log10(total_cov), cumsum = cumsum(replace_na(total_cov, 0)), percent_total = cumsum/max(cumsum)*100)

# Species (genus-level IDs excluded, as in the main analysis)
cov1_v = obs %>% filter(!is.na(species)) %>% group_by(species, growth_form) %>%
  summarise(total_cov = sum(total_area_obs, na.rm = TRUE), mean_interp = mean(area_around_plot, na.rm = TRUE), .groups = "drop") %>%
  rank_cover()
stopifnot(!any(duplicated(cov1_v$species)))

# Genera (all records, including genus-level IDs)
cov4_v = obs %>% group_by(genus) %>%
  summarise(total_cov = sum(total_area_obs, na.rm = TRUE), mean_interp = mean(area_around_plot, na.rm = TRUE), .groups = "drop") %>%
  rank_cover()

write_csv(cov1_v, "cleaned plot data/species_percent_cover_v.csv")
write_csv(cov4_v, "cleaned plot data/genus_percent_cover_v.csv")
