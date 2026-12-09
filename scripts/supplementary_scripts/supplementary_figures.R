## Supplementary Figures S1-S5, all from the current analysis outputs.
# Saves figures/Figure S1.png ... figures/Figure S5.png (names match "Supp figures and tables.docx").
#
# Needs (run these first):
#   scripts 1 and 2                     -> cleaned plot data/individual_species_data.csv, species_percent_cover.csv
#   supplementary_scripts/voronoi_alternative.R -> cleaned plot data/species_percent_cover_v.csv (Figure S3)
#   Data standardisation/manual standardisation input files/occurrence_counts_AVH.csv (Figure S3 C)
#
# All figures use the analysis set used in the main text: observations with an assigned land area,
# excluding the NVIS classes 'Cleared, non-native vegetation, buildings' and 'Unknown/no data'.

library(tidyverse)
library(cowplot)
library(terra)
library(sf)
library(ozmaps)
library(grid)

out_dir = "figures"
excluded_veg = c("Unknown/no data", "Cleared, non-native vegetation, buildings")

# Growth form grouping and colours used in Figure 2 (scripts 4 and 6)
gf_group = function(gf) case_when(gf %in% c("climber_herbaceous", "fern", "herb") ~ "forb",
                                  gf == "climber_woody" ~ "shrub",
                                  gf %in% c("palmoid", "shrub tree") ~ "tree",
                                  TRUE ~ gf)
gf_levels = c("forb", "graminoid", "shrub", "tree")
gf_cols = c(forb = "darkgreen", graminoid = "#a13d2d", shrub = "orange", tree = "navy")

cover_group = function(pct) case_when(pct < 10 ~ "0-10%", pct < 50 ~ "10-50%", pct < 90 ~ "50-90%", TRUE ~ "90-100%")

fmt = function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)

########################################################################################
# Data (individual_species_data.csv is large, so read only the columns needed)
########################################################################################

obs = read_csv("cleaned plot data/individual_species_data.csv",
               col_select = c(HAVPlotDataSource, plotID, decimalLongitude, decimalLatitude, unique_coordinates_no,
                              veg_group, veg_subgroup, species, growth_form, cover, total_plot_cover, area_per_plot),
               show_col_types = FALSE) %>%
  filter(!is.na(veg_group), !is.na(area_per_plot), !veg_group %in% excluded_veg) %>%
  mutate(area_obs = area_per_plot*cover/100,
         gf = factor(gf_group(growth_form), levels = gf_levels))

########################################################################################
# Figure S1 - growth form share of vegetation cover in four example vegetation subgroups
########################################################################################

s1_subgroups = c("Warm Temperate Rainforest", "Saltbush and/or Bluebush shrublands", "Hummock grasslands",
                 "Eucalyptus tall open forest with a fine-leaved shrubby understorey")

s1 = obs %>% filter(veg_subgroup %in% s1_subgroups, !is.na(gf)) %>%
  group_by(veg_subgroup, gf) %>% summarise(cov = sum(area_obs, na.rm = TRUE), .groups = "drop") %>%
  group_by(veg_subgroup) %>% mutate(props = cov/sum(cov)*100) %>% ungroup() %>%
  mutate(veg_subgroup = factor(veg_subgroup, levels = rev(s1_subgroups)))

fig_s1 = ggplot(s1, aes(x = veg_subgroup, y = props, fill = gf)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = round(props, 0)), position = position_stack(vjust = 0.5, reverse = TRUE), colour = "white") +
  theme_classic(base_size = 11) +
  scale_fill_manual(values = gf_cols) +
  labs(x = "", y = "Percent of cover per group", fill = "Growth form") +
  theme(legend.position = "bottom") +
  coord_flip()

ggsave(file.path(out_dir, "Figure S1.png"), fig_s1, width = 11, height = 6.5, dpi = 300, bg = "white")

########################################################################################
# Figure S2 - NVIS Major Vegetation Group map of the study area (same crop as script 1)
########################################################################################

r_veg = rast("Veg_data/NVIS_V7_0_AUST_RASTERS_EXT_ALL/NVIS_V7_0_AUST_EXT.gdb", lyrs = 1)
r_veg = crop(r_veg, c(-300000, 2122100, -4350000, -1003900))

veg_colors = c(
  # Forests/Woodlands (Greens)
  "1" = "#00441b", "2" = "#006d2c", "3" = "#238b45", "4" = "#41ab5d", "5" = "#74c476",
  "6" = "#a1d99b", "7" = "#c7e9c0", "8" = "#e5f5e0", "9" = "#f7fcf5", "10" = "#d9f0a3",
  "11" = "#addd8e", "12" = "#66bd63", "13" = "#1a9850", "30" = "#00441b", "31" = "#00441b", "32" = "#00441b",
  # Shrublands (Oranges/Browns)
  "14" = "#8c510a", "15" = "#bf812d", "16" = "#dfc27d", "17" = "#d8b365", "18" = "#f6e8c3", "22" = "#8c510a",
  # Grasslands (Yellows/Light Greens)
  "19" = "#fee391", "20" = "#fec44f", "21" = "#fed976",
  # Deficient/Other/Cleared (Greys/Purples/Blues)
  "24" = "#7570b3", "25" = "#666666", "26" = "#999999", "27" = "#bdbdbd", "28" = "#d9d9d9", "29" = "#525252", "99" = "#252525"
)

# wide enough that the longest legend labels are not cut off
png(file.path(out_dir, "Figure S2.png"), width = 14, height = 8, units = "in", res = 300)
plot(r_veg, col = veg_colors)
dev.off()

########################################################################################
# Figure S3 - main (NVIS) vs Voronoi method, and cover vs AVH record count
# (the numbers quoted in the text are in correlation voronoi main results.R)
########################################################################################

group_cols = c("0-10%" = "red", "10-50%" = "green3", "50-90%" = "cyan3", "90-100%" = "purple")

cov_sp = read_csv("cleaned plot data/species_percent_cover.csv", show_col_types = FALSE)
cov_sp_v = read_csv("cleaned plot data/species_percent_cover_v.csv", show_col_types = FALSE)
avh = read_csv("Data standardisation/manual standardisation input files/occurrence_counts_AVH.csv", show_col_types = FALSE) %>%
  group_by(species_name) %>% summarise(count = max(count))

rank = cov_sp %>% select(species, rank = rowid, cov_log, percent_total) %>% mutate(prop_group = cover_group(percent_total)) %>%
  left_join(cov_sp_v %>% select(species, rank_v = rowid, cov_log_v = cov_log), by = "species") %>%
  left_join(avh, by = c("species" = "species_name"))

s3_a = ggplot(rank, aes(rank, rank_v, colour = prop_group)) + geom_point(size = 0.6) + theme_bw() +
  geom_abline(linetype = 2) +   # 1:1 line
  scale_x_reverse() + scale_y_reverse() + scale_colour_manual(values = group_cols) +
  xlab("Species ranking") + ylab("Species ranking using Voronoi method") + theme(legend.position = "none")

s3_b = ggplot(rank, aes(cov_log, cov_log_v, colour = prop_group)) + geom_point(size = 0.6) + theme_bw() +
  geom_abline(linetype = 2) +   # 1:1 line
  scale_colour_manual(values = group_cols) +
  xlab("Log10 total cover area (km2)") + ylab("Log10 total cover area (km2)\nusing Voronoi method") + theme(legend.position = "none")

s3_c = ggplot(rank %>% filter(!is.na(count)), aes(x = cov_log, y = log10(count), colour = prop_group)) + geom_point(size = 0.6) +
  theme_bw() + scale_colour_manual(values = group_cols) +
  labs(x = "Log10 total cover area (km2)", y = "Log10 occurrence record count\nin the AVH", colour = "Cover rank group")

fig_s3 = plot_grid(plot_grid(s3_a, s3_b, labels = c("A", "B"), nrow = 1),
                   plot_grid(s3_c, labels = "C"),
                   ncol = 1, rel_heights = c(1.5, 1))

ggsave(file.path(out_dir, "Figure S3.png"), fig_s3, width = 10, height = 9, dpi = 300, bg = "white")

########################################################################################
# Figure S4 - species abundance curves for four example vegetation subgroups
# "n dominants" = species whose cumulative cover is < 90%, the definition used in the main text
# (these values are also checked in 6_Manuscript_numbers.R, section 7)
########################################################################################

s4_subgroups = c("Hummock grasslands", "Mitchell grass (Astrebla) tussock grasslands",
                 "Melaleuca open woodlands", "Warm Temperate Rainforest")

# land area of each subgroup, counted once per plot location
s4_land = obs %>% filter(veg_subgroup %in% s4_subgroups) %>% distinct(veg_subgroup, unique_coordinates_no, area_per_plot) %>%
  group_by(veg_subgroup) %>% summarise(land_km2 = sum(area_per_plot))

s4 = obs %>% filter(veg_subgroup %in% s4_subgroups, !is.na(species)) %>%
  group_by(veg_subgroup, species) %>%
  summarise(total_cov = sum(area_obs, na.rm = TRUE), gf = first(gf), .groups = "drop") %>%
  filter(total_cov > 0) %>%
  group_by(veg_subgroup) %>% arrange(desc(total_cov), .by_group = TRUE) %>%
  mutate(rank = row_number(), percent_total = cumsum(total_cov)/sum(total_cov)*100) %>% ungroup()

s4_labels = s4 %>% group_by(veg_subgroup) %>%
  summarise(veg_km2 = sum(total_cov), n = n(), dominants = sum(percent_total < 90)) %>%
  left_join(s4_land, by = "veg_subgroup") %>%
  mutate(label = paste0(veg_subgroup,
                        "\nLand area: ", fmt(land_km2), " km2",
                        "\nVegetation cover: ", fmt(veg_km2), " km2",
                        "\nn: ", fmt(n),
                        "\nn dominants: ", dominants,
                        "\nproportion of dominants: ", round(dominants/n*100), "%"))
print(s4_labels %>% select(-label))

s4_panel = function(m) {
  ggplot(s4 %>% filter(veg_subgroup == m), aes(rank, log10(total_cov), colour = gf)) +
    geom_point(alpha = 0.4, size = 2.5) +
    annotate("text", x = Inf, y = Inf, hjust = 1.02, vjust = 1.1, size = 3.3, fontface = "italic",
             label = s4_labels$label[s4_labels$veg_subgroup == m]) +
    scale_colour_manual(values = gf_cols, na.value = "grey60", drop = FALSE) +
    labs(x = "Species rank", y = "Log10 cover area (km2)", colour = "Growth form") +
    theme_classic(base_size = 11) +
    theme(legend.position = "none")
}

s4_legend = get_legend(s4_panel(s4_subgroups[1]) +
                         theme(legend.position = "right", legend.title = element_text(size = 15),
                               legend.text = element_text(size = 13), legend.key.size = unit(0.9, "cm")) +
                         guides(colour = guide_legend(override.aes = list(alpha = 1, size = 6))))

fig_s4 = plot_grid(plot_grid(plotlist = lapply(s4_subgroups, s4_panel), ncol = 2),
                   s4_legend, nrow = 1, rel_widths = c(1, 0.15))

ggsave(file.path(out_dir, "Figure S4.png"), fig_s4, width = 12, height = 8, dpi = 300, bg = "white")

########################################################################################
# Figure S5 - attributes of the plots used in the analysis (random sample of 10,000 plot locations)
########################################################################################

source_short = function(x) case_when(str_starts(x, "AEKOS") ~ "AEKOS",
                                     str_starts(x, "BioNet") | x == "Rob Kooyman" ~ "BioNet",
                                     str_starts(x, "CORVEG") ~ "CORVEG",
                                     str_starts(x, "Vegetation Site Database") ~ "VSD-NT",
                                     str_starts(x, "Victorian Biodiversity Atlas") ~ "VBA",
                                     TRUE ~ x)

dom_gf = function(gf) case_when(gf %in% c("graminoid", "climber_herbaceous", "fern", "herb") ~ "herb dominated",
                                gf %in% c("climber_woody", "palmoid", "shrub") ~ "shrub dominated",
                                gf %in% c("shrub tree", "tree") ~ "tree dominated")

veg_simple = read_csv("Data standardisation/manual standardisation input files/veg_group_simplified_index.csv", show_col_types = FALSE)

# one row per plot location; dominant growth form = growth form of the record with the highest cover
plots_s5 = obs %>% filter(total_plot_cover > 0) %>%
  arrange(unique_coordinates_no, desc(cover)) %>%
  group_by(unique_coordinates_no) %>%
  summarise(decimalLongitude = first(decimalLongitude), decimalLatitude = first(decimalLatitude),
            veg_group = first(veg_group), HAVPlotDataSource = first(HAVPlotDataSource),
            area_per_plot = first(area_per_plot), total_plot_cover = first(total_plot_cover),
            dominant_growth_form = dom_gf(first(growth_form)), .groups = "drop") %>%
  left_join(veg_simple, by = "veg_group") %>%
  mutate(simple_source = source_short(HAVPlotDataSource),
         total_plot_cover = pmin(total_plot_cover, 100))

# numbers for the Figure S5 caption ("a random sample of 10,000 plots of the ... plots in the analysis")
cat("Figure S5: plotIDs in the analysis =", fmt(n_distinct(obs$plotID)),
    "; plot locations =", fmt(nrow(plots_s5)), "\n")

set.seed(1)
plots_s5 = plots_s5 %>% slice_sample(n = 10000)

oz = as.data.frame(st_coordinates(ozmap_data("country")$geometry)) %>% filter(X > 128, X < 153.7, Y > -38.8, Y < -10.4)
base_map = ggplot(oz, aes(x = X, y = Y, group = L2)) +
  geom_polygon(color = "black", fill = "white") +
  coord_quickmap() +
  theme_void() +
  theme(legend.position = "left", plot.margin = margin(0, 0, 0, 12))  # left margin keeps the legend titles off the edge

pts = aes(x = decimalLongitude, y = decimalLatitude, size = area_per_plot, group = NULL)

map_a = base_map +
  geom_point(data = plots_s5, mapping = modifyList(pts, aes(fill = simple_source)), shape = 21) +
  guides(size = "none") + labs(fill = "HAVplot data source")

map_b = base_map +
  geom_point(data = plots_s5 %>% filter(!is.na(dominant_growth_form)),
             mapping = modifyList(pts, aes(fill = dominant_growth_form)), shape = 21, alpha = 0.2) +
  guides(size = "none", fill = guide_legend(override.aes = list(alpha = 1, size = 3))) + labs(fill = "Growth form")

map_c = base_map +
  geom_point(data = plots_s5, mapping = modifyList(pts, aes(colour = total_plot_cover)), shape = 19) +
  guides(size = "none") + labs(colour = "Total plot cover (%)")

map_d = base_map +
  geom_point(data = plots_s5 %>% filter(!is.na(veg_group_simplified), veg_group_simplified != "Aquatic"),
             mapping = modifyList(pts, aes(colour = veg_group_simplified)), shape = 19, alpha = 0.4) +
  guides(size = "none", colour = guide_legend(override.aes = list(alpha = 1, size = 3))) + labs(colour = "Vegetation")

fig_s5 = plot_grid(map_a, map_b, map_c, map_d, labels = c("A", "B", "C", "D"), ncol = 2)

ggsave(file.path(out_dir, "Figure S5.png"), fig_s5, width = 10, height = 9, dpi = 300, bg = "white")
