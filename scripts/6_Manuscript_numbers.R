
## Every number quoted in the manuscript text, and Supplementary Tables S1-S4, from ONE run.
# Reads only the outputs of the spatial step (script 1) and script 2, so it can be re-run
# whenever those change without repeating the spatial calculations.
# Outputs go to figures/manuscript_numbers/
#   key_numbers.csv            - each number quoted in the text, with the value currently in the manuscript
#   Table_S1_plot_filtering.csv
#   Table_S2_MVG_coverage.csv
#   Table_S3_growth_form_dominance.csv
#   Table_S4_AVH_counts.csv
#   Supplementary_tables_S1-S4.docx
#
# Definition used throughout: "the species making up X% of cover" = species whose cumulative cover is < X%,
# ranked from most to least cover. This is the definition used by Figure 2, Table 1 and Supplementary Data 1.

library(tidyverse)

out_dir = "figures/manuscript_numbers"
dir.create(out_dir, showWarnings = FALSE)

excluded_veg = c("Unknown/no data", "Cleared, non-native vegetation, buildings")
pct_levels = seq(10, 90, 10)

# Growth form grouping used in Figure 2 (scripts 3 and 4). Note woody climbers go to shrubs here.
gf_group = function(gf) case_when(gf %in% c("climber_herbaceous", "fern", "herb") ~ "forb",
                                  gf == "climber_woody" ~ "shrub",
                                  gf %in% c("palmoid", "shrub tree") ~ "tree",
                                  TRUE ~ gf)

cover_group = function(pct) case_when(pct < 10 ~ "0-10%",
                                      pct < 50 ~ "10-50%",
                                      pct < 90 ~ "50-90%",
                                      TRUE ~ "90-100%")

# number of species (ranked by decreasing cover) whose cumulative share of cover is below each level
n_below = function(cov, levels = pct_levels) {
  cum = cumsum(sort(cov, decreasing = TRUE))/sum(cov)*100
  sapply(levels, function(p) sum(cum < p))
}

key = list()
add = function(item, value, manuscript = NA, where = NA) {
  key[[length(key) + 1]] <<- tibble(item = item, value = as.character(value), manuscript_value = as.character(manuscript), where_in_text = where)
}
fmt = function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, scientific = FALSE, trim = TRUE)

########################################################################################
# 1. Read data
########################################################################################

plots = read_csv("cleaned plot data/plot_level_data.csv",
                 col_select = c(plotID, unique_coordinates_no, HAVPlotDataSource, veg_group, veg_subgroup, veg_type, area_per_plot),
                 show_col_types = FALSE)

obs = read_csv("cleaned plot data/individual_species_data.csv",
               col_select = c(plotID, unique_coordinates_no, veg_group, veg_subgroup, species, genus, growth_form, cover, total_plot_cover, area_per_plot),
               show_col_types = FALSE)

sp = read_csv("cleaned plot data/species_percent_cover.csv", show_col_types = FALSE) %>%
  mutate(gf = gf_group(growth_form), prop_group = cover_group(percent_total))
gen = read_csv("cleaned plot data/genus_percent_cover.csv", show_col_types = FALSE)

filtering = read_csv("figures/plot_filtering_table.csv", show_col_types = FALSE)
raw_plots = read_csv("Data standardisation/raw HAVplot data/plot.csv", col_select = plotID, show_col_types = FALSE)

# Analysis set: observations with an assigned area, outside Cleared / Unknown NVIS classes (as in scripts 2-4)
obs_area = obs %>% filter(!is.na(veg_group), !is.na(area_per_plot))
obs_final = obs_area %>% filter(!veg_group %in% excluded_veg) %>% mutate(area_obs = area_per_plot*cover/100)

# Check this reproduces script 2
stopifnot(isTRUE(all.equal(sum(obs_final$area_obs[!is.na(obs_final$species)], na.rm = TRUE), sum(sp$total_cov))))

# one row per plot location with its assigned land area
plot_area = plots %>% filter(!is.na(area_per_plot)) %>% distinct(unique_coordinates_no, veg_group, veg_subgroup, area_per_plot)
stopifnot(!any(duplicated(plot_area$unique_coordinates_no)))

########################################################################################
# 2. Table S1 - plot filtering, extended to the final analysis set
########################################################################################

n_sp = function(x) n_distinct(x[!is.na(x)])

table_s1 = bind_rows(
  tibble(step = "All plots in HAVplot", species_count = NA_integer_, plot_count = n_distinct(raw_plots$plotID)),
  filtering %>% transmute(step = property, species_count = as.integer(species_count), plot_count = as.integer(plot_count)),
  tibble(step = "Assigned land area from NVIS (nearest plot in the same vegetation subgroup)",
         species_count = n_sp(obs_area$species), plot_count = n_distinct(obs_area$plotID)),
  tibble(step = "Excluding plots in 'Cleared, non-native vegetation, buildings' and 'Unknown/no data' (final analysis set)",
         species_count = n_sp(obs_final$species), plot_count = n_distinct(obs_final$plotID))
) %>% mutate(plots_removed = lag(plot_count) - plot_count,
             # the cleaning script counts unique taxon names (incl. genus-level and infraspecific names) up to the
             # 'Remove questionable plots' step, and accepted species from 'After 1980' onwards
             species_count_basis = c(NA, rep("unique taxon names", 6), rep("accepted species", n() - 7)),
             step = str_replace(step, "^without an NVIS", "Without an NVIS"),
             step = str_replace(step, "^Area < 20000( m2)?$", "Plot area < 20,000 m² (2 ha)"),
             step = str_replace(step, "^Remove questionable plots$", "Remove plots with implausibly high cover (manual check)"))

write_csv(table_s1, file.path(out_dir, "Table_S1_plot_filtering.csv"), na = "")

# Table S1 image for the supplementary file (replaces the old hand-made figures/Table S1.png)
library(gt)
table_s1_gt = table_s1 %>% select(step, species_count, plot_count) %>%
  gt() %>%
  cols_label(step = "Filtering step", species_count = "Species count", plot_count = "Plot count") %>%
  fmt_integer(columns = c(species_count, plot_count)) %>%
  sub_missing(columns = species_count, missing_text = "") %>%
  cols_width(step ~ px(430), species_count ~ px(110), plot_count ~ px(100)) %>%
  cols_align(align = "left", columns = step) %>%
  cols_align(align = "center", columns = c(species_count, plot_count)) %>%
  tab_style(cell_text(weight = "bold"), cells_column_labels()) %>%
  tab_options(data_row.padding = px(4), table.font.size = px(14)) %>%
  opt_table_font(font = "Arial")
gtsave(table_s1_gt, "figures/Table S1.png", vwidth = 800)

n_plots_final = n_distinct(obs_final$plotID)
n_plots_excl = n_distinct(obs_area$plotID[obs_area$veg_group %in% excluded_veg])
n_species = nrow(sp)

add("Plots in HAVplot (all)", fmt(n_distinct(raw_plots$plotID)), "205,084", "Methods, HAVplot database")
add("Plots after cleaning (Table S1 'Within study area')", fmt(filtering$plot_count[nrow(filtering)]), "96,695 (text) / 96,691 (Table S1)", "Methods, Data cleaning, last sentence")
add("Plots located in Cleared/Unknown classes (removed)", fmt(n_plots_excl), "19,011", "Methods, Inferring species cover, para 2")
add("Plots contributing cover (final analysis set)", fmt(n_plots_final), "~100,000 (abstract), ~95,000 (Method validation), 98,588 (Fig S5)", "Abstract; Methods; Fig S5 caption")
add("Plots removed in total (HAVplot -> final)", fmt(n_distinct(raw_plots$plotID) - n_plots_final), "~105,000", "Methods, Inferring species cover, para 2")
add("Species in final analysis", fmt(n_species), "11,251 (text) / 11,249 (Tables S3, S4)", "Abstract; Methods; Results; Tables S3, S4")
add("Cover observations in final analysis (species + genus level)", fmt(nrow(obs_final)), "2,666,159", "Methods, Inferring species cover, para 3")
add("  of which identified only to genus (in genus totals, not species totals)", fmt(sum(is.na(obs_final$species))), "85,038", "Methods, Inferring species cover, para 3")

# Different plotIDs at identical coordinates share one unique_coordinates_no, and each receives the full land area
# of that location (only repeat visits to the SAME plotID were condensed in cleaning).
loc = obs_final %>% distinct(unique_coordinates_no, plotID) %>% add_count(unique_coordinates_no, name = "n_plotIDs")
shared_area = obs_final %>% semi_join(loc %>% filter(n_plotIDs > 1), by = "unique_coordinates_no")
add("Plot locations (unique coordinates) in final analysis", fmt(n_distinct(loc$unique_coordinates_no)), NA, "Methods, Data cleaning")
add("Locations shared by >1 plotID / plotIDs involved", paste(fmt(n_distinct(loc$unique_coordinates_no[loc$n_plotIDs > 1])), "/", fmt(sum(loc$n_plotIDs > 1))),
    "'In the few cases where plots shared the same coordinates... most recent retained'", "Methods, Data cleaning")
add("% of total cover from plots at shared locations", fmt(sum(shared_area$area_obs, na.rm = TRUE)/sum(obs_final$area_obs, na.rm = TRUE)*100, 1), NA, "Methods, Data cleaning")

########################################################################################
# 3. Land area and vegetation cover (Methods) and Table S2
########################################################################################

land_total = sum(plot_area$area_per_plot)
land_excl = sum(plot_area$area_per_plot[plot_area$veg_group %in% excluded_veg])
land_final = land_total - land_excl
veg_final = sum(sp$total_cov)

add("Total land area assigned to plots (km2)", fmt(land_total), "5,036,725", "Methods, Inferring species cover, para 2")
add("Land area removed, Cleared/Unknown (km2)", fmt(land_excl), "869,191", "Methods, Inferring species cover, para 2")
add("Land area removed (%)", fmt(land_excl/land_total*100, 1), "~15%", "Methods, Inferring species cover, para 2")
add("Final land area (km2)", fmt(land_final), "4,167,533", "Methods; Abstract (~4 million)")
add("Final land area (% of original)", fmt(land_final/land_total*100, 1), "83%", "Methods, Inferring species cover, para 2")
veg_all = sum(obs_final$area_obs, na.rm = TRUE)
add("Total vegetation cover, all records (km2)", fmt(veg_all), "2,381,494", "Methods, Inferring species cover, para 3")
add("Mean vegetation cover (all records / land area, %)", fmt(veg_all/land_final*100, 1), "57%", "Methods, Inferring species cover, para 3")
add("Vegetation cover of species-level records (km2; denominator for species cumulative %)", fmt(veg_final), "2,289,533", "Methods, Inferring species cover, para 3")
add("Plots whose summed species cover > 100% (%)",
    fmt(mean(distinct(obs_final, plotID, total_plot_cover)$total_plot_cover > 100, na.rm = TRUE)*100, 1), NA, "Methods, Inferring species cover, para 3 (optional)")

veg_by_mvg = obs_area %>% mutate(area_obs = area_per_plot*cover/100) %>% group_by(veg_group) %>% summarise(veg_cover_km2 = sum(area_obs, na.rm = TRUE))

# n_plots counts plotIDs so it matches Table S1; land area is summed once per plot location
plots_by_mvg = obs_area %>% distinct(plotID, veg_group) %>% count(veg_group, name = "n_plots")

table_s2 = plot_area %>% group_by(veg_group) %>%
  summarise(land_area_km2 = sum(area_per_plot), median_area_per_plot_km2 = median(area_per_plot)) %>%
  left_join(plots_by_mvg, by = "veg_group") %>%
  left_join(veg_by_mvg, by = "veg_group") %>%
  mutate(excluded = veg_group %in% excluded_veg,
         pct_of_land_area = land_area_km2/sum(land_area_km2)*100,
         veg_cover_pct_of_land = veg_cover_km2/land_area_km2*100,
         pct_of_final_veg_cover = ifelse(excluded, NA, veg_cover_km2/sum(veg_cover_km2[!excluded])*100)) %>%
  arrange(excluded, veg_group)

totals = bind_rows(
  table_s2 %>% summarise(veg_group = "Total (all classes)", land_area_km2 = sum(land_area_km2), n_plots = sum(n_plots), veg_cover_km2 = sum(veg_cover_km2), pct_of_land_area = 100),
  table_s2 %>% filter(!excluded) %>% summarise(veg_group = "Total used in analysis (excluding Cleared and Unknown)", land_area_km2 = sum(land_area_km2), n_plots = sum(n_plots),
                                               veg_cover_km2 = sum(veg_cover_km2), pct_of_land_area = sum(pct_of_land_area), pct_of_final_veg_cover = 100)
) %>% mutate(veg_cover_pct_of_land = veg_cover_km2/land_area_km2*100)

table_s2 = bind_rows(table_s2, totals) %>%
  mutate(across(c(land_area_km2, veg_cover_km2), ~ round(.x, 0)), across(c(median_area_per_plot_km2, pct_of_land_area, veg_cover_pct_of_land, pct_of_final_veg_cover), ~ round(.x, 1))) %>%
  select(veg_group, excluded, land_area_km2, pct_of_land_area, n_plots, median_area_per_plot_km2, veg_cover_km2, veg_cover_pct_of_land, pct_of_final_veg_cover)

# The MVG cover totals include genus-level records, so they sum to the all-records total (veg_all), not the species-level total
stopifnot(isTRUE(all.equal(table_s2$veg_cover_km2[table_s2$veg_group == "Total used in analysis (excluding Cleared and Unknown)"], round(veg_all), tolerance = 1e-6)))
write_csv(table_s2, file.path(out_dir, "Table_S2_MVG_coverage.csv"), na = "")

########################################################################################
# 4. Abundance distribution numbers (Abstract, Results, Discussion, Table 1, Figure 2)
########################################################################################

n_sp_lvl = n_below(sp$total_cov, c(10, 50, 90))
n_gen_lvl = n_below(gen$total_cov, c(10, 50, 90))

add("Species making up 10% of cover (Table 1)", n_sp_lvl[1], "7", "Results para 1; Table 1 caption; Discussion para 1")
add("Cumulative % of cover of those species", fmt(sp$percent_total[n_sp_lvl[1]], 1), "10%", "Table 1 caption ('summing to 10%')")
add("Species making up 50% of cover", n_sp_lvl[2], "132", "Abstract; Results paras 1, 2, 4; Discussion; Table 3 caption")
add("  as % of species", fmt(n_sp_lvl[2]/n_species*100, 2), "~1% / 1.2%", "Abstract; Results para 1; Discussion")
add("Species making up 90% of cover (= rows in Supplementary Data 1)", fmt(n_sp_lvl[3]), "1,390", "Abstract; Results para 2; Table 1 caption; Discussion")
add("  as % of species", fmt(n_sp_lvl[3]/n_species*100, 1), "~10%", "Abstract")
add("Genera in total", fmt(nrow(gen)), NA, NA)
add("Genera making up 50% of cover", n_gen_lvl[2], "16", "Abstract; Results para 3; Table 2")
add("Genera making up 90% of cover", n_gen_lvl[3], "223", "Abstract")
add("  as % of genera (90%)", fmt(n_gen_lvl[3]/nrow(gen)*100, 1), "~10%", "Abstract")

# how many of the least common species add up to the cover of the top 7
top7 = sum(sort(sp$total_cov, decreasing = TRUE)[1:n_sp_lvl[1]])
n_rare_equal = sum(cumsum(sort(sp$total_cov)) <= top7)
add("Least common species with the same total cover as the top species (top 10%)", fmt(n_rare_equal), ">9,000", "Results para 1; Discussion para 1; Fig 2 caption")
add("Growth forms of the top species", paste(sp$gf[1:n_sp_lvl[1]], collapse = ", "), "six grasses, one tree", "Results para 1; Discussion para 1")

# Growth form medians and ANOVA (Results para 1)
gf_tab = sp %>% filter(!is.na(gf)) %>% group_by(gf) %>% summarise(n = n(), median_km2 = median(total_cov))
for (i in seq_len(nrow(gf_tab))) add(paste0("Median cover area per species, ", gf_tab$gf[i], " (km2)"), fmt(gf_tab$median_km2[i], 1),
                                     c(forb = "2.5", graminoid = "14.6", shrub = "4.0", tree = "12.9")[gf_tab$gf[i]], "Results para 1; Discussion")
add("Species without a growth form", sum(is.na(sp$gf)), NA, "Table S3 footnote")
aov1 = aov(log10(total_cov) ~ gf, data = sp %>% filter(!is.na(gf)))
s = summary(aov1)[[1]]
add("ANOVA log10 cover ~ growth form", sprintf("df = %d, %d; F = %.1f; p = %.2g", s$Df[1], s$Df[2], s$`F value`[1], s$`Pr(>F)`[1]), "df = 3, F = 197.3, p < 0.001", "Results para 1")
write_csv(as.data.frame(TukeyHSD(aov1)$gf) %>% rownames_to_column("comparison"), file.path(out_dir, "Tukey_growth_form.csv"))

# Sampling density (Results para 2). median_interp = median land area assigned per plot (a real sampling-density measure).
add("Median of species' median land area per plot, top 90% species (km2)", fmt(median(sp$median_interp[1:n_sp_lvl[3]]), 1), "3 (labelled plot density)", "Results para 2")
add("Median of species' median land area per plot, top 50% species (km2)", fmt(median(sp$median_interp[1:n_sp_lvl[2]]), 1), "13 (labelled plot density)", "Results para 2")

# Figure 2B counts, for cross-checking the figure
fig2b = sp %>% filter(!is.na(gf)) %>% count(prop_group, gf) %>% pivot_wider(names_from = gf, values_from = n, values_fill = 0)
write_csv(fig2b, file.path(out_dir, "Figure_2B_counts_check.csv"))

# Table 1 rows, to check the image in the manuscript
write_csv(sp %>% slice(1:n_sp_lvl[1]) %>% transmute(cumulative_pct = round(percent_total, 1), species, growth_form,
                                                    total_cov = round(total_cov, 1), n_plots = n, median_area_per_plot = round(median_interp), mean_area_per_plot = round(mean_interp),
                                                    dominant_mvg = veg_group),
          file.path(out_dir, "Table_1_check.csv"))
add("Denominator for species cumulative % (species-level records, km2)", fmt(veg_final), "not stated", "Table 1 caption; Supplementary Data 1")
stopifnot(isTRUE(all.equal(sum(gen$total_cov), veg_all)))
add("Denominator for genus cumulative % (all records incl. genus-level IDs, km2)", fmt(sum(gen$total_cov)), "not stated", "Table 2 / genus results")

########################################################################################
# 5. Table S3 - % of species needed for each % of cover, by growth form (cf. Cooper et al. 2024 ED Table 5)
########################################################################################

s3_row = function(cov, label) {
  k = n_below(cov)
  tibble(growth_form = label, level = paste0(pct_levels, "%"), pct_species = round(k/length(cov)*100, 2), total_n = length(cov))
}
table_s3 = bind_rows(
  sp %>% filter(!is.na(gf)) %>% group_by(gf) %>% group_modify(~ s3_row(.x$total_cov, .y$gf)) %>% ungroup() %>% select(-gf),
  s3_row(sp$total_cov, "All")
) %>% pivot_wider(names_from = level, values_from = pct_species) %>% relocate(total_n, .after = last_col())
write_csv(table_s3, file.path(out_dir, "Table_S3_growth_form_dominance.csv"))

# Table S2 and S3 images for the supplementary file (replace the old hand-made figures/Table S2.png and S3.png)
library(gt)
table_s2_gt = table_s2 %>%
  select(veg_group, land_area_km2, pct_of_land_area, n_plots, median_area_per_plot_km2, veg_cover_km2, pct_of_final_veg_cover, excluded) %>%
  gt() %>%
  cols_hide(excluded) %>%
  cols_label(veg_group = "Major vegetation group", land_area_km2 = html("Land area<br>(km²)"), pct_of_land_area = html("% of<br>land area"),
             n_plots = html("Number<br>of plots"), median_area_per_plot_km2 = html("Median area<br>per plot (km²)"),
             veg_cover_km2 = html("Vegetation<br>cover (km²)"), pct_of_final_veg_cover = html("% of vegetation<br>cover in analysis")) %>%
  fmt_integer(columns = c(land_area_km2, n_plots, veg_cover_km2)) %>%
  fmt_number(columns = c(pct_of_land_area, median_area_per_plot_km2, pct_of_final_veg_cover), decimals = 1) %>%
  sub_missing(missing_text = "") %>%
  cols_align(align = "left", columns = veg_group) %>%
  cols_align(align = "center", columns = -veg_group) %>%
  tab_style(cell_text(weight = "bold"), cells_column_labels()) %>%
  # excluded classes in grey italics, totals in bold
  tab_style(list(cell_text(style = "italic", color = "grey40")), cells_body(rows = excluded %in% TRUE)) %>%
  tab_style(cell_text(weight = "bold"), cells_body(rows = str_detect(veg_group, "^Total"))) %>%
  tab_style(cell_borders(sides = "top", color = "grey50", weight = px(1.5)), cells_body(rows = veg_group == "Total (all classes)")) %>%
  tab_options(data_row.padding = px(2), table.font.size = px(13)) %>%
  opt_table_font(font = "Arial")
gtsave(table_s2_gt, "figures/Table S2.png", vwidth = 1100)

table_s3_gt = table_s3 %>%
  gt() %>%
  cols_label(growth_form = "Growth form", total_n = "Total n") %>%
  fmt_number(columns = ends_with("%"), decimals = 2) %>%
  fmt_integer(columns = total_n) %>%
  cols_align(align = "center", columns = everything()) %>%
  tab_style(cell_text(weight = "bold"), cells_column_labels()) %>%
  tab_style(cell_borders(sides = "top", color = "grey50", weight = px(1.5)), cells_body(rows = growth_form == "All")) %>%
  tab_options(data_row.padding = px(4), table.font.size = px(14)) %>%
  opt_table_font(font = "Arial")
gtsave(table_s3_gt, "figures/Table S3.png", vwidth = 900)

add("% of tree species making up 50% of tree cover", table_s3$`50%`[table_s3$growth_form == "tree"], "2.2%", "Discussion para 4")
add("% of forb species making up 50% of forb cover", table_s3$`50%`[table_s3$growth_form == "forb"], "2.4%", "Discussion para 4")

########################################################################################
# 6. Table S4 and APC completeness (Methods, Method validation para 4; Discussion last para)
########################################################################################

apc = read_csv("Data standardisation/manual standardisation input files/APC-taxon-2025-04-14-5256.csv", show_col_types = FALSE) %>%
  filter(taxonRank == "Species", taxonomicStatus == "accepted", nameType == "scientific")
study_states = c("NT", "Qld", "NSW", "Vic", "SA")
in_state = sapply(study_states, function(s) str_detect(replace_na(apc$taxonDistribution, ""), paste0("\\b", s, "\\b")))
apc_study = unique(apc$canonicalName[rowSums(in_state) > 0])

avh_file = "Data standardisation/manual standardisation input files/occurrence_counts_AVH.csv"
avh = read_csv(avh_file, show_col_types = FALSE) %>% group_by(species_name) %>% summarise(count = max(count))

n_found = sum(sp$species %in% apc_study)
add("APC species recorded in the study states", fmt(length(apc_study)), "16,874", "Methods, Method validation para 4")
add("  of which found in HAVplot plots used here", fmt(n_found), NA, NA)
add("  % found", fmt(n_found/length(apc_study)*100, 1), "67%", "Methods, Method validation para 4")
add("  not found in HAVplot (missed species)", fmt(length(setdiff(apc_study, sp$species))), "~5000 (Discussion) / 5,625 (Table S4)", "Discussion last para; Table S4")
add("Species in analysis not matching an APC accepted species in the study states", fmt(sum(!sp$species %in% apc_study)), NA, "explains why found + missed != APC total")

table_s4 = bind_rows(
  sp %>% left_join(avh, by = c("species" = "species_name")) %>% group_by(cover_group = prop_group) %>%
    summarise(n_species = n(), n_with_AVH_count = sum(!is.na(count)), median_AVH_count = median(count, na.rm = TRUE)),
  tibble(species = setdiff(apc_study, sp$species)) %>% left_join(avh, by = c("species" = "species_name")) %>%
    summarise(cover_group = "Species not in HAVplot", n_species = n(), n_with_AVH_count = sum(!is.na(count)), median_AVH_count = median(count, na.rm = TRUE))
)
write_csv(table_s4, file.path(out_dir, "Table_S4_AVH_counts.csv"))

# Table S4 image. Uses the same AVH counts (max count per species name) and cover groups as Figure S3 C,
# so the species with a count in the four cover groups are exactly the points plotted there.
table_s4_gt = table_s4 %>%
  gt() %>%
  cols_label(cover_group = "Cover group", n_species = html("Number of<br>species"),
             n_with_AVH_count = html("Species with<br>an AVH count"), median_AVH_count = html("Median AVH<br>record count")) %>%
  fmt_integer(columns = c(n_species, n_with_AVH_count, median_AVH_count)) %>%
  cols_align(align = "center", columns = everything()) %>%
  tab_style(cell_text(weight = "bold"), cells_column_labels()) %>%
  tab_style(cell_borders(sides = "top", color = "grey50", weight = px(1.5)), cells_body(rows = cover_group == "Species not in HAVplot")) %>%
  tab_options(data_row.padding = px(4), table.font.size = px(14)) %>%
  opt_table_font(font = "Arial")
gtsave(table_s4_gt, "figures/Table S4.png", vwidth = 700)

# Correlation for Fig S3 C, so a result can be reported in the text
avh_cor = sp %>% inner_join(avh, by = c("species" = "species_name")) %>% filter(count > 0)
ct = cor.test(log10(avh_cor$total_cov), log10(avh_cor$count), method = "spearman", exact = FALSE)
add("Spearman correlation, total cover vs AVH record count (Fig S3 C)", sprintf("rho = %.2f, n = %s", ct$estimate, fmt(nrow(avh_cor))), "not reported", "Methods Method validation para 4 / Results")

########################################################################################
# 7. Figure S4 numbers (Discussion para 3 quotes the Warm Temperate Rainforest value)
########################################################################################

fig_s4_mvs = c("Warm Temperate Rainforest" = "18% (294 of 1642)", "Hummock grasslands" = "9% (141 of 1506)",
               "Mitchell grass (Astrebla) tussock grasslands" = "9% (88 of 958)", "Melaleuca open woodlands" = "21% (37 of 180)")

mvs_cov = obs_final %>% filter(!is.na(species), veg_subgroup %in% names(fig_s4_mvs)) %>%
  group_by(veg_subgroup, species) %>% summarise(cov = sum(area_obs, na.rm = TRUE), .groups = "drop")

for (m in names(fig_s4_mvs)) {
  cov_m = mvs_cov$cov[mvs_cov$veg_subgroup == m]
  if (!length(cov_m)) next
  k = n_below(cov_m, 90)
  add(paste0("Fig S4: ", m, " - % species making up 90% of cover"), paste0(fmt(k/length(cov_m)*100, 1), "% (", k, " of ", length(cov_m), ")"),
      fig_s4_mvs[[m]], "Discussion para 3; Fig S4")
}

########################################################################################
# 8. Table 3 numbers (written by script 5)
########################################################################################

t3 = read_csv("figures/Table_3.csv", show_col_types = FALSE)
add("Top-50% species missing seed dry mass", t3$amount_to_measure[t3$trait_name == "seed_dry_mass"], "14", "Results para 4")
add("Top-50% species missing leaf area", t3$amount_to_measure[t3$trait_name == "leaf_area"], "17", "Results para 4")
add("Range of gain per species measured (%)", paste(fmt(min(t3$percent_increase_per_sp, na.rm = TRUE), 2), "-", fmt(max(t3$percent_increase_per_sp, na.rm = TRUE), 2)), "0.3 - 0.4", "Results para 4; Discussion para 2")

key_numbers = bind_rows(key)
write_csv(key_numbers, file.path(out_dir, "key_numbers.csv"), na = "")
print(key_numbers, n = Inf, width = 200)

########################################################################################
# 9. Word version of Supplementary Tables S1-S4, ready to paste into the supplement
########################################################################################

library(officer)
library(flextable)

comma = function(x) ifelse(is.na(x), "", format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE))
one = function(x) ifelse(is.na(x), "", format(round(x, 1), nsmall = 1, trim = TRUE))

style_ft = function(df) {
  flextable(df) %>% theme_booktabs() %>% fontsize(size = 9, part = "all") %>% font(fontname = "Arial", part = "all") %>%
    align(align = "center", part = "all") %>% align(j = 1, align = "left", part = "all") %>% autofit()
}

s1_doc = table_s1 %>% transmute(`Filtering step` = step, `Plots remaining` = comma(plot_count), `Plots removed` = comma(plots_removed),
                                `Species (or taxon names) remaining` = comma(species_count), `Species count basis` = replace_na(species_count_basis, ""))
s2_doc = table_s2 %>% transmute(`Major vegetation group` = veg_group, `Land area (km2)` = comma(land_area_km2), `% of land area` = one(pct_of_land_area),
                                `Plots` = comma(n_plots), `Median land area per plot (km2)` = one(median_area_per_plot_km2),
                                `Vegetation cover (km2)` = comma(veg_cover_km2), `Vegetation cover as % of land area` = one(veg_cover_pct_of_land),
                                `% of analysed vegetation cover` = one(pct_of_final_veg_cover), `Excluded` = ifelse(excluded %in% TRUE, "yes", ""))
s3_doc = table_s3 %>% mutate(across(ends_with("%"), ~ format(.x, nsmall = 2, trim = TRUE)), total_n = comma(total_n)) %>% rename(`Growth form` = growth_form, `Total n` = total_n)
s4_doc = table_s4 %>% transmute(`Cover group` = cover_group, `Number of species` = comma(n_species), `Species with an AVH count` = comma(n_with_AVH_count),
                                `Median AVH record count` = comma(median_AVH_count))

captions = c(
  S1 = paste0("Table S1. Data cleaning procedure and the number of plots and species remaining after each step. Species counts up to and including ",
              "'Remove plots with implausibly high cover' are numbers of unique taxon names (including names at genus and infraspecific level); ",
              "from 'After 1980' onwards they are numbers of accepted species. The final row is the dataset used in all analyses (",
              comma(n_plots_final), " plots, ", comma(n_species), " species)."),
  S2 = paste0("Table S2. Land area, number of plots and vegetation cover for each NVIS Major Vegetation Group in the study area. Land area is the area of NVIS ",
              "pixels assigned to the nearest plot within the same vegetation subgroup. Vegetation cover is the summed cover area of all records (species and genus level) ",
              "(land area x percent cover of each species) and can exceed land area where vegetation strata overlap. Plots in 'Cleared, non-native ",
              "vegetation, buildings' and 'Unknown/no data' were excluded (Excluded = yes) because plots in these classes are not representative of ",
              "the vegetation now growing there. The final row gives the totals used in all analyses."),
  S3 = paste0("Table S3. Percentage of species (%) required to account for 10%, 20%, 30%...90% of total vegetation cover within each growth form ",
              "(forbs, graminoids, shrubs, trees) and for all species (All). Total n is the number of species in each group; ",
              sum(is.na(sp$gf)), " species without an assigned growth form are included in All only. Species are counted as in Figure 2 ",
              "(species whose cumulative cover is below each threshold). Equivalent to Extended Data Table 5 in Cooper et al. (2024)."),
  S4 = paste0("Table S4. Median number of Australian Virtual Herbarium (AVH) occurrence records per species in each cover group (as in Figure 2) and for ",
              "the ", comma(length(setdiff(apc_study, sp$species))), " species recorded in NT, Qld, NSW, Vic or SA by the Australian Plant Census that were ",
              "not present in the HAVplot data used here. These missing species have an order of magnitude fewer occurrence records than even the least ",
              "common species in the dataset (90-100% group).")
)

doc = read_docx() %>% body_add_par("Supplementary tables (regenerated by scripts/6_Manuscript_numbers.R)", style = "heading 1")
tabs = list(S1 = s1_doc, S2 = s2_doc, S3 = s3_doc, S4 = s4_doc)
for (nm in names(tabs)) {
  doc = doc %>% body_add_par(captions[[nm]], style = "Normal") %>% body_add_flextable(style_ft(tabs[[nm]])) %>% body_add_par("", style = "Normal")
}
print(doc, target = file.path(out_dir, "Supplementary_tables_S1-S4.docx"))
