library(tidyverse)
library(austraits)

a = load_austraits(version = "7.0.0") 

df = read_csv("cleaned plot data/species_percent_cover.csv")

# Number of species making up 50% of cover. Same definition as Figure 2 and Supplementary Data 1
# (species with cumulative cover < 50%), computed rather than hard-coded so it follows the data.
n_top50 = sum(df$percent_total < 50)

b = a$traits %>% filter(taxon_name %in% df$species) %>% dplyr::select(taxon_name, trait_name) %>% unique()

# Make a matrix describing if trait data exists or not. 
yes_no_matrix <- b %>%
  mutate(Value = "Yes") %>%  # Assign "Yes" for presence
  pivot_wider(names_from = trait_name, values_from = Value, values_fill = list(Value = "No"))
# All trait columns by name (the previous column ranges, e.g. leaf_phenology:wood_tracheid_fraction, depended on the
# order of traits in AusTraits and missed 33 traits; the 11 traits used in the paper happened to be inside the range)
trait_cols = setdiff(names(yes_no_matrix), "taxon_name")

df_original = df %>% left_join(yes_no_matrix, by = c("species" = "taxon_name"))

# store this table with some select traits 
for_storing = df_original %>% dplyr::select(rowid, species,  cov_log, cumsum, plant_height, leaf_mass_per_area, seed_dry_mass, leaf_N_per_dry_mass, leaf_P_per_dry_mass, leaf_delta13C, leaf_area, leaf_turgor_loss_point, leaf_photosynthesis_Vcmax_per_area,  leaf_stomatal_conductance_per_area_at_Amax)
common_species = read_csv("figures/common_species.csv") %>% left_join(for_storing %>% rename(Species = species) %>% select(-rowid, cov_log, cumsum))
write_csv(common_species, "figures/common_species_with_traits.csv")
# store for later in the analysis - missing numbers of species in the top 1%
summary_table = df_original[1:n_top50,] %>% dplyr::select(plant_height, leaf_mass_per_area, seed_dry_mass, leaf_N_per_dry_mass, leaf_P_per_dry_mass, leaf_delta13C, leaf_area, leaf_turgor_loss_point, leaf_photosynthesis_Vcmax_per_area,  leaf_stomatal_conductance_per_area_at_Amax) %>% 
  # species with no AusTraits record at all are NA here, and also need measuring
  summarise(across(plant_height:leaf_stomatal_conductance_per_area_at_Amax, ~ sum(is.na(.) | . == "No"))) %>% t() %>% as.data.frame() %>% rownames_to_column() %>% rename(trait_name = rowname, amount_to_measure = V1)

# Back to analysing all species again. Fill in the NAs with No
df_original = df_original %>% mutate(across(all_of(trait_cols), ~ replace_na(., "No")))

# Replace each Yes with the actualy cover percentage
df = df_original  %>% mutate(across(all_of(trait_cols), ~ ifelse(. == "Yes", total_cov, NA)))
# replace the NAs with 0 so you can sum the columns of trait coverage
df = df  %>% mutate(across(all_of(trait_cols), ~ cumsum(replace_na(., 0))))
# sum them
df = df  %>% mutate(across(all_of(trait_cols), ~ ./max(cumsum)*100))



# select important traits
df1 = df %>% dplyr::select(rowid, species,  cov_log, cumsum, plant_height, leaf_mass_per_area, seed_dry_mass, leaf_N_per_dry_mass, leaf_P_per_dry_mass, leaf_delta13C, leaf_area, leaf_turgor_loss_point, leaf_photosynthesis_Vcmax_per_area,  leaf_stomatal_conductance_per_area_at_Amax)

# do a for loop where you check if there was a value in the original df for that particular trait..
traits = names(df1[,5:length(df1)])

for (i in 1:length(traits)){
  
  test = data.frame(trait = df1[,traits[i]],
  new_value = df_original[,traits[i]])
  test[,1] = ifelse(test[,2] == "No", NA, test[,1])
  
  df1[,traits[i]] = test[,1]

  }

# stack them back up into long format
df2 = df1 %>% pivot_longer(cols = plant_height:leaf_stomatal_conductance_per_area_at_Amax, names_to = "trait_name", values_to = "cover")%>%
 group_by(trait_name) %>%  mutate(label = if_else(cover == max(cover, na.rm = T), trait_name, NA_character_)) %>% ungroup() %>% 
  mutate(label2 = ifelse(label %in% c("leaf_stomatal_conductance_per_area_at_Amax","leaf_turgor_loss_point", "leaf_photosynthesis_Vcmax_per_area"), label, NA)) %>% 
  mutate(label = ifelse(label %in% c("leaf_stomatal_conductance_per_area_at_Amax","leaf_turgor_loss_point", "leaf_photosynthesis_Vcmax_per_area"), NA, label))
unique(df2$trait_name)
trait_name_index = data.frame(trait_name = unique(df2$trait_name), clean_label = c("Plant height", "LMA", "Seed mass", "Leaf N", "Leaf P", "Leaf delta13C", "Leaf area", "TLP", "Vcmax", "gs max"))

df2 = df2 %>% left_join(trait_name_index) %>% mutate(label = ifelse(!is.na(clean_label) & !is.na(label), clean_label, label),
                                                     label2 = ifelse(!is.na(clean_label) & !is.na(label2), clean_label, label2))
# You should change all points that do not increase to NA and make it a line


# summarise the totals of current trait coverages
summary_table_now = df2 %>% group_by(trait_name) %>% summarise(max = max(cover, na.rm = T))

library(ggrepel)

library(RColorBrewer)
dark2_colors <- brewer.pal(8, "Dark2")
# Create a function that generates a palette interpolating between Dark2 colors and a new color
custom_colors <- c("brown", "orange", "darkgreen", "darkgrey") # Example custom colors
extended_palette <- c(dark2_colors, custom_colors)

p3 = ggplot(df2, aes(x = rowid, y = cover, group = trait_name, colour = trait_name))+
  geom_point(aes(group = trait_name) , alpha = 0.2)+
  scale_x_log10(labels = function(x) format(round(x, 0), scientific = FALSE), limits = c(1, 13000))+
  theme_classic(base_size = 11)+
  scale_colour_manual(values = extended_palette)+
  geom_label_repel(aes(label = label),
                                   nudge_x = -3.3,
                                   na.rm = TRUE)+
  geom_label_repel(aes(label = label2),
                    nudge_y = -1,
                    na.rm = TRUE)+
  theme(legend.position = "none")+
  ylab("Percent of total vegetation cover")+
  xlab("Cover ranking")

p3


# start again, this time setting every trait to "Yes" for the top 50% species - pretending someone had gone to measure them.
# (Set after the join so that top species with no AusTraits record at all, e.g. Sporobolus ramiger, are included.)
c = df_original$species[1:n_top50]
out = df_original %>% mutate(across(all_of(trait_cols), ~ ifelse(species %in% c, "Yes", .)))

# Identify economics spectrum traits and traits needed for models.
out = out  %>% mutate(across(all_of(trait_cols), ~ ifelse(. == "Yes", total_cov, NA)))

out = out  %>% mutate(across(all_of(trait_cols), ~ cumsum(replace_na(., 0))))

out = out  %>% mutate(across(all_of(trait_cols), ~ ./max(cumsum)*100))


out1 = out %>% dplyr::select(rowid, species,  cov_log, cumsum, plant_height, leaf_mass_per_area, seed_dry_mass, leaf_N_per_dry_mass, leaf_P_per_dry_mass, leaf_delta13C, leaf_area, wood_density, leaf_turgor_loss_point, leaf_photosynthesis_Vcmax_per_area,  leaf_stomatal_conductance_per_area_at_Amax)

# 
out2 = out1 %>% pivot_longer(cols = plant_height:leaf_stomatal_conductance_per_area_at_Amax, names_to = "trait_name", values_to = "cover") %>%
 mutate(label = if_else(rowid == max(rowid), trait_name, NA_character_))
# summarise totals if the top 50% species had been measured
summary_table_then = out2 %>% group_by(trait_name) %>% summarise(max = max(cover))

library(ggrepel)

p4 = ggplot(out2, aes(x = rowid, y = cover, group = trait_name, colour = trait_name))+
  geom_point(aes(group = trait_name) , alpha = 0.2)+
  scale_x_log10(labels = function(x) format(round(x, 0), scientific = FALSE), limits = c(1, 13000))+
  theme_classic(base_size = 11)+
  scale_colour_manual(values = extended_palette)+
  geom_label_repel(aes(label = label),
                   nudge_x = -3.3,
                   na.rm = TRUE)+
  theme(legend.position = "none")+
  ylab("Percent of total vegetation cover")+
  xlab("Cover ranking")

p4



summary_table_final = summary_table %>% left_join(summary_table_now) %>% left_join(summary_table_then %>% rename(max_future = max))

summary_table_final = summary_table_final %>% mutate(diff = max_future - max, percent_increase_per_sp = diff/amount_to_measure)

write_csv(summary_table_final, "figures/Table_3.csv", na = "")

# Publication table (Table 3): trait measurement summary, styled like Table 1
library(gt)
library(webshot2)

trait_labels <- c(
  plant_height = "plant height",
  seed_dry_mass = "seed dry mass",
  leaf_mass_per_area = "LMA",
  leaf_N_per_dry_mass = "leaf N",
  leaf_P_per_dry_mass = "leaf P",
  leaf_area = "leaf area",
  leaf_delta13C = "leaf \u03b4\u00b9\u00b3C",
  leaf_turgor_loss_point = "TLP",
  leaf_photosynthesis_Vcmax_per_area = "Vcmax",
  leaf_stomatal_conductance_per_area_at_Amax = "gsmax",
  wood_density = "wood density"
)

table_3 <- summary_table_final |>
  mutate(
    trait_name = dplyr::recode(trait_name, !!!trait_labels),
    percent_increase_per_sp = ifelse(is.nan(percent_increase_per_sp), NA, percent_increase_per_sp)
  ) |>
  dplyr::select(trait_name, amount_to_measure, max, percent_increase_per_sp) |>
  gt() |>
  cols_label(
    trait_name = "Trait",
    amount_to_measure = "Species to measure",
    max = "Current cover (%)",
    percent_increase_per_sp = "Gain per species (%)"
  ) |>
  fmt_number(columns = max, decimals = 1) |>
  fmt_number(columns = percent_increase_per_sp, decimals = 2) |>
  sub_missing(columns = everything(), missing_text = "\u2014") |>
  cols_align(align = "center", columns = everything()) |>
  tab_style(cell_text(align = "center", v_align = "middle"), cells_column_labels(everything())) |>
  opt_table_font(font = "Arial")

gtsave(table_3, "figures/Table_3.png", vwidth = 2000)

########################################################################

# Find the table where the trait coverage is for each trait and species. 

# create a genus column and amalgamate
df_original_genus = df_original 

# Replace each Yes with the actually cover percentage
df_test = df_original  %>% mutate(across(all_of(trait_cols), ~ ifelse(. == "Yes", total_cov, NA)))

df_test = df_test %>% group_by(genus) %>% summarise(species_cov = sum(total_cov), across(all_of(trait_cols), ~ sum(., na.rm = T)))

df_test1 = df_test %>% dplyr::select(genus, species_cov, plant_height, leaf_area, leaf_mass_per_area, seed_dry_mass, leaf_N_per_dry_mass, leaf_P_per_dry_mass, leaf_delta13C, leaf_turgor_loss_point, leaf_photosynthesis_Vcmax_per_area, leaf_stomatal_conductance_per_area_at_Amax, wood_density)

# Trait coverage by cover is a share of the genus's species-level cover (species_cov). The genus total_cov also includes
# genus-level records, which can never have trait data, so using it here would bias the comparison with the share of
# species below. total_cov and the cumulative percent are still reported from all records.
genus = read_csv("cleaned plot data/genus_percent_cover.csv") %>% left_join(df_test1, by = "genus") %>% ungroup() %>%
  mutate(
         plant_height_p = plant_height/species_cov*100,
         seed_dry_mass_p = seed_dry_mass/species_cov*100,
         leaf_area_p = leaf_area/species_cov*100,
         lma_p = leaf_mass_per_area/species_cov*100,
         leaf_N_p = leaf_N_per_dry_mass/species_cov*100,
         leaf_P_p = leaf_P_per_dry_mass/species_cov*100,
         leaf_delta13C_p = leaf_delta13C/species_cov*100,
         TLP_p = leaf_turgor_loss_point/species_cov*100,
         gs_p = leaf_stomatal_conductance_per_area_at_Amax/species_cov*100,
         vcmax_p = leaf_photosynthesis_Vcmax_per_area/species_cov*100,
         wood_density_p = wood_density/species_cov*100)

# Can we calculate the species number per genus?
# Yes!
species = read_csv("cleaned plot data/species_percent_cover.csv") %>% group_by(genus) %>% summarise(n_species = n())

# Genera in Table 2 = the genera making up 50% of cover (from the data, not a fixed list). family_genus_index.csv supplies
# family, growth form and photosynthetic pathway, so every one of these genera must have a row there.
genus_index = read_csv("Data standardisation/manual standardisation input files/family_genus_index.csv")
top_genera = genus %>% filter(percent_total < 50) %>% pull(genus)
missing_genera = setdiff(top_genera, genus_index$genus)
if (length(missing_genera) > 0) stop("Add these genera to family_genus_index.csv: ", paste(missing_genera, collapse = ", "))
genus_index = genus_index %>% filter(genus %in% top_genera)

# Nice to put a family next to them
fam = genus_index %>% left_join(genus, by = "genus") %>% left_join(species, by = "genus") %>% dplyr::select(family, genus, n_species, growth_form, `Photosynthetic pathway`, total_cov, n, percent_total, plant_height_p:wood_density_p)

fam = fam %>% mutate(across(plant_height_p:wood_density_p, ~signif(.x, 2))) %>% mutate(wood_density_p = ifelse(growth_form == "graminoid", NA, wood_density_p))

names(fam) = c("Family", "Genus","n \nspecies", "Growth \nform","C3/C4", "Total Cover \n(km2)", "n \nplots", "Cumulative percent cover","Plant height", "Seed mass", "Leaf area", "LMA", "Leaf N", "Leaf P", "Leaf delta13C", "TLP", "gs max", "Vcmax", "Wood density")

write_csv(fam, "figures/Table_2.csv", na = "")


# Now we need a similar table but only the species with equal representation
df_test = df_original  %>% mutate(across(all_of(trait_cols), ~ ifelse(. == "Yes", 1, NA)))

df_test1 = df_test %>% group_by(genus) %>% summarise(across(all_of(trait_cols), ~ sum(., na.rm = T)))

df_test1 = df_test1 %>% dplyr::select(genus, plant_height, leaf_area, leaf_mass_per_area, seed_dry_mass, leaf_N_per_dry_mass, leaf_P_per_dry_mass, leaf_delta13C, leaf_turgor_loss_point, leaf_photosynthesis_Vcmax_per_area, leaf_stomatal_conductance_per_area_at_Amax, wood_density)

genus = df_test %>% group_by(genus) %>% summarise(total_cov = n()) %>% left_join(df_test1) %>% 
  mutate(
    plant_height_p = plant_height/total_cov*100,
    seed_dry_mass_p = seed_dry_mass/total_cov*100,
    leaf_area_p = leaf_area/total_cov*100,
    lma_p = leaf_mass_per_area/total_cov*100,
    leaf_N_p = leaf_N_per_dry_mass/total_cov*100,
    leaf_P_p = leaf_P_per_dry_mass/total_cov*100,
    leaf_delta13C_p = leaf_delta13C/total_cov*100,
    TLP_p = leaf_turgor_loss_point/total_cov*100,
    gs_p = leaf_stomatal_conductance_per_area_at_Amax/total_cov*100,
    vcmax_p = leaf_photosynthesis_Vcmax_per_area/total_cov*100,
    wood_density_p = wood_density/total_cov*100)

fam1 = genus_index %>% left_join(genus, by = "genus") %>% left_join(species, by = "genus") %>% dplyr::select(family, genus, n_species, growth_form, total_cov, plant_height_p:wood_density_p)

fam1 = fam1 %>% mutate(across(plant_height_p:wood_density_p, ~signif(.x, 2))) %>% mutate(wood_density_p = ifelse(growth_form == "graminoid", NA, wood_density_p)) 

names(fam1) = c("Family", "Genus","n \nspecies", "Growth \nform", "Total Cover \n(km2)","Plant height", "Seed mass", "Leaf area", "LMA", "Leaf N", "Leaf P", "Leaf delta13C", "TLP", "gs max", "Vcmax", "Wood density")

difference_df <- fam %>% 
  mutate(
    `Plant height` = `Plant height` - fam1$`Plant height`,
    `Seed mass` = `Seed mass` - fam1$`Seed mass`,
    `Leaf area` = `Leaf area` - fam1$`Leaf area`,
    LMA = LMA - fam1$LMA,
    `Leaf N` = `Leaf N` - fam1$`Leaf N`,
    `Leaf P` = `Leaf P` - fam1$`Leaf P`,
    `Leaf delta13C` = `Leaf delta13C` - fam1$`Leaf delta13C`,
    TLP = TLP - fam1$TLP,
    `gs max` = `gs max` - fam1$`gs max`,
    Vcmax = Vcmax - fam1$Vcmax,
    `Wood density` = `Wood density` - fam1$`Wood density`
  ) %>% select(Family:`Total Cover \n(km2)`,`Cumulative percent cover`, `Plant height`:`Wood density`) %>% arrange(`Cumulative percent cover`)


library(kableExtra)
library(RColorBrewer)
brewer.pal(n=9,"PiYG")

data_table = fam %>% arrange(`Cumulative percent cover`) %>% mutate(`Cumulative percent cover`= round(`Cumulative percent cover`, 2),
                                                                    `Total Cover \n(km2)` = round(`Total Cover \n(km2)`, 0)) %>% mutate(across(c(`Leaf N`, `Leaf P`, `Leaf delta13C`, TLP, `gs max`, Vcmax), round, digits = 0))
color_values = difference_df %>% arrange(desc(`Total Cover \n(km2)`))

get_color <- function(value) {
  if (is.na(value)) return("grey")
  if (value < -20) return("#D01C8B")
  if (value >= -20 & value < -10) return("#FFB6C1")  
  if (value >= -10 & value < 0) return("#F1B6DA")  
  if (value == 0) return("#F7F7F7")  
  if (value > 0 & value <= 10) return("#E6F5D0")  
  if (value > 10 & value <= 20) return("#B8E186") 
  if (value > 20 & value <= 30) return("#7FBC41")
  if (value > 30 & value <= 60) return("#4D9221")  # Fixed gap
  if (value > 60) return("#006400")
  return("white")
}

# Headers broken over lines (and a smaller font) to keep the table narrow, as for Table 1
header_labels <- c("Family", "Genus", "n<br>species", "Growth<br>form", "C3/C4", "Total cover<br>(km²)", "n<br>plots",
                   "Cumulative<br>% cover", "Plant<br>height", "Seed<br>mass", "Leaf<br>area", "LMA", "Leaf<br>N", "Leaf<br>P",
                   "Leaf<br>delta13C", "TLP", "gs<br>max", "Vcmax", "Wood<br>density")
stopifnot(length(header_labels) == ncol(data_table))
tbl <- kbl(data_table, align = "c", col.names = header_labels, escape = FALSE)
tbl <- kable_styling(tbl, bootstrap_options = c("striped", "hover", "condensed"),
                     full_width = FALSE, font_size = 13)
tbl <- row_spec(tbl, 0, extra_css = "vertical-align: bottom; padding: 3px 4px;")
tbl <- column_spec(tbl, 1:ncol(data_table), extra_css = "padding: 3px 4px;")
tbl <- column_spec(tbl, 9:19, width_min = "3em")
stopifnot(identical(data_table$Genus, color_values$Genus))
# Cell colour from the difference, except that a displayed 0 always gets the "0" colour
# (a value that rounds to 0 can still have a small negative difference, which coloured it pink)
cell_bg <- function(col) ifelse(!is.na(data_table[[col]]) & data_table[[col]] == 0, get_color(0),
                                sapply(color_values[[col]], get_color))
tbl <- column_spec(tbl, 9, background = cell_bg("Plant height"))
tbl <- column_spec(tbl, 10, background = cell_bg("Seed mass"))
tbl <- column_spec(tbl, 11, background = cell_bg("Leaf area"))
tbl <- column_spec(tbl, 12, background = cell_bg("LMA"))
tbl <- column_spec(tbl, 13, background = cell_bg("Leaf N"))
tbl <- column_spec(tbl, 14, background = cell_bg("Leaf P"))
tbl <- column_spec(tbl, 15, background = cell_bg("Leaf delta13C"))
tbl <- column_spec(tbl, 16, background = cell_bg("TLP"))
tbl <- column_spec(tbl, 17, background = cell_bg("gs max"))
tbl <- column_spec(tbl, 18, background = cell_bg("Vcmax"))
tbl <- column_spec(tbl, 19, background = cell_bg("Wood density"))
# Black text throughout (the bootstrap default is dark grey, which is hard to read on the coloured cells)
tbl <- column_spec(tbl, 1:ncol(data_table), color = "black")
tbl <- row_spec(tbl, 0, color = "black")
tbl

library(webshot2)
library(magick)
save_kable(tbl, file = "figures/Table_2.png",  vwidth = 2000)

legend_data <- data.frame(
  range = c("-30 to -20","-20 to -10", "-10 to 0", "0", "0 to 10", "10 to 20", 
            "20 to 30", "30 to 60", "> 60"),
  color = c("#D01C8B","#FFB6C1", "#F1B6DA", "#F7F7F7", "#E6F5D0", "#B8E186", 
            "#7FBC41", "#4D9221", "#006400"),
  y = 9:1  # For plotting order
)

# Create the legend plot
ggplot(legend_data, aes(x = 1, y = y, fill = color)) +
  geom_tile(color = "black", width = 0.8, height = 0.8) +
  geom_text(aes(x = 1.5, label = range), hjust = 0, size = 4) +
  scale_fill_identity() +
  theme_void() +
  theme(plot.margin = margin(10, 10, 10, 10),plot.title = element_text(vjust = 3))  +
  coord_cartesian(xlim = c(0.5, 3), ylim = c(0, 9)) +
  labs(title = " % change in trait coverage from proportion of species to proportion of vegetation cover")

#################################################################################



# Try for the whole flora? 
df_test = df_original  %>% mutate(across(all_of(trait_cols), ~ ifelse(. == "Yes", total_cov, NA)))

total_cover = sum(df_test$total_cov)

df_test1 = df_test %>% summarise(across(all_of(trait_cols), ~ sum(., na.rm = T)/total_cover)) %>% pivot_longer(  cols = all_of(trait_cols)) %>% rename(vegetation_cover = value)

#################
# Now for the taxonomic coverage
df_test = df_original  %>% mutate(across(all_of(trait_cols), ~ ifelse(. == "Yes", 1, NA))) %>% select(where(is.numeric))
total_tax = nrow(df_original)
df_test1_tax = df_test %>% summarise(across(all_of(trait_cols), ~ sum(., na.rm = T)/total_tax)) %>% pivot_longer(  cols = all_of(trait_cols)) %>% rename(taxonomic_coverage = value) %>% filter(name %in% c("plant_growth_form", "plant_height", "leaf_mass_per_area", "seed_dry_mass", "leaf_N_per_dry_mass", "leaf_P_per_dry_mass", "leaf_delta13C", "leaf_area", "leaf_turgor_loss_point", "leaf_photosynthesis_Vcmax_per_area",  "leaf_stomatal_conductance_per_area_at_Amax"))

df_test1_tax_preso = df_test %>% summarise(across(all_of(trait_cols), ~ sum(., na.rm = T)/total_tax)) 

out = left_join(df_test1_tax, df_test1) %>% mutate(difference =vegetation_cover - taxonomic_coverage)

proportions = out %>% mutate(increase = case_when(difference > 0.1 ~ "large increase",
                                                  difference <= 0.1 & difference> 0.01 ~ "increased",
                                                  difference <= 0.01 & difference >= -0.01 ~ "same",
                                                  difference < -0.01 & difference > -0.1~ "decreased",
                                                  difference < -0.1 ~ "large decrease")) #%>% count(increase)

##