library(tidyverse)

# now see what species have the highest coverage in Australia and group by growth form.
df = read_csv("cleaned plot data/individual_species_data.csv")

dominant_veg <- df  %>% filter(!is.na(species), !veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings"), !is.na(veg_group), !is.na(area_per_plot)) %>% mutate(total_area_obs = area_per_plot*cover/100) %>%
  group_by(species, veg_group) %>%
  summarise(weighted_sum = sum(total_area_obs, na.rm = TRUE), .groups = "drop_last") %>%
  slice_max(order_by = weighted_sum, n = 1, with_ties = FALSE) %>%
  ungroup() %>% select(-weighted_sum)
# total_area_obs = the interpolated area in km2 multiplied by the fraction of cover for that species.
# Then total this number for all land in Australia
#Take out cleared/non-native
total_area = df %>% dplyr::select(plotID, veg_group, area_per_plot) %>% unique() 
# total vegetation area
sum(total_area$area_per_plot, na.rm = T)

sum(total_area$area_per_plot[!(total_area$veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings")|is.na(total_area$veg_group)|is.na(total_area$area_per_plot))], na.rm = T)
length(which(total_area$veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings")))


# Species totals use species-level records only; genus totals (cov3 below) also include genus-level records
cov = df %>% filter(!is.na(species), !veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings"), !is.na(veg_group), !is.na(area_per_plot)) %>% 
  mutate(total_area_obs = area_per_plot*cover/100) %>% 
  group_by(growth_form, genus, species, native_anywhere_in_aus) %>% 
  # n and the median land area are per plot, not per record (a species can have several records in one plot, e.g. subplots)
  summarise(total_cov = sum(total_area_obs, na.rm = T),
            median_interp = median(area_per_plot[!duplicated(plotID)], na.rm = T),
            mean_interp = mean(area_per_plot[!duplicated(plotID)], na.rm = T),
            n = n_distinct(plotID)
            ) %>% ungroup()

sum(cov$total_cov)

cov1 = cov %>% mutate(cov_log = log10(total_cov))

# Dominant MVG per genus. (This line previously also overwrote dominant_veg, so species were given their genus's
# dominant MVG in Table 1 and Supplementary Data 1.) Corymbia and Eucalyptus are kept as separate genera.
dominant_veg_genus = df  %>% filter(!veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings"), !is.na(veg_group), !is.na(area_per_plot)) %>%
  mutate(total_area_obs = area_per_plot*cover/100) %>%
  group_by(genus, veg_group) %>%
  summarise(weighted_sum = sum(total_area_obs, na.rm = TRUE), .groups = "drop_last") %>%
  slice_max(order_by = weighted_sum, n = 1, with_ties = FALSE) %>%
  ungroup() %>% select(-weighted_sum)

cov3 = df %>% filter(!veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings"), !is.na(veg_group), !is.na(area_per_plot)) %>% 
  mutate(total_area_obs = area_per_plot*cover/100) %>% 
  group_by(genus) %>%
  summarise(total_cov = sum(total_area_obs, na.rm = T),
            median_interp = median(area_per_plot[!duplicated(plotID)], na.rm = T),
            mean_interp = mean(area_per_plot[!duplicated(plotID)], na.rm = T),
            n = n_distinct(plotID)
            ) %>% ungroup()

cov4 = cov3 %>% mutate(cov_log = log10(total_cov))

### Boxplot

p = ggplot(data = cov1, aes(x = growth_form, y = cov_log))+
  geom_boxplot()

p

# Now arrange by frequency 

cov1 = cov1 %>% arrange(desc(total_cov)) %>% rowid_to_column() 

cov1$cumsum = cumsum(replace_na(cov1$total_cov, 0))

cov1 = cov1 %>% mutate(percent_total = cumsum/max(cumsum, na.rm = T)*100) %>% left_join(dominant_veg)

cov4 = cov4 %>% arrange(desc(total_cov)) %>% rowid_to_column() 

cov4$cumsum = cumsum(replace_na(cov4$total_cov, 0))

cov4 = cov4 %>% mutate(percent_total = cumsum/max(cumsum, na.rm = T)*100)%>% left_join(dominant_veg_genus)

# plot
p1 = ggplot(data = cov1, aes(x = rowid, y = cov_log, colour = growth_form))+
  geom_point(alpha = 0.3)

p1

write_csv(cov1, "cleaned plot data/species_percent_cover.csv")
write_csv(cov4, "cleaned plot data/genus_percent_cover.csv")

### save a species list of the top 1% and the top 10% of species
common_species = cov1 %>% mutate(top_1_percent = ifelse(percent_total < 50, "Yes", NA),
                                 top_10_percent = ifelse(percent_total < 90, "Yes", NA)) %>% dplyr::select(percent_total, top_1_percent, top_10_percent, genus, species, growth_form, native_anywhere_in_aus, total_cov, n, median_interp, mean_interp, veg_group) %>% 
  filter(!is.na(top_10_percent)) %>% select(-top_1_percent, -top_10_percent) %>% mutate(total_cov = round(total_cov, 1), median_interp = round(median_interp, 0), mean_interp = round(mean_interp, 0))

# clean up names and add colours
names(common_species) = c("Cumulative Percent","Genus", "Species", "Growth form",  "Native status", "Total cover area (km2)", "Number of plots", "Median area per plot (km2)", "Mean area per plot (km2)", "Dominant MVG")

write_csv(common_species, "figures/common_species.csv", na = "")

common_genus = cov4 %>% mutate(top_1_percent = ifelse(percent_total < 50, "Yes", NA),
                               top_10_percent = ifelse(percent_total < 90, "Yes", NA)) %>% dplyr::select(percent_total, top_1_percent, top_10_percent, genus, total_cov, n, median_interp, mean_interp, veg_group) %>% 
  filter(!is.na(top_10_percent))%>% select(-top_1_percent, -top_10_percent) %>% mutate(total_cov = round(total_cov, 1), median_interp = round(median_interp, 0), mean_interp = round(mean_interp, 0))
names(common_genus) = c("Cumulative Percent", "Genus", "Total cover area (km2)", "Number of plots", "Median area per plot (km2)", "Mean area per plot (km2)", "Dominant MVG")

write_csv(common_genus, "figures/common_genus.csv", na = "")


# Would be nice to plot the area versus the mean interpolated area per plot. 
test = cov1 %>% filter(n >3 )
p_check = ggplot(cov1, aes(total_cov, median_interp, colour = log10(n)))+
  geom_point()+
  ylab("Median area assigned to plots (km2)")+
  xlab("Total cover area (km2)")+
  scale_x_log10()+
  scale_y_log10()+
  theme_bw()+
  labs(colour = "Number of plots \n(log10 n)")

model1 = lm(log10(test$total_cov)~ log10(test$median_interp))
summary(model1)

# p_check shows species total cover vs the median land area of their plots (log-log): only a weak positive link (R2 ~0.1), so high cover is not simply an artefact of sparse plots.

  # Your color function
  get_color_native <- function(value) {
    if (is.na(value)) return("white")
    if (value == "native") return("#2AA63E")  
    if (value == "native and naturalised") return("#FFD230")  
    if (value == "naturalised") return("#FB2C36")  
    return("white")
  }
  
  
  get_color_dom_veg <- function(value) {
    if (is.na(value)) return("white")
    if (value == "Eucalypt Woodlands") return("#FFB3BA")  
    if (value == "Acacia Shrublands") return("#FFDFBA")  
    if (value == "Chenopod Shrublands, Samphire Shrublands and Forblands") return("#FFFFBA")  
    if (value == "Hummock Grasslands") return("#BAFFC9")  
    if (value == "Eucalypt Open Forests") return("#BAE1FF")  
    if (value == "Tussock Grasslands") return("#D4BAFF")
    if (value == "Acacia Open Woodlands") return("#FFB3E6")  
    if (value == "Melaleuca Forests and Woodlands") return("#C9E4CA")  
    if (value == "Eucalypt Tall Open Forests") return("#FFD4B3")  
    if (value == "Other Open Woodlands") return("#B3D9FF")  
    if (value == "Eucalypt Open Woodlands") return("#E6CCFF")  
    if (value == "Other Grasslands, Herblands, Sedgelands and Rushlands") return("#FFDFBA")  
    if (value == "Mallee Woodlands and Shrublands") return("#FFDFBA")  
    return("white")
  }

  library(openxlsx)
  wb <- createWorkbook()
  addWorksheet(wb, "Common species")
  # Write data to worksheet
  writeData(wb, sheet = 1, common_species, startRow = 1, startCol = 1)  
  
  color_scheme_by_name <- list(
    "Native status" = get_color_native,
    "Dominant MVG" = get_color_dom_veg
  )
  
  for (col in 3:length(common_species)) {  # Skip first column (Name)
    # Get the appropriate color function for this column
    col_name <- names(common_species)[col]
    color_func <- color_scheme_by_name[[col_name]]
    
    # If no specific scheme assigned, use default
    if (is.null(color_func)) {
      next()
    }
    
    for (row in 1:nrow(common_species)) {
      cell_color <- color_func(common_species[row, col])
      
      # Create style with background color
      style <- createStyle(fgFill = cell_color, halign = "center")
      
      # Apply style to cell (row + 1 because of header)
      addStyle(wb, sheet = 1, style = style, 
               rows = row + 1, cols = col, gridExpand = FALSE)
    }
  }
  
  setColWidths(wb, sheet = 1, cols = 1:ncol(common_species), widths = "auto")
  header_style <- createStyle(fontColour = "black", fgFill = "white",
                              halign = "center", textDecoration = "bold")
  addStyle(wb, sheet = 1, style = header_style, rows = 1, cols = 1:ncol(common_species), gridExpand = TRUE)

  saveWorkbook(wb, "figures/Common species.xlsx", overwrite = TRUE)
  # Supplementary data 1.xlsx is built from this file in 4_Abundance_curve.R (adds the bootstrap 95% intervals)
  
  # Publication table (Table 1): the species making up 10% of cover (computed, not hard-coded)
  library(gt)
  library(webshot2)

  n_top10 = sum(common_species$`Cumulative Percent` < 10)
  top7 <- common_species[1:n_top10, ] |>
    dplyr::select(`Cumulative Percent`:`Dominant MVG`, -`Native status`)
  
  table_1 <- top7 |>
    gt() |>
    # Headers broken over lines (and fixed column widths below) to keep the table narrow
    cols_label(
      `Cumulative Percent` = html("Cumulative<br>%"),
      `Growth form` = html("Growth<br>form"),
      `Total cover area (km2)` = html("Total cover<br>area (km\u00b2)"),
      `Number of plots` = html("No. of<br>plots"),
      `Median area per plot (km2)` = html("Median<br>area per<br>plot (km\u00b2)"),
      `Mean area per plot (km2)` = html("Mean<br>area per<br>plot (km\u00b2)"),
      `Dominant MVG` = html("Dominant<br>MVG")
    ) |>
    cols_width(
      `Cumulative Percent` ~ px(85),
      Genus ~ px(100),
      Species ~ px(120),
      `Growth form` ~ px(85),
      `Total cover area (km2)` ~ px(95),
      `Number of plots` ~ px(65),
      `Median area per plot (km2)` ~ px(75),
      `Mean area per plot (km2)` ~ px(75),
      `Dominant MVG` ~ px(110)
    ) |>
    tab_options(data_row.padding = px(4), column_labels.padding = px(4),
                table.font.size = px(14), container.width = px(830)) |>
    fmt_number(columns = `Cumulative Percent`, decimals = 1) |>
    fmt_number(columns = `Total cover area (km2)`, decimals = 1, use_seps = TRUE) |>
    fmt_number(
      columns = c(`Number of plots`, `Median area per plot (km2)`, `Mean area per plot (km2)`),
      decimals = 0
    ) |>
    tab_style(cell_text(style = "italic"), cells_body(columns = Species)) |>
    cols_align(align = "center", columns = everything()) |>
    tab_style(cell_text(align = "center", v_align = "middle"), cells_column_labels(everything())) |>
    opt_table_font(font = "Arial")
  
  gtsave(table_1, "figures/Table 1.png", vwidth = 2000)
  
  
  wb1 <- createWorkbook()
  addWorksheet(wb1, "Common genera")
  # Write data to worksheet
  writeData(wb1, sheet = 1, common_genus, startRow = 1, startCol = 1)  
  
  for (col in 3:length(common_genus)) {  # Skip first column (Name)
    # Get the appropriate color function for this column
    col_name <- names(common_genus)[col]
    color_func <- color_scheme_by_name[[col_name]]
    
    # If no specific scheme assigned, use default
    if (is.null(color_func)) {
      next()
    }
    
    for (row in 1:nrow(common_genus)) {
      cell_color <- color_func(common_genus[row, col])
      
      # Create style with background color
      style <- createStyle(fgFill = cell_color, halign = "center")
      
      # Apply style to cell (row + 1 because of header)
      addStyle(wb1, sheet = 1, style = style, 
               rows = row + 1, cols = col, gridExpand = FALSE)
    }
  }
  
  setColWidths(wb1, sheet = 1, cols = 1:ncol(common_genus), widths = "auto")
  
  header_style <- createStyle(fontColour = "black", fgFill = "white",
                              halign = "center", textDecoration = "bold")
  
  

  addStyle(wb1, sheet = 1, style = header_style, rows = 1, cols = 1:ncol(common_genus), gridExpand = TRUE)
  saveWorkbook(wb1, "figures/Common genera.xlsx", overwrite = TRUE)
  saveWorkbook(wb1, "figures/Supplementary data 2.xlsx", overwrite = TRUE)  # submitted copy (same content)
  
  
  