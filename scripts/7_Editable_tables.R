# Editable (native Word) versions of the main-text Tables 1-3 for journal submission.
# The PNG tables made in 2_Calculate percentiles.R (Table 1) and 5_Trait_analysis.R (Tables 2 and 3) are images; journals
# want editable tables. This rebuilds the same tables with flextable and writes them to figures/Main_text_tables.docx.
# Table 2's cell shading (change in trait coverage) uses the same values and colour rules as 5_Trait_analysis.R, as real
# Word cell shading, so it stays editable. Run from the project root.

library(tidyverse)
library(flextable)
library(officer)

# ---- Recreate the objects behind Tables 2 and 3 by running 5_Trait_analysis.R up to the Table 2 build, without its
# file writes (so existing figures are not overwritten) ----
src <- readLines("scripts/5_Trait_analysis.R", encoding = "UTF-8")
last <- grep("^tbl\\s*$", src)[1]               # the line that prints the kableExtra Table 2, after colours are set
stopifnot(!is.na(last))
src <- src[1:last]
src <- src[!grepl("write_csv\\(|gtsave\\(|save_kable\\(|^\\s*(p3|p4|tbl)\\s*$", src)]
pdf(NULL)                                       # keep ggplot output out of Rplots.pdf
eval(parse(text = src, encoding = "UTF-8"), envir = globalenv())
dev.off()

font <- "Arial"
std_border <- fp_border(color = "black", width = 1)
thin_border <- fp_border(color = "grey70", width = 0.5)

# Common styling: three-line table (top rule, rule under header, bottom rule), as most journals ask for
journal_style <- function(ft, size = 9) {
  ft |>
    font(fontname = font, part = "all") |>
    fontsize(size = size, part = "all") |>
    bold(part = "header", bold = FALSE) |>
    align(align = "center", part = "all") |>
    valign(valign = "center", part = "body") |>
    valign(valign = "bottom", part = "header") |>
    border_remove() |>
    hline_top(border = std_border, part = "header") |>
    hline_bottom(border = std_border, part = "header") |>
    hline_bottom(border = std_border, part = "body") |>
    padding(padding.top = 2, padding.bottom = 2, padding.left = 3, padding.right = 3, part = "all")
}

# ---- Table 1: species making up 10% of cover (as in 2_Calculate percentiles.R) ----
common_species_t1 <- read_csv("figures/common_species.csv", show_col_types = FALSE)
n_top10 <- sum(common_species_t1$`Cumulative Percent` < 10)
t1 <- common_species_t1[1:n_top10, ] |>
  dplyr::select(`Cumulative Percent`:`Dominant MVG`, -`Native status`) |>
  mutate(`Cumulative Percent` = formatC(`Cumulative Percent`, format = "f", digits = 1),
         `Total cover area (km2)` = formatC(`Total cover area (km2)`, format = "f", digits = 1, big.mark = ","),
         across(c(`Number of plots`, `Median area per plot (km2)`, `Mean area per plot (km2)`),
                ~ formatC(.x, format = "d", big.mark = ",")))

ft1 <- flextable(t1) |>
  set_header_labels(`Cumulative Percent` = "Cumulative %", `Growth form` = "Growth form",
                    `Number of plots` = "No. of plots", `Dominant MVG` = "Dominant MVG") |>
  compose(part = "header", j = "Total cover area (km2)",
          value = as_paragraph("Total cover area (km", as_sup("2"), ")")) |>
  compose(part = "header", j = "Median area per plot (km2)",
          value = as_paragraph("Median area per plot (km", as_sup("2"), ")")) |>
  compose(part = "header", j = "Mean area per plot (km2)",
          value = as_paragraph("Mean area per plot (km", as_sup("2"), ")")) |>
  journal_style(size = 9) |>
  italic(j = "Species", part = "body") |>
  width(j = 1:9, width = c(0.7, 0.95, 1.2, 0.75, 0.8, 0.6, 0.7, 0.7, 0.95))

# ---- Table 2: the genera making up 50% of cover, with trait coverage coloured by the change from share of species to
# share of cover. data_table, color_values, get_color and cell_bg come from 5_Trait_analysis.R ----
trait_cols_t2 <- c("Plant height", "Seed mass", "Leaf area", "LMA", "Leaf N", "Leaf P", "Leaf delta13C", "TLP",
                   "gs max", "Vcmax", "Wood density")
bg <- sapply(trait_cols_t2, cell_bg)              # matrix of hex colours, rows = genera
bg[bg == "grey"] <- "#808080"                     # NA (wood density of herbaceous genera)

t2 <- data_table |>
  mutate(`Cumulative percent cover` = formatC(`Cumulative percent cover`, format = "f", digits = 2),
         `Total Cover \n(km2)` = formatC(`Total Cover \n(km2)`, format = "d", big.mark = ","),
         `n \nplots` = formatC(`n \nplots`, format = "d", big.mark = ","),
         across(all_of(trait_cols_t2), ~ ifelse(is.na(.x), "NA", format(.x, trim = TRUE, drop0trailing = TRUE))))
names(t2) <- make.names(names(t2))               # flextable needs syntactic-ish keys; labels set below
t2_labels <- c("Family", "Genus", "n species", "Growth form", "C3/C4", "Total cover (km2)", "n plots",
               "Cumulative % cover", "Plant height", "Seed mass", "Leaf area", "LMA", "Leaf N", "Leaf P",
               "Leaf δ13C", "TLP", "gs max", "Vcmax", "Wood density")
trait_j <- 9:19

ft2 <- flextable(t2) |>
  set_header_labels(values = setNames(as.list(t2_labels), names(t2))) |>
  compose(part = "header", j = 6, value = as_paragraph("Total cover (km", as_sup("2"), ")")) |>
  compose(part = "header", j = 15, value = as_paragraph("Leaf δ", as_sup("13"), "C")) |>
  compose(part = "header", j = 17, value = as_paragraph("g", as_sub("s max"))) |>
  compose(part = "header", j = 18, value = as_paragraph("V", as_sub("cmax"))) |>
  journal_style(size = 8) |>
  italic(j = 2, part = "body")
for (k in seq_along(trait_j)) ft2 <- bg(ft2, j = trait_j[k], bg = bg[, k], part = "body")
# thin white inner borders on the body, so the coloured cells read as separate squares as in the PNG
ft2 <- ft2 |>
  border_inner(border = fp_border(color = "white", width = 1), part = "body") |>
  hline_bottom(border = std_border, part = "body") |>
  width(j = 1:19, width = c(1.0, 0.85, 0.5, 0.75, 0.45, 0.65, 0.5, 0.7, rep(0.48, 11)))

# Colour key for Table 2, as an editable one-row table (replaces the PNG legend)
key <- tibble(range = c("−0.3 to −0.2", "−0.2 to −0.1", "−0.1 to 0", "0", "0 to 0.1", "0.1 to 0.2",
                        "0.2 to 0.3", "0.3 to 0.6", "> 0.6"),
              col = c("#D01C8B", "#FFB6C1", "#F1B6DA", "#F7F7F7", "#E6F5D0", "#B8E186", "#7FBC41", "#4D9221", "#006400"))
key_df <- as.data.frame(setNames(as.list(rep("", 9)), paste0("k", 1:9)))
# Title above, coloured squares, range labels below (as in the PNG legend)
ft2_key <- flextable(key_df) |>
  delete_part(part = "header") |>
  add_header_lines("Change in trait coverage") |>
  add_footer_row(values = key$range, colwidths = rep(1, 9)) |>
  font(fontname = font, part = "all") |> fontsize(size = 8, part = "all") |>
  fontsize(size = 9, part = "header") |>
  align(align = "center", part = "all") |>
  border_remove() |>
  width(j = 1:9, width = 0.8) |> height(height = 0.25, part = "body") |> hrule(rule = "exact", part = "body")
for (k in 1:9) ft2_key <- bg(ft2_key, j = k, bg = key$col[k], part = "body")
ft2_key <- border(ft2_key, part = "body", border = fp_border(color = "black", width = 0.75))

# ---- Table 3: species still to measure for complete trait coverage of the top-50% species ----
trait_labels_t3 <- c(plant_height = "plant height", seed_dry_mass = "seed dry mass", leaf_mass_per_area = "LMA",
                     leaf_N_per_dry_mass = "leaf N", leaf_P_per_dry_mass = "leaf P", leaf_area = "leaf area",
                     leaf_delta13C = "leaf δ13C", leaf_turgor_loss_point = "TLP",
                     leaf_photosynthesis_Vcmax_per_area = "Vcmax",
                     leaf_stomatal_conductance_per_area_at_Amax = "gsmax")
t3 <- summary_table_final |>
  mutate(percent_increase_per_sp = ifelse(is.nan(percent_increase_per_sp), NA, percent_increase_per_sp)) |>
  transmute(Trait = trait_name,
            `Species to measure` = as.character(amount_to_measure),
            `Current cover (%)` = formatC(max, format = "f", digits = 1),
            `Gain per species (%)` = ifelse(is.na(percent_increase_per_sp), "—",
                                            formatC(percent_increase_per_sp, format = "f", digits = 2)))
t3_trait_keys <- t3$Trait
t3$Trait <- dplyr::recode(t3$Trait, !!!trait_labels_t3)

ft3 <- flextable(t3) |> journal_style(size = 10)
d13 <- which(t3_trait_keys == "leaf_delta13C")
ft3 <- compose(ft3, i = d13, j = "Trait", value = as_paragraph("leaf δ", as_sup("13"), "C"))
ft3 <- compose(ft3, i = which(t3_trait_keys == "leaf_photosynthesis_Vcmax_per_area"), j = "Trait",
               value = as_paragraph("V", as_sub("cmax")))
ft3 <- compose(ft3, i = which(t3_trait_keys == "leaf_stomatal_conductance_per_area_at_Amax"), j = "Trait",
               value = as_paragraph("g", as_sub("s max")))
ft3 <- width(ft3, j = 1:4, width = c(1.3, 1.3, 1.3, 1.5))

# ---- Captions (as in the manuscript, 261119_abundant_species.docx) ----
cap1 <- "Table 1. The seven species with the largest total cover area, together summing to nearly 10% of total vegetation in the study region. Estimates are accompanied by the total number of plots, the median and mean area per plot, as well as the Major Vegetation Group with the highest portion of total cover (Dominant MVG) for each species. This and more information on 1,367 species that comprise 90% of vegetation cover can be found in Supplementary Data 1."
cap2 <- "Table 2. The 17 genera that make up 50% of the vegetation cover across eastern and central Australia and the proportion (between 0 and 100%) of this vegetation cover that has trait data. Traits were selected to represent a spectrum commonly used in plant trait ecology to summarise plant function. Coloured squares show increases or decreases in trait coverage using proportion of vegetation cover compared with proportion of species. Positive changes (green colour) represent greater coverage when using proportion of vegetation cover. NA values for the wood density trait are for herbaceous genera. Trait names LMA and gs max represent leaf mass per area and maximum stomatal conductance respectively. C3/C4 refers to the photosynthetic pathway of species in each genus. Data underlying this table can be found in Supplementary Data 2."
cap3 <- "Table 3. The number of species required to be measured to have complete trait coverage for the most common plant species (i.e., the 127 species that are the top 1% of species and account for 50% of total vegetation cover) by cover for 10 representative traits in the AusTraits database. The final column represents the average percent gain in trait coverage for each additional species measured from among these missing common species."

cap_prop <- fp_text(font.family = font, font.size = 10)
add_caption <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, cap_prop)), style = "Normal")

portrait <- prop_section(page_size = page_size(orient = "portrait"), type = "nextPage")
landscape <- prop_section(page_size = page_size(orient = "landscape"), type = "nextPage")

doc <- read_docx() |>
  add_caption(cap1) |>
  body_add_flextable(ft1, align = "center") |>
  body_end_block_section(block_section(portrait)) |>
  add_caption(cap2) |>
  body_add_flextable(ft2, align = "center") |>
  body_add_par("") |>
  body_add_flextable(ft2_key, align = "center") |>
  body_end_block_section(block_section(landscape)) |>
  add_caption(cap3) |>
  body_add_flextable(ft3, align = "center") |>
  body_set_default_section(portrait)

print(doc, target = "figures/Main_text_tables.docx")
