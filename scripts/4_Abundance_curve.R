
## This code creates current figures 1 and 2 for the paper, 

library(tidyverse)
library(ggrepel)
data = read_csv("cleaned plot data/individual_species_data.csv") %>% arrange(unique_coordinates_no, desc(cover)) %>% filter(!veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings"), !is.na(veg_group), !is.na(area_per_plot))

# now make a genus percent per plot dataframe. I think we can do this with neat_species_cover.csv, we just have to make a genus column and sum them. 

data_genus = data %>% 
  filter(!is.na(genus)) %>% 
  # (cat_cover removed from the grouping: it split a genus's cover within a plot into one row per cover class)
  group_by(HAVPlotDataSource, plotID, decimalLatitude, decimalLongitude, unique_coordinates_no, genus, total_plot_cover, area_per_plot) %>%
  summarise(cover = sum(cover)) 

data_genus = data_genus %>%  
  group_by(unique_coordinates_no) %>% 
  mutate(percent_of_total_veg = cover/total_plot_cover,
         cumsum = cumsum(percent_of_total_veg)*100) %>% 
  ungroup()

# This part of the code reads in the data necessary for Figure 1
sp = read_csv("cleaned plot data/species_percent_cover.csv") %>% 
  mutate(prop_group = case_when(percent_total <10~ "0-10%",
                                percent_total >10& percent_total < 50~ "10-50%",
                                percent_total >50& percent_total < 90 ~"50-90%",
                                percent_total > 90 ~"90-100%")) %>% 
  mutate(growth_form = ifelse(growth_form %in% c("climber_herbaceous", "fern"), "forb", growth_form),
         growth_form = ifelse(growth_form == "climber_woody", "shrub", growth_form),
         growth_form = ifelse(growth_form == "palmoid", "shrub tree", growth_form),
         growth_form = ifelse(growth_form == "shrub tree", "tree", growth_form)
         ) %>% mutate(growth_form = factor(growth_form, levels = c("forb", "graminoid", "shrub", "tree")))

# Bootstrap 95% intervals, made by 3_Bootstrap_uncertainty.R
boot = readRDS("cleaned plot data/bootstrap_fig2.rds")
sp = sp %>% left_join(boot$species_ci %>% select(rowid, species_boot = species, cov_lo, cov_hi, rank_lo, rank_hi), by = "rowid")
stopifnot(identical(sp$species, sp$species_boot))

# Supplementary Data 1 = "Common species.xlsx" (made by script 2, with its colours) plus the bootstrap 95% intervals
# of each species' total cover and rank, added as the last four columns.
library(openxlsx)
wb_s1 = loadWorkbook("figures/Common species.xlsx")
s1 = read.xlsx(wb_s1, sheet = 1, check.names = FALSE)
s1_ci = sp %>% slice(1:nrow(s1)) %>%
  # rank 1 = highest ranking, so the "lower" rank bound is the larger number (rank_hi) and the "upper" bound the smaller (rank_lo)
  transmute(species, cov_lo = round(cov_lo, 1), cov_hi = round(cov_hi, 1), rank_upper = round(rank_lo), rank_lower = round(rank_hi))
stopifnot(identical(s1$Species, s1_ci$species))  # same species in the same order
s1_ci = s1_ci %>% select(-species)
names(s1_ci) = c("Total cover 95% CI lower (km2)", "Total cover 95% CI upper (km2)", "Rank 95% CI upper", "Rank 95% CI lower")
writeData(wb_s1, sheet = 1, s1_ci, startCol = ncol(s1) + 1, startRow = 1)
addStyle(wb_s1, sheet = 1, style = createStyle(halign = "center", textDecoration = "bold"),
         rows = 1, cols = ncol(s1) + 1:ncol(s1_ci), gridExpand = TRUE)
setColWidths(wb_s1, sheet = 1, cols = ncol(s1) + 1:ncol(s1_ci), widths = "auto")
saveWorkbook(wb_s1, "figures/Supplementary data 1.xlsx", overwrite = TRUE)

# Prepare for bar graph
sp = sp %>% group_by(prop_group) %>% mutate(total_area = sum(total_cov)) %>% ungroup()

prop_totals = sp %>% filter(!is.na(growth_form)) %>% group_by(prop_group, growth_form) %>% summarise(total_area = sum(total_cov), n = n()) 

prop_totals = prop_totals %>% mutate(growth_form = factor(growth_form, levels = c("forb", "graminoid", "shrub", "shrub tree", "tree")),
                                     prop_group = factor(prop_group, levels = c("90-100%", "50-90%", "10-50%", "0-10%"))) %>% 
  group_by(prop_group) %>% mutate(total_of_block = sum(total_area)) %>% ungroup() %>% mutate(final = total_area/total_of_block*100) %>%
  left_join(boot$bar_ci %>% select(prop_group, growth_form, final_lo, final_hi, n_lo, n_hi) %>%
              mutate(prop_group = factor(prop_group, levels = c("90-100%", "50-90%", "10-50%", "0-10%")),
                     growth_form = factor(growth_form, levels = c("forb", "graminoid", "shrub", "shrub tree", "tree"))),
            by = c("prop_group", "growth_form"))

#prop_totals = prop_totals %>% mutate(prop_group = factor(prop_group, levels = c("90-100%", "50-90%",  "10-50%", "0-10%"  )))
# Dodged rather than stacked so the bootstrap intervals can be shown
p_bar = ggplot(prop_totals, aes(x = prop_group, y = final, fill = growth_form))+
  geom_col(position = position_dodge(width = 0.9))+
  geom_errorbar(aes(ymin = final_lo, ymax = final_hi), position = position_dodge(width = 0.9), width = 0.3)+
  geom_text(aes(y = final_hi, label = n), position = position_dodge(width = 0.9), hjust = -0.3, size = 3)+
  theme_classic(base_size = 11)+
  scale_fill_manual(values = c("darkgreen", "#a13d2d", "orange", "navy"))+
  ylab("Percent of cover per group")+
  xlab("")+
  theme(legend.position = "bottom")+
  labs(fill = "Growth form")+
  coord_flip()
p_bar

# Individual species abundance curves
sp1 = sp %>% mutate(label = ifelse(species %in% c("Acacia aneura", "Triodia pungens", "Senna artemisioides", "Carrichtera annua"), species, NA_character_))
# individual panels
p_gf = ggplot(sp1 %>% filter(!is.na(growth_form)), aes(x = rowid, y = total_cov, colour = growth_form))+
  
  geom_point(, alpha = 0.5)+
  scale_colour_brewer(palette = "Dark2")+
  #scale_x_reverse()+
  
  scale_y_log10(labels = function(x) sapply(x, format, scientific = FALSE, drop0trailing = TRUE, big.mark = ","))+
  
  theme_bw()+
  
  ylab(expression("Cover area per species (km"^2*")"))+
  
  xlab("Species rank")+
  
  labs(colour = "Growth form")+
  
  geom_label_repel(aes(label = label),
                    nudge_x = 3,
                    na.rm = TRUE)+
  theme(legend.position = "none")+
  
  facet_wrap(vars(growth_form))

# Make the main figure

sp = sp %>% mutate(label = ifelse(species %in% c("Acacia aneura", "Rytidosperma setaceum", "Flindersia bennettii"), species, NA_character_))

# Make sure these equal the correct species for the different categories
per_10 = min(sp %>% filter(prop_group == "0-10%") %>% dplyr::select(total_cov))

per_50 = min(sp %>% filter(prop_group == "10-50%") %>% dplyr::select(total_cov))

per_90 = min(sp %>% filter(prop_group == "50-90%") %>% dplyr::select(total_cov))

per_min_cover = min(sp$total_cov)

label_pts = sp %>% filter(!is.na(label), !is.na(growth_form))

# Rare species can drop out of a bootstrap replicate (lower bound 0), so floor the interval at the bottom of the axis
sp = sp %>% mutate(cov_lo = pmax(cov_lo, per_min_cover))

# Smooth the species intervals along rank with loess on the log scale, to draw as a ribbon
smooth_rank = function(y, rank) 10^predict(loess(log10(y) ~ rank, span = 0.1))
sp = sp %>% arrange(rowid) %>% mutate(cov_lo_smooth = pmax(smooth_rank(cov_lo, rowid), per_min_cover),
                                      cov_hi_smooth = smooth_rank(cov_hi, rowid))

thr = boot$threshold_ci

library(ggExtra)

p_abundance = ggplot(sp %>% filter(!is.na(growth_form)), aes(x = rowid, y = total_cov, colour = growth_form))+

  # bootstrap 95% intervals of the thresholds and of each species' cover
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = thr$lo, ymax = thr$hi, fill = "grey60", alpha = 0.3)+

  geom_ribbon(aes(x = rowid, ymin = cov_lo_smooth, ymax = cov_hi_smooth), data = sp, inherit.aes = FALSE, fill = "grey60", alpha = 0.4)+

  geom_point(, alpha = 0.5)+
  
  geom_point(data = label_pts, shape = 1, colour = "black", size = 4, stroke = 1.1) +
  
  scale_colour_manual(values = c("darkgreen", "#a13d2d", "orange", "navy"))+
  
  #scale_x_reverse()+
  
  scale_y_log10(breaks = 10^(-3:4),
                labels = function(x) sapply(x, format, scientific = FALSE, drop0trailing = TRUE, big.mark = ","))+

  theme_bw(base_size = 11)+

  # growth form legend inside the empty bottom left corner (also serves panel C)
  theme(legend.position = "inside", legend.position.inside = c(0.02, 0.02),
        legend.justification = c(0, 0), legend.direction = "vertical",
        legend.title = element_text(size = 14), legend.text = element_text(size = 12),
        legend.key.size = unit(0.7, "cm"))+

  labs(colour = "Growth form")+

  guides(colour = guide_legend(override.aes = list(alpha = 1, size = 5)))+

  ylab(expression("Cover area per species (km"^2*")"))+
  
  xlab("Species rank")+
  
  geom_hline(yintercept=per_10, linetype = "solid")+
  
  geom_hline(yintercept = per_50,  linetype = "solid")+
  
  geom_hline(yintercept = per_90,  linetype = "solid")

p_abundance_1 = ggMarginal(p_abundance, groupFill = T, groupColour = T)



library(ozmaps)
t = ozmap_data("country")
library(sf)
lin <- as.data.frame(st_coordinates(t$geometry))%>% filter(X > 128, X<153.7, Y>-38.8, Y < -10.4)
p = ggplot(data = lin, mapping = aes(x=X, y=Y, group = L2)) +
  geom_polygon(color = "black", fill = "white") +
  coord_quickmap() +
  theme_void()

# Colour has to be a set scale between 1 and 100. 

an = data %>% filter(species == "Acacia aneura") %>% arrange(cover)  # highest cover plotted last (on top)

p_an = p + 
  geom_point(data = an, aes(x = decimalLongitude, y = decimalLatitude, group = veg_group,  fill = cover), shape = 21, size = 3)+
  ggtitle("Acacia aneura")+
  theme(plot.title = element_text(hjust = 0.5, size = 22))+
  scale_fill_gradient2(low = "darkblue", mid = "yellow", high = "darkgreen", midpoint = 50, limits = c(0, 100))+theme(legend.position = "none")



et = data %>% filter(species == "Flindersia bennettii") %>% arrange(cover)  # highest cover plotted last (on top)

p_eta = p + 
  geom_point(data = et, aes(x = decimalLongitude, y = decimalLatitude, group = veg_group,  fill = cover), shape = 21, size = 3)+
  ggtitle("Flindersia bennettii")+
  theme(plot.title = element_text(hjust = 0.5, size = 22))+
  scale_fill_gradient2(low = "darkblue", mid = "yellow", high = "darkgreen", midpoint = 50, limits = c(0, 100))+theme(legend.position = "bottom")

p_et = p_eta+theme(legend.position = "none")

ec = data %>% filter(species == "Rytidosperma setaceum") %>% arrange(cover)  # highest cover plotted last (on top)

p_ec = p + 
  geom_point(data = ec, aes(x = decimalLongitude, y = decimalLatitude, group = veg_group,  fill = cover), shape = 21, size = 3)+
  ggtitle("Rytidosperma setaceum")+
  theme(plot.title = element_text(hjust = 0.5, size = 22))+theme(legend.position = "none")+
  scale_fill_gradient2(low = "darkblue", mid = "yellow", high = "darkgreen", midpoint = 50, limits = c(0, 100))


bs = data %>% filter(species == "Eucalyptus fastigata") %>% arrange(cover)  # highest cover plotted last (on top)

p_bs = p + 
  geom_point(data = bs, aes(x = decimalLongitude, y = decimalLatitude, group = veg_group,  fill = cover), shape = 21, size = 3)+
  ggtitle("Eucalyptus fastigata")+
  theme(plot.title = element_text(hjust = 0.5))+theme(legend.position = "none")+
  scale_fill_gradient2(low = "darkblue", mid = "yellow", high = "darkgreen", midpoint = 50, limits = c(0, 100))


library(cowplot)

# Extract shared colour legend from one of the maps (all use the same scale)
shared_legend = cowplot::get_legend(
  p_eta + theme(legend.position = "bottom") +
    guides(fill = guide_colorbar(title = "Cover (%)", barwidth = 15, barheight = 0.8))
)

maps = plot_grid(p_an, p_ec, p_et, nrow = 1, rel_heights = c(1, 1.2, 1))

maps_with_legend = plot_grid(maps, shared_legend, ncol = 1, rel_heights = c(1, 0.15))

ggsave(maps_with_legend, filename = "figures/Figure 2 maps.pdf", width = 12,
       height = 6, units = "in")



# Maps stacked in a column to the left of the abundance curve (the curve's lower left is now taken by the error ribbon)
map_title = theme(plot.title = element_text(hjust = 0.5, size = 11, face = "italic"))

# smaller plot points for the narrow map column
small_map = function(p) {
  p$layers[[length(p$layers)]]$aes_params$size = 1.5
  p + map_title
}

legend_col = cowplot::get_legend(
  p_eta + theme(legend.position = "bottom") +
    guides(fill = guide_colorbar(title = "Cover (%)", title.position = "top", title.hjust = 0.5, barwidth = 8, barheight = 0.6))
)

maps_col = plot_grid(small_map(p_an), small_map(p_ec), small_map(p_et), legend_col,
                     ncol = 1, rel_heights = c(1, 1, 1, 0.4))

# A = maps, blank column for species photographs (added afterwards), B = abundance curve, C = growth form bars
# Growth form legend is shown inside panel B, so drop it from panel C
final_p = cowplot::plot_grid(maps_col, NULL, p_abundance_1, p_bar + theme(legend.position = "none"), nrow = 1,
                             labels = c("A", "", "B", "C"), rel_widths = c(0.3, 0.25, 0.8, 0.45))


ggsave(final_p, filename = "figures/Figure 2.pdf", width = 16, height = 7)
ggsave(final_p, filename = "figures/Figure 2.jpg", width = 16, height = 7, dpi = 300, bg = "white")
final_p

# four panels
cowplot::plot_grid(p_abundance, p_gf,  p_bar, labels = c("A", "B", "C", "D"))

# look to see what proportion are native and non_native at some point
# Extra species plots if needed
  ap = data %>% filter(species == "Melaleuca viridiflora")
  
  p + 
    geom_point(data = ap, aes(x = decimalLongitude, y = decimalLatitude, group = veg_group,  fill = cover, size = area_per_plot), shape = 21)+
    ggtitle("Melaleuca viridiflora")+
    theme(plot.title = element_text(hjust = 0.5))
  
  
  tr = data_genus %>% filter(genus == "Triodia") 
  
  p + 
    geom_point(data = tr, aes(x = decimalLongitude, y = decimalLatitude, group = genus,  fill = cover, size = area_per_plot), shape = 21) +
    ggtitle("Triodia")+
    theme(plot.title = element_text(hjust = 0.5))
  
  
  ac = data_genus %>% filter(genus == "Senna")
  
  p + 
    geom_point(data = ac, aes(x = decimalLongitude, y = decimalLatitude, group = genus,  fill = cover, size = area_per_plot), shape = 21) +
ggtitle("Senna")+
    theme(plot.title = element_text(hjust = 0.5))
  
# Look at relationship between contribution of plot abundance and contribution of land area 
 
  # log(total cover area) = k1log(mean or median%cover) + k2log(area where present) + error
  names(data)
  lin_mod = data %>% group_by(species) %>% summarise(median_cover_l = log10(median(cover, na.rm = T)),
                                                     mean_cover_l = mean(cover, na.rm = T),
                                                     median_area_where_present = median(area_per_plot, na.rm = T),
                                                     total_area_where_present = sum(area_per_plot, na.rm = T),
                                                     n = n()) %>% left_join(sp %>% select(species, total_cov)) %>% filter(!is.na(total_cov), !is.infinite(median_cover_l))
  
  model = lm(log10(total_cov) ~ median_cover_l  + log10(total_area_where_present) + log10(n), data = lin_mod)
  summary(model)
  
  
  