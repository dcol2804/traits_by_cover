
## Bootstrap uncertainty for Figure 2 A and B.
# Spatial block bootstrap of the whole cover pipeline (script 2 -> script 3), so that the
# uncertainty carries through to ranks, the 10/50/90% thresholds and the growth form shares.
# 1. Plots are resampled in 1 degree grid cell blocks (plots are spatially clustered).
# 2. Area is re-allocated within each NVIS veg_type so that the mapped area of each veg type is conserved.
# 3. Optionally, cover values that were modelled from a cover range are redrawn within that range.
# Output: cleaned plot data/bootstrap_fig2.rds, read by 4_Abundance_curve.R

library(tidyverse)

B = 999
block_size = 1 # degrees
cover_uncertainty = TRUE
cover_precision = 2 # alpha + beta of the beta distribution used to redraw converted cover values (assumed; small = wide)
set.seed(42)

df = read_csv("cleaned plot data/individual_species_data.csv",
              col_select = c(plotID, decimalLongitude, decimalLatitude, veg_group, veg_type, genus, species,
                             native_anywhere_in_aus, abundanceUnits, abundanceValue, cover, conversion_method, growth_form, area_per_plot)) %>%
  filter(!is.na(species), !veg_group %in% c("Unknown/no data", "Cleared, non-native vegetation, buildings"), !is.na(veg_group), !is.na(area_per_plot)) %>%
  mutate(total_area_obs = replace_na(area_per_plot*cover/100, 0))

# Species grouping identical to cov in 2_Calculate percentiles.R, so group ids follow the summarise order
df = df %>% group_by(growth_form, genus, species, native_anywhere_in_aus) %>% mutate(sp_id = cur_group_id()) %>% ungroup()

species_tab = df %>% group_by(sp_id, growth_form, genus, species, native_anywhere_in_aus) %>%
  summarise(total_cov = sum(total_area_obs), .groups = "drop")

# Plot level table: one area per plot
plots = df %>% distinct(plotID, decimalLongitude, decimalLatitude, veg_type, area_per_plot) %>%
  mutate(block = paste(floor(decimalLongitude/block_size), floor(decimalLatitude/block_size)),
         block_id = as.integer(factor(block)),
         veg_id = as.integer(factor(veg_type)))
stopifnot(!any(duplicated(plots$plotID)))

plot_idx = match(df$plotID, plots$plotID)
veg_area = as.vector(rowsum(plots$area_per_plot, plots$veg_id, reorder = TRUE))
n_blocks = max(plots$block_id)

# Cover ranges for values that were converted (growth_form_mean, McNellie et al. 2019) from a range e.g. "1-5"
rng = str_match(df$abundanceValue, "^\\s*(\\d+\\.?\\d*)\\s*-\\s*(\\d+\\.?\\d*)\\s*$")
# (only percent cover classes; "1-10" under individuals (Braun-Blanquet) is a count of plants, not a cover range)
draw_cover = cover_uncertainty & df$conversion_method %in% c("growth_form_mean") & df$abundanceUnits %in% c("percent cover (Braun-Blanquet)", "percent cover (cover class)") &
  !is.na(rng[, 2]) & !is.na(df$cover)
cover_lo = as.numeric(rng[draw_cover, 2])
cover_hi = as.numeric(rng[draw_cover, 3])
cover_fixed = df$cover[draw_cover]
area_draw = df$area_per_plot[draw_cover]
# position of the converted (McNellie) value within its range, used as the mean of the redraw
cover_m = pmin(pmax((cover_fixed - cover_lo)/(cover_hi - cover_lo), 0.001), 0.999)

# Growth form recode as in 4_Abundance_curve.R
gf = species_tab$growth_form
gf = case_when(gf %in% c("climber_herbaceous", "fern") ~ "forb",
               gf == "climber_woody" ~ "shrub",
               gf %in% c("palmoid", "shrub tree") ~ "tree",
               TRUE ~ gf)
gf_levels = c("forb", "graminoid", "shrub", "tree")
group_levels = c("90-100%", "50-90%", "10-50%", "0-10%")

# Everything figure 2 needs from one vector of species totals
summarise_rep = function(total) {
  ord = order(-total)
  pct = cumsum(total[ord])/sum(total)*100
  grp = case_when(pct < 10 ~ "0-10%",
                  pct > 10 & pct < 50 ~ "10-50%",
                  pct > 50 & pct < 90 ~ "50-90%",
                  pct > 90 ~ "90-100%")
  rank = integer(length(total)); rank[ord] = seq_along(ord)
  prop_group = character(length(total)); prop_group[ord] = grp

  thresholds = sapply(c("0-10%", "10-50%", "50-90%"), function(g) min(total[prop_group == g]))

  keep = !is.na(gf) & !is.na(prop_group)
  bar = tibble(prop_group = prop_group[keep], growth_form = gf[keep], total = total[keep]) %>%
    group_by(prop_group, growth_form) %>% summarise(total_area = sum(total), n = n(), .groups = "drop") %>%
    group_by(prop_group) %>% mutate(final = total_area/sum(total_area)*100) %>% ungroup() %>%
    complete(prop_group = group_levels, growth_form = gf_levels, fill = list(total_area = 0, n = 0L, final = 0))

  list(rank = rank, thresholds = thresholds, bar = bar)
}

point = summarise_rep(species_tab$total_cov)

tot_mat = matrix(NA_real_, nrow(species_tab), B)
rank_mat = matrix(NA_integer_, nrow(species_tab), B)
thr_mat = matrix(NA_real_, B, 3, dimnames = list(NULL, names(point$thresholds)))
bar_list = vector("list", B)
lost_area = numeric(B)

base_contrib = df$total_area_obs

for (b in 1:B) {
  # Block resampling: each block is drawn k times
  k_block = tabulate(sample.int(n_blocks, n_blocks, replace = TRUE), n_blocks)
  kp = k_block[plots$block_id]

  # Rescale within veg type so the mapped area of each veg type is conserved
  boot_area = as.vector(rowsum(kp*plots$area_per_plot, plots$veg_id, reorder = TRUE))
  scale_v = ifelse(boot_area > 0, veg_area/boot_area, 0)
  mult = kp*scale_v[plots$veg_id]
  lost_area[b] = sum(veg_area[boot_area == 0])/sum(veg_area)

  contrib = base_contrib
  if (cover_uncertainty) {
    # Redraw each converted value from a beta distribution on its range whose mean is the converted value, so the
    # mean is kept exactly. (The previous uniform shift clipped at the range limits biased cover upwards, e.g. +80%
    # for forbs in the 0-5 class, because the converted values sit near the bottom of their ranges.)
    cov_b = cover_lo + (cover_hi - cover_lo)*rbeta(length(cover_m), cover_precision*cover_m, cover_precision*(1 - cover_m))
    contrib[draw_cover] = area_draw*cov_b/100
  }

  total = as.vector(rowsum(contrib*mult[plot_idx], df$sp_id, reorder = TRUE))
  rep_out = summarise_rep(total)

  tot_mat[, b] = total
  rank_mat[, b] = rep_out$rank
  thr_mat[b, ] = rep_out$thresholds
  bar_list[[b]] = rep_out$bar %>% mutate(rep = b)

  if (b %% 50 == 0) message("rep ", b, " of ", B)
}

q = function(x, p) apply(x, 1, quantile, probs = p, na.rm = TRUE, names = FALSE)

# rowid matches species_percent_cover.csv (same arrange(desc(total_cov)) on the same group order)
species_ci = species_tab %>%
  mutate(rank = point$rank,
         cov_lo = q(tot_mat, 0.025), cov_med = q(tot_mat, 0.5), cov_hi = q(tot_mat, 0.975),
         rank_lo = q(rank_mat, 0.025), rank_hi = q(rank_mat, 0.975)) %>%
  arrange(desc(total_cov)) %>% rowid_to_column() %>% select(-sp_id)

# Thresholds and growth form shares are biased upwards in the bootstrap (duplicated blocks put the same
# cover on fewer species), so their intervals are shifted by the bias (bootstrap median - point estimate).
# Raw percentile intervals are kept as *_raw.
threshold_ci = tibble(prop_group = names(point$thresholds), value = point$thresholds,
                      lo_raw = apply(thr_mat, 2, quantile, 0.025), med = apply(thr_mat, 2, median), hi_raw = apply(thr_mat, 2, quantile, 0.975)) %>%
  mutate(lo = pmax(lo_raw - (med - value), 0), hi = hi_raw - (med - value))

bar_ci = bind_rows(bar_list) %>% group_by(prop_group, growth_form) %>%
  summarise(final_lo_raw = quantile(final, 0.025), final_med = median(final), final_hi_raw = quantile(final, 0.975),
            n_lo_raw = quantile(n, 0.025), n_med = median(n), n_hi_raw = quantile(n, 0.975), .groups = "drop") %>%
  left_join(point$bar %>% select(prop_group, growth_form, final, n), by = c("prop_group", "growth_form")) %>%
  mutate(final_lo = pmin(pmax(final_lo_raw - (final_med - final), 0), 100), final_hi = pmin(pmax(final_hi_raw - (final_med - final), 0), 100),
         n_lo = pmax(n_lo_raw - (n_med - n), 0), n_hi = n_hi_raw - (n_med - n))

# Check: point estimates reproduce script 2
check = read_csv("cleaned plot data/species_percent_cover.csv", col_select = c(rowid, species, total_cov), show_col_types = FALSE)
stopifnot(identical(check$species, species_ci$species), isTRUE(all.equal(check$total_cov, species_ci$total_cov)))

summary(lost_area)

saveRDS(list(species_ci = species_ci, threshold_ci = threshold_ci, bar_ci = bar_ci,
             meta = list(B = B, block_size = block_size, cover_uncertainty = cover_uncertainty, cover_precision = cover_precision, lost_area = lost_area)),
        "cleaned plot data/bootstrap_fig2.rds")
