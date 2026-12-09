################################################################################################
# This code reads in HAVplot data and prepares cover and abundance data for further analysis
###############################################################################################

# load packages
library(sf)
library(tidyverse)
library(ozmaps)

# Make a huge table with all of HAVplot
a = left_join(read_csv("Data standardisation/raw HAVplot data/plotObservation.csv"), read_csv("Data standardisation/raw HAVplot data/project.csv")) %>% 
  left_join(read_csv("Data standardisation/manual standardisation input files/aggregateOrganismObservation_cover_standardised_full.csv")) %>% 
  left_join(read_csv("Data standardisation/raw HAVplot data/plot.csv")) %>% 
  # there are some plot details without any species data
  filter(!is.na(scientificName))

# make a table of just plot data
all = left_join(read_csv("Data standardisation/raw HAVplot data/plot.csv"), read_csv("Data standardisation/raw HAVplot data/project.csv")) #%>% filter(plotID %in% a$plotID)

# Filter to just plots that have Vegetative plants (as opposed to perennials only)
a4 = a %>% filter(taxonomicScope == "vascular plants")
all_c_vp = all %>% filter(plotID %in% a4$plotID)

# Plots that have an area
a5 = a4 %>% filter(!is.na(area))
all_c_vp_a = all_c_vp %>% filter(plotID %in% a5$plotID)

# Plots that have an area less than 20,000 m2

a6 = a5 %>% filter(area < 20000)
all_c_vp_a_p = all_c_vp_a %>% filter(plotID %in% a6$plotID)


##################################################################################
# Now filter to just plots where more than 90% of growth forms are known

mg = a6 %>% group_by(plotObservationID) %>% summarise(missing = length(which(is.na(value_used)))/n())
test6 = a6 %>% filter(plotObservationID %in% mg$plotObservationID[mg$missing < 0.1])

################################################################################################################################

# Plots where total species are identified to the genus level 10% of the time
# (applied per plot visit; filtering on plotID kept failing visits whenever another visit of the same plot passed)
a7 = a6 %>% filter(plotObservationID %in% test6$plotObservationID)
all_c_vp_a_p_s = all_c_vp_a_p %>% filter(plotID %in% a7$plotID)

# Add NVIS7 classifications to the plots
library(raster)
library(sp)
library(terra)

r <- terra::rast("Veg_data/NVIS_V7_0_AUST_RASTERS_EXT_ALL/NVIS_V7_0_AUST_EXT.gdb")

# Using GDA94 - the best we can do from HAVplot
coords <- st_as_sf(all_c_vp_a_p_s, coords = c("decimalLongitude", "decimalLatitude"), crs = 4283)

# extract vegetation types
levels = raster::extract(r, coords) %>% rename(veg_subgroup = NVIS7_0_AUST_EXT_MVS_ALB, veg_group = NVIS7_0_AUST_EXT_MVG_ALB)

all_c_vp_a_p_s_n = all_c_vp_a_p_s %>% mutate(ID = 1:nrow(all_c_vp_a_p_s)) %>% left_join(levels)

###########################################
# Condensing repeats by supplying a unique coordinates id number
all_c_vp_a_p_s_n = all_c_vp_a_p_s_n %>% group_by(decimalLatitude, decimalLongitude) %>% mutate(unique_coordinates_no = cur_group_id()) %>% ungroup()
a8 = a7 %>% left_join(all_c_vp_a_p_s_n %>% dplyr::select(plotID, veg_group, veg_subgroup, unique_coordinates_no))

# Keep only the most recent survey at every location (unique coordinates), whether it is a repeat visit to the same
# plot or a different plot at the same coordinates. Where several surveys at a location share the latest date, keep
# the one with the most species records (the most complete survey), then the first plotObservationID.
# (Previously only repeat visits to the same plotID were condensed; other plots at the same coordinates were all kept
# and each received the full land area of the location in the spatial step.)
latest = a8 %>% count(unique_coordinates_no, plotObservationID, obsStartDate, name = "n_records") %>%
  arrange(unique_coordinates_no, desc(obsStartDate), desc(n_records), plotObservationID) %>%
  distinct(unique_coordinates_no, .keep_all = TRUE)
a8 = a8 %>% filter(plotObservationID %in% latest$plotObservationID)

all_c_vp_a_p_s_n = all_c_vp_a_p_s_n %>% filter(plotID %in% a8$plotID)
# Take out problematic plots
to_exclude = read_csv("Data standardisation/manual standardisation input files/excluded_plots_high_cover.csv")

# remove weird plots and observations

a9 = a8 %>% mutate(mean_conversion = ifelse(mean_conversion < 0, .1, mean_conversion)) %>% 
  filter(abundanceValue != "10020") %>% filter(!plotID %in% to_exclude$plotID)

all_c_vp_a_p_s_n_t = all_c_vp_a_p_s_n %>% filter(plotID %in% a9$plotID)

# remove plots pre 1980
a10 = a9 %>% mutate(year = as.numeric(str_extract(obsStartDate, "^[0-9]+"))) %>% filter(year > 1980)

all_c_vp_a_p_s_n_t_y = all_c_vp_a_p_s_n_t %>% filter(plotID %in% a10$plotID)
######################################################################################

# massive issue is that there are multiple natives and growth forms when you condense the infraspecific taxa. Fix up lower down


# Keep species-level records and genus-level records (genus-level records count towards genus totals but not species
# totals; species totals filter on !is.na(species) downstream). Drop records with no accepted name and family-level IDs
# (first word not an APC genus).
apc_genera = read_csv("Data standardisation/manual standardisation input files/APC-taxon-2025-04-14-5256.csv") %>%
  filter(taxonRank == "Genus") %>% pull(canonicalName) %>% unique()
a10 = a10 %>% mutate(genus = word(cleaned_name, 1))

a11 = a10 %>% filter(!is.na(species) | genus %in% apc_genera)

all_c_vp_a_p_s_n_t_y_i = all_c_vp_a_p_s_n_t_y %>% filter(plotID %in% a11$plotID)

# remove plots without a veg subgroup
a12 = a11 %>% filter(!is.na(veg_subgroup))
all_c_vp_a_p_s_n_t_y_i_v = all_c_vp_a_p_s_n_t_y_i %>% filter(plotID %in% a12$plotID)




a12 = a12 %>% group_by(plotID) %>% mutate(total_plot_cover = sum(mean_conversion)) %>% ungroup()

# Then make neat_species_cover object
# clean up dataframe

df = a12 %>% dplyr::select(HAVPlotDataSource, 
                            plotID, 
                            decimalLongitude,
                            decimalLatitude,
                            shape,
                            area,
                            veg_group,
                            veg_subgroup,
                            unique_coordinates_no, 
                            obsStartDate, 
                            abundanceUnits,
                            verbatimScientificName,
                            cleaned_name,
                            genus,
                            species,
                            native_anywhere_in_aus = establishment_means,
                            abundanceValue, 
                            cat_cover = `Standardised value`, 
                            cover = mean_conversion, 
                            conversion_method = mean_value_type,
                            growth_form = value_used,
                           total_plot_cover)
# (Senna artemisioides hybrid subspecies, Acaena x ovina and phrase-name species are now handled in
#  1_standardise_cover_and_taxonomy.R; the old override that made any name containing "(" a species is removed,
#  because genus-level names such as "Lolium sp. [Lolium sp. (annual)]" contain brackets.)



# Remove plots outside NSW/QL/SA/NT
df = df %>% filter(decimalLongitude > 129, decimalLongitude<153.7, decimalLatitude>-39.3, decimalLatitude < -10.4)

all_c_vp_a_p_s_n_t_y_i_v_outside = all_c_vp_a_p_s_n_t_y_i_v %>% filter(plotID %in% df$plotID)

# Store for other uses
write_csv(df, "cleaned plot data/neat_species_cover.csv")

write_csv(all_c_vp_a_p_s_n_t_y_i_v_outside, "cleaned plot data/cleaned_plots.csv")



# Store breakdown table
# species_count: unique taxon names (cleaned_name) for the first six steps, accepted species (excluding genus-level records) after that
n_sp = function(x) n_distinct(x, na.rm = TRUE)
plot_filtering = data.frame(property = c(   "Full floristics and cover",      "Area recorded",            "Area < 20000 m2",               "At least 90% of records with a known growth form","Condense plots with the same coordinates", "Remove questionable plots", "After 1980",             "Remove records without an accepted genus or species name", "without an NVIS vegetation group assigned", "Within study area"),
                            species_count = c(n_sp(a4$cleaned_name), n_sp(a5$cleaned_name),  n_sp(a6$cleaned_name), n_sp(a7$cleaned_name),    n_sp(a8$cleaned_name),  n_sp(a9$cleaned_name), n_sp(a10$species), n_sp(a11$species), n_sp(a12$species), n_sp(df$species)),
                            plot_count =   c(nrow(all_c_vp),                   nrow(all_c_vp_a),           nrow(all_c_vp_a_p),            nrow(all_c_vp_a_p_s),         nrow(all_c_vp_a_p_s_n),                      nrow(all_c_vp_a_p_s_n_t),   nrow(all_c_vp_a_p_s_n_t_y), nrow(all_c_vp_a_p_s_n_t_y_i),     nrow(all_c_vp_a_p_s_n_t_y_i_v),    nrow(all_c_vp_a_p_s_n_t_y_i_v_outside)))

write_csv(plot_filtering, "figures/plot_filtering_table.csv", na = "")
