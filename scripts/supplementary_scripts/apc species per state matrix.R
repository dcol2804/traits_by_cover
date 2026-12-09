library(tidyverse)

#new script
apc <- read_csv("Supplementary/APC-taxon-2025-04-14-5256.csv")
apc_species <- filter(apc, taxonRank == "Species",taxonomicStatus=="accepted",nameType=="scientific")

#seperate the states
sep_state_data <-
  str_split(unique(apc_species$taxonDistribution), ",")

#get unique places
all_codes <- unique(str_trim(unlist(sep_state_data)))
apc_places <- unique(word(all_codes[!is.na(all_codes)], 1, 1))

#make a table to fill in
data.frame(col.names = apc_places)
species_df <- tibble(species = apc_species$scientificName)
for (i in 1:length(apc_places)) {
  species_df <- bind_cols(species_df, NA)
}
names(species_df) <- c("species", apc_places)

#look for all possible entries after each state
state_parse_and_add_column <- function(species_df, state, apc_species){
  print(all_codes[grepl(state,all_codes)]) # checking for weird ones
  species_df[,state] <- case_when(
    grepl(paste0("\\b",state," \\(uncertain origin\\)"), apc_species$taxonDistribution) ~ "uncertain origin",
    grepl(paste0("\\b",state," \\(naturalised\\)"), apc_species$taxonDistribution) ~ "naturalised",
    grepl(paste0("\\b",state," \\(doubtfully naturalised\\)"), apc_species$taxonDistribution) ~ "doubtfully naturalised",
    grepl(paste0("\\b",state," \\(native and naturalised\\)"), apc_species$taxonDistribution) ~ "native and naturalised",
    grepl(paste0("\\b",state," \\(formerly naturalised\\)"), apc_species$taxonDistribution) ~ "formerly naturalised",
    grepl(paste0("\\b",state," \\(presumed extinct\\)"), apc_species$taxonDistribution) ~ "presumed extinct",
    grepl(paste0("\\b",state," \\(native and doubtfully naturalised\\)"), apc_species$taxonDistribution) ~ "native and doubtfully naturalised",
    grepl(paste0("\\b",state," \\(native and uncertain origin\\)"), apc_species$taxonDistribution) ~ "native and uncertain origin",
    grepl(paste0("\\b",state), apc_species$taxonDistribution) ~ "native", #no entry = native, it's important this is last in the list
    TRUE ~ "not present"
  )
  return(species_df)
}

#bug checking
#species_df<-state_parse_and_add_column(species_df,"LHI",apc_species)
#species_df<-state_parse_and_add_column(species_df,"HI",apc_species)

#go through the states one by one
for (i in 1:length(apc_places)){
  species_df <- state_parse_and_add_column(species_df,apc_places[i],apc_species)
}



#add column for species name without author name, and merge with species_df (from this point on this is the same script as the original)

x<-dplyr::select(apc_species, scientificName, canonicalName)

new_x<-x %>% 
  rename(
    species = scientificName
  )

big_species_df<-dplyr::left_join(species_df,new_x,by="species")

big_species_df2 <- big_species_df[, c(1, 20, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19)]
big_species_df2

final_matrix<-big_species_df2 %>% dplyr::select(canonicalName, NT, Qld, NSW, Vic, SA) 

# Get the growth form counts for these species!!! 
library(austraits)
a = load_austraits(version = "6.0.0")
gf = (a %>% extract_dataset(dataset_id = "Wenk_2022"))$traits %>% filter(trait_name == "woodiness_detailed")
gf1 = gf %>% select(taxon_name, value) %>% unique()

#####

# Now download Atlas Counts

library(galah)
galah_config(email = "your-email@example.com", atlas = "Australia")  # replace with the email you registered with the ALA
galah_config(atlas = "Atlas of Living Australia")
galah_config(directory = "ALA_galah_repo")

split_dataframe_with_split <- function(df, chunk_size = 100) {
  # Create grouping variable
  groups <- rep(1:ceiling(nrow(df) / chunk_size), each = chunk_size, length.out = nrow(df))
  
  # Split the dataframe
  return(split(df, groups))
}

# I want to look up species counts that I don't yet have. 

# This is to get mostly non-native that I didn't get the first time. For publication of the code, I'll have to fix this up. 

extras = final_matrix 
extras[extras == "not present"] = NA
extras = extras %>% filter(!if_all(2:6, is.na)) %>% filter(!canonicalName %in% c("Erythrina afra","Erica afra", "Ctenodon brasilianus"))

extras = extras %>% filter(!canonicalName %in% read_csv("occurrence_counts_AVH.csv")$species_name)

ALA_species = split_dataframe_with_split(extras) 

out = data.frame()

for (i in 1:length(ALA_species)){

  x = ALA_species[[i]]

AVH1 = galah_call() |>
  identify(x$canonicalName) |>
  apply_profile(AVH) |>
  select(counts, group = "taxonomy") |>
  atlas_species()

out = rbind(out, AVH1)

}

write_csv(out, "Supplementary/occurrence_counts_AVH.csv")



out = read_csv("Supplementary/occurrence_counts_AVH.csv")

out1 = unique(out) %>% left_join(gf1 %>% dplyr::select(species_name = taxon_name, value) %>% unique()) %>% 
  mutate(woodiness = ifelse(str_detect(value, c("herbaceous|woody_root")), "herbaceous", "woody")) %>% 
  filter(!duplicated(species_name))
## ONLY 4 SPECIES ARE DUPLICATED SO PROCEDE

# We want to read in the neat species cover, filter to native and join on the sp object which has the numbers of plots. 
df = read_csv("Data interpolating between plots/neat_species_cover.csv") %>% mutate(woodiness = ifelse(growth_form %in% c("herb", "graminoid", "fern", "climber_herbaceous"), "herbaceous", "woody"),
                                                                                    woodiness = ifelse(is.na(growth_form), NA,woodiness))
df = df %>% filter(native_anywhere_in_aus == "native") %>% filter(!is.na(MAT))

####################################################################
calculate_climate_limits <- function(data) {
  data %>%
    group_by(species, woodiness) %>%
    summarise(
      total_n = n(),
      g_5 = length(which(cover > 5)),
      g_25 = length(which(cover >25)),
      min_temp = min(MAT, na.rm = T),
      #min_temp = quantile(MAT, 0.01, na.rm = TRUE),
      min_precip = min(MAP, na.rm = T),
      #min_precip = quantile(MAP, 0.01, na.rm = TRUE),
      median_temp = median(MAT, na.rm = T),
      median_precip = median(MAP, na.rm = T),
      max_temp = max(MAT, na.rm = T),
      #max_temp = quantile(MAT, 0.99, na.rm = TRUE),
      max_precip = max(MAP, na.rm = T),
      #max_precip = quantile(MAP, 0.99, na.rm = TRUE),
      temp_range = max_temp - min_temp,
      precip_range = max_precip - min_precip,
      .groups = 'drop'
    )
}


sp = calculate_climate_limits(df) %>% unique()
test = sp %>% filter(!species %in% out1$species_name) # 276 not in ALA
test1 = sp %>% filter(!species %in% final_matrix$canonicalName) #137 not in APC
sp = sp %>% filter(!species %in% test$species, !species %in% test1$species)

## Output will be a table of herbs and woodies

## total species in this part of Australia, 
# Can't be in table in this format
sp = sp %>% left_join(out1 %>% dplyr::select(species = species_name, count), by = "species") %>% unique()

# Store this 
write_csv(sp, "Supplementary/final_species_list.csv")


# Make your table

tab = sp %>% group_by(woodiness) %>% summarise(
  
  n = n()
  
)
library(presenter)
# total in Havplot with cover data, mean number of observations for species that are not in Havplot and 
all_species = out1 %>% filter(!is.na(woodiness)) %>% group_by(woodiness) %>% summarise(
  
  `Total number of species (All species)` = n(),
  `AVH occurrence record count (All species)` = median(count)
  
  ) %>% pivot_summary() 

names(all_species) = all_species[1,]
all_species = all_species[-1,]


# The number that are in havplot
in_hp = sp %>% group_by(woodiness) %>% filter(!is.na(woodiness)) %>% summarise(
  
  `Total number of species (HAVplot)` = n(),
  `AVH occurrence record count (HAVplot)` = median(count),
  `HAVplot cover record count (HAVplot)` = median(total_n)
  
) %>% pivot_summary() 

names(in_hp) = in_hp[1,]
in_hp = in_hp[-1,]


sp_20 = sp %>% filter(total_n >19) %>% filter(!is.na(woodiness)) %>% group_by(woodiness) %>% summarise(
  
  `Total number of species (>20)` = n(),
  `AVH occurrence record count (>20)` = median(count),
  `HAVplot cover record count (>20)` = median(total_n),
  `Records Over 5% cover (>20)` = median(g_5),
  `Records Over 25% cover (>20)` = median(g_25),
  `Temperature range (C) (>20)` = median(temp_range),
  `Precipitation range (ml) (>20)` = median(precip_range)
  
) %>% pivot_summary() 

names(sp_20) = sp_20[1,]
sp_20 = sp_20[-1,]


## Table called "How rare is local abundance in the dataset?"
final_table = rbind(all_species, in_hp, sp_20) %>% rename(` ` = woodiness)

write_csv(final_table, "Supplementary/final_table.csv")

# I would like to find a list of WA species and save it
WA_species = big_species_df2 %>% dplyr::select(canonicalName, WA, Tas) %>% filter_all(any_vars(str_detect(., pattern = "native")))

write_csv(WA_species, "abundance_range/WA_Tas_sp.csv")
# Then the median number of cover observations above 5% of the plot for herbs and 25% of the plot for woodies per species.
# Also the median range size for temp and precip

# this will tell us the rough proportion of occurrence for every cover datapoint in HAVplot. 

# It will also communicate how the species in this paper are a special subset of most species which are rare and where the abundant centre hypothesis falls down.

# Then subset to the number of species that have adequate bin sampling? 

# Or that have their full range encompassed in Australia - i.e range edges are within the land mass of Australia. 
# 
# I want to filter to species that have range edges within reasonable sized bins of Australian climate.

# So their max range is less than the cutoff bin I choose and min is greater than the cutoff bin I choose. 
# same with precip. 
# Choose the bins
# precip: between 200 and 2000 mls
# MAT: between 9 and 29 degrees. 
#
sp_aus = sp %>% filter(min_temp > 10 & max_temp < 28 & min_precip > 300 & max_precip < 1900) %>% filter(total_n >19) %>% group_by(woodiness) %>% summarise(
  
  n_species = n(),
  med_occ = median(count),
  med_hp = median(total_n),
  med_5 = median(g_5),
  med_25 = median(g_25),
  med_range_MAT = median(temp_range),
  med_range_precip = median(precip_range)
  
)

###





# I also want to see if species that do display abundant centre in one plane also display it in another. Or are they too narrow? 



