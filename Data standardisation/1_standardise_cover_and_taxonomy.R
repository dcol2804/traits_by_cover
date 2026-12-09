
###########################################
### This code takes the raw data from Havplot and creates:
### 1. a standardised ordinal value and a standardised continuous value for cover
### 2. a growth form for as many species as possible. 
### This includes inferring growth forms for genus level IDs based on everything in the genus having the same growth form


# Make standardised values for the observations, before you start filtering for whether the plots are good or not. 

library(tidyverse)

a = read_csv("Data standardisation/raw HAVplot data/aggregateOrganismObservation.csv")

# Lookup for Braun-Blanquet style values: the standard cover class of every value, plus an exact cover for single numbers.
# Values with growth-form specific means (bb_* columns, from McNellie et al. 2019) get their cover further down, once growth form is known.
tog = read_csv("Data standardisation/manual standardisation input files/standardised_values_for_ranges.csv") %>%
  dplyr::select(abundanceValue, `Standardised value`, mean_conversion) %>%
  mutate(mean_value_type = ifelse(is.na(mean_conversion), NA, "exact_from_table"))

a3 = 
  rbind(
    #   Continuous numeric percentages ("percent" is only used by one dataset, for percent cover)
    a %>% filter(abundanceUnits %in% c("percent cover", "percent")) %>% mutate(abundanceValue = as.numeric(abundanceValue)) %>%
      mutate(`Standardised value` = case_when(abundanceValue <= 5 ~ "0-5",
                                              abundanceValue > 5 & abundanceValue <=25 ~ "5-25",
                                              abundanceValue >25 & abundanceValue <= 50 ~ "25-50", 
                                              abundanceValue >50 & abundanceValue <= 75 ~ "50-75",
                                              abundanceValue > 75 ~ "75-100"),
             mean_conversion = abundanceValue,
             mean_value_type = "exact"),
    
    # ordinal categories based on the lookup table (Braun-Blanquet and other cover-class scales)
    a %>% filter(abundanceUnits %in% c("percent cover (Braun-Blanquet)", "percent cover (cover class)")) %>% left_join(tog, by = "abundanceValue"),
    
    # only those covers that quantify individuals
    a %>% filter(abundanceUnits == "individuals (Braun-Blanquet)") %>% mutate(`Standardised value` = "0-5", mean_conversion = NA, mean_value_type = NA)
    
  ) %>% mutate(`Standardised value` = ifelse(is.na(`Standardised value`), abundanceValue, `Standardised value`),
               `Standardised value` = ifelse(`Standardised value` %in% c("0-1", "0-2", "0-4"), "0-5", `Standardised value`))



# Taxonomic standardisation
# name_key is the cleaned name that is sent to APCalign; the result is joined back on name_key (joining on the raw
# verbatim name lost every name the cleaning had changed: ~5,500 records).
# - a few names are latin-1 encoded (non-breaking space, hybrid sign): convert, then use a plain space / " x "
# - "Genus a/b" (one of two species) is only known to genus: send "Genus sp."
clean_name = function(v) {
  v = ifelse(validUTF8(v), v, iconv(v, "latin1", "UTF-8"))
  v = str_replace_all(v, "\u00a0", " ")                   # non-breaking space
  v = str_replace_all(v, "\u00d7", " x ")                 # hybrid sign
  v = ifelse(str_detect(v, "/"), paste(word(v, 1), "sp."), v)
  v = gsub("<-->|\\(leaf traits are based on phyllodes\\)|�|[Uu]nknown|unidentified", "", v)
  str_squish(v)
}
a3 = a3 %>% mutate(name_key = clean_name(verbatimScientificName))
sp = unique(a3$name_key[!is.na(a3$name_key) & a3$name_key != ""])

library(APCalign)

# Use the same APC/APNI release that AusTraits 7.0.0 was built with (APCalign taxonomic resources "2025-04-15"; see
# austraits metadata related_identifiers), so plot names and AusTraits names follow the same taxonomy. The default
# (latest) release renamed e.g. Eragrostis australasica to Sporobolus ramiger, which then had no AusTraits match.
apc_resources = load_taxonomic_resources(version = "2025-04-15")
sp_aligned = create_taxonomic_update_lookup(sp, resources = apc_resources)
sp_aligned1 = update_taxonomy(aligned_data = sp_aligned, taxonomic_splits = "most_likely_species", resources = apc_resources)

# So get the accepted name. If blank, aligned name. If still blank, its blank. 
sp_aligned2 = sp_aligned1 %>% dplyr::select(original_name:accepted_name, aligned_reason) %>% 
  mutate(cleaned_name = ifelse(is.na(accepted_name), aligned_name, accepted_name)) %>%
  distinct(original_name, cleaned_name)
stopifnot(!any(duplicated(sp_aligned2$original_name)))  # one name per key, so the join cannot duplicate records

n_before = nrow(a3)
a3 = a3 %>%
  left_join(sp_aligned2 %>% dplyr::select(name_key = original_name, cleaned_name), by = "name_key")
stopifnot(nrow(a3) == n_before)


# edit genus and above IDs to be unique to their location
a3 = a3 %>% mutate(species_work = ifelse(str_detect(cleaned_name, " sp. \\[| sp$|sp\\.$|sect\\.|unidentified"), str_c(cleaned_name, "[", plotObservationID, "]"), cleaned_name))

a3 = a3 %>% mutate(exclude = ifelse(str_detect(species_work, " sp. \\[|sp.\\[| sect\\. \\[|unidentified\\["), "exclude", "include"))

# Accepted phrase-name species (e.g. "Sida sp. Musselbrook (M.B.Thomas+ MRS437)") are real species: keep the full name.
# Otherwise collapse infraspecific names to "Genus species" (previously phrase names were collapsed to "Sida sp",
# lumping several species into one).
# Named hybrid species ("Salvinia x molesta") are kept as species; unnamed crosses ("Mentha x [Mentha x spicata]",
# "Lolium perenne x Lolium rigidum") are treated as genus-level (previously named hybrids became "Salvinia x" and
# unnamed crosses could be assigned to the first parent).
phrase_name = !is.na(a3$cleaned_name) & str_detect(a3$cleaned_name, " sp\\. [^\\[]") & a3$exclude == "include"
# (only the genus/species part is checked, so hybrid subspecies such as "Senna artemisioides subsp. x coriacea" stay in their species)
name_base = str_remove(a3$cleaned_name, " (subsp|var|f|forma)\\. .*$")
named_hybrid = str_detect(name_base, "^[A-Z][a-z]+ x [a-z-]+")
cross = str_detect(name_base, " x ") & !named_hybrid
a3 = a3 %>% mutate(species_work = ifelse(phrase_name, cleaned_name, str_extract(species_work, "^[A-Z][a-z]+ (x )?[[a-z]-]+" ))) %>%
  mutate(species = ifelse(exclude == "exclude" | cross, NA, species_work))



library(austraits)
aus = load_austraits(version = "7.0.0")  # downloads to data/austraits if needed (same copy as scripts/5_Trait_analysis.R)

# load growth form table
gf = read_csv("Data standardisation/manual standardisation input files/growth_form_table.csv")

### This is our table of species names! ###
b = aus$traits  %>% filter(str_detect(dataset_id, "Wenk"), trait_name == "plant_growth_form") %>% 
  dplyr::select(taxon_name, value) %>% unique() %>% 
  left_join(aus$taxa %>% dplyr::select(taxon_name, establishment_means)) %>% 
  mutate(value = ifelse(str_detect(value, "mallee"), "tree", value),
         value = ifelse(taxon_name == "Lespedeza juncea", "shrub", value),
         value = ifelse(taxon_name == "Tephrosia flagellaris", "herb", value),
         ) %>% unique()
  
c = b %>% left_join(gf, by = c("value" = "trait_value")) 

write_csv(c, "Data standardisation/manual standardisation input files/growth_form_conversion.csv")

s = a3 %>% left_join(c, by = c("species" = "taxon_name"))



# missing growth forms 
#### Adding on genus growth forms
missing = s %>% filter(is.na(value_used)) %>% dplyr::select(cleaned_name, value_used) %>% unique() %>%  
  mutate(genus = str_extract(cleaned_name, "[A-Z][a-z]+"))

# here are all the genuses that have a single growth form!
liz = c %>% mutate(genus = str_extract(taxon_name, "[A-Z][a-z]+")) %>% dplyr::select(genus, value_used) %>% unique() %>% count(genus) %>% filter(n == 1) %>% left_join(c %>% mutate(genus = str_extract(taxon_name, "[A-Z][a-z]+")) %>% dplyr::select(genus, value_used)) %>% unique()

# Most of them have a growth form! Well more than half anyway
test = left_join(missing %>% dplyr::select(-value_used), liz) %>% filter(!is.na(value_used))

# bind it back on and replace with new values
s = s %>% left_join(test %>% dplyr::select(-genus) %>% rename(temp_gf = value_used)) %>% mutate(value_used = ifelse(is.na(value_used), temp_gf, value_used))

gf_lookup = s %>% distinct(cleaned_name, establishment_means, value_used)
stopifnot(!any(duplicated(gf_lookup$cleaned_name)))  # one growth form / status per name, so the join cannot duplicate records
a3 = a3 %>% left_join(gf_lookup, by = "cleaned_name")
stopifnot(nrow(a3) == n_before)

#####################################################################################

# Now infer their standardised value from their growth form

x = read_csv("Data standardisation/manual standardisation input files/standardised_values_for_ranges.csv")
bb = x %>% filter(!is.na(bb_tree)) %>% dplyr::select(abundanceValue, `Standardised value`, bb_tree:bb_unknown)

a3 = a3 %>% left_join(bb%>% mutate(bb_shrub_tree = rowMeans(across(c("bb_shrub", "bb_tree")))))

a3 =  a3 %>% mutate(mean_conversion = ifelse(is.na(mean_conversion), case_when(
  value_used == "climber_herbaceous" ~ bb_other,
  value_used == "climber_woody" ~ bb_other,
  value_used == "fern" ~ bb_fern,
  value_used == "graminoid" ~ bb_grass,
  value_used == "herb" ~ bb_forb,
  value_used == "palmoid" ~ bb_other,
  value_used == "shrub" ~ bb_shrub,
  value_used == "shrub tree" ~ bb_shrub_tree,
  value_used == "tree" ~ bb_tree,
  .default = bb_unknown
), mean_conversion), 

mean_value_type = ifelse(is.na(mean_value_type), "growth_form_mean", mean_value_type)
)
table(a3$mean_value_type)
unique(a3$mean_value_type)


################################################################################

# Store output


write_csv(a3, "Data standardisation/manual standardisation input files/aggregateOrganismObservation_cover_standardised_full.csv", na = "")
