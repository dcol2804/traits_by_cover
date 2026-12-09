# Call packages
library(raster)
library(terra)
library(FNN)
library(tidyverse)
library(sf)
library(tidyterra)

# read in plot data
data = read_csv("cleaned plot data/cleaned_plots.csv")


# read in NVIS7 number system
r = rast("Veg_data/NVIS_V7_0_AUST_RASTERS_EXT_ALL/NVIS_V7_0_AUST_EXT.gdb", lyrs = 2)
r1 = crop(r, c(-300000,2122100, -4350000, -1003900))

# For printing
r_veg = rast("Veg_data/NVIS_V7_0_AUST_RASTERS_EXT_ALL/NVIS_V7_0_AUST_EXT.gdb", lyrs = 1)
r_veg = crop(r_veg, c(-300000,2122100, -4350000, -1003900))



veg_colors <- c(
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

 plot(r_veg, col = veg_colors)

# Get the levels of the raster
raster_levels <- levels(r1)
# and attach to your data
data = data %>% left_join(raster_levels[[1]] %>% rename(veg_subgroup = MVS_NAME))

# Convert points to the NVIS coordinates 
plot_points = data %>% select(unique_coordinates_no, decimalLongitude, decimalLatitude, veg_group, veg_subgroup, Value)
sf_points <- st_as_sf(plot_points, coords = c("decimalLongitude", "decimalLatitude"), crs = 4283, remove = F)
sf_points <- st_transform(sf_points, crs = crs(r1))
sf_points = sf_points %>% cbind(st_coordinates(sf_points))
# remove points outside area
#sf_points = sf_points %>% filter(X > -250000, X < 2122100, Y> -4350000, Y < -1003900)
# plot to check
ggplot() +
  geom_spatraster(data = r1)+
  theme(legend.position = "none") + 
  #scale_fill_viridis_c() +  # Use a color scale for the raster
  geom_sf(data = sf_points, color = "red", size = 1) 



# Split raster into smaller chunks
tile_size <- 1000 # Adjust based on your memory constraints
tiles <- getTileExtents(r1, tile_size)


# print example of plots and panel

tile = tiles[670,1:4]
tile_data <- crop(r1, tile) 
#tile = tile+c(-10000, +10000, -10000, 10000)
#larger_tile = crop(r1, tile)
points_cropped <- st_crop(sf_points, tile)

ggplot() +
  geom_spatraster(data = tile_data) +
  geom_sf(data = points_cropped, color = "red", size = 2) +
  theme(legend.position = "none")
  #scale_fill_viridis_c() +  # optional: nice color scale for raster
  #theme_minimal()




# p = ggplot() +
#   geom_spatraster(data = tile_data)+
#   #theme(legend.position = "none") +
#   geom_sf(data = plot_subset %>% filter(unique_coordinates_no %in% veg_count$unique_coordinates_no), color = "red", size = 1) +
#   geom_sf_text(data = plot_subset %>% filter(unique_coordinates_no %in% veg_count$unique_coordinates_no), aes(label = unique_coordinates_no)) 
# 
# print(p)


# Create a blank dataframe to store the result
veg_area <- data.frame()

# Process each tile separately
for (i in 1:nrow(tiles)) {
  
  tile = tiles[i,1:4]
  tile_data <- crop(r1, tile)  # Load only the current chunk
  
  
  # Extract vegetation types present in the tile
  tile_veg_type <- unique(values(tile_data))
  
   # if its a blank tile, go to next
  if (length(unique(tile_veg_type[,1])) == 1 & unique(tile_veg_type[,1])[1] == 0){
    next()
 }

  # For each vegetation type within the tile
  for (j in 1:length(tile_veg_type)) {
    
    veg_type = tile_veg_type[j]
    
    # filter to just the plot coords of that veg type
    plot_subset <- sf_points[sf_points$Value == veg_type, ]
    
    # Extract the coordinates and values of the raster
    coords_values <- as.data.frame(crds(tile_data))  # Coordinates
    coords_values$value <- values(tile_data)  # Add raster values
    
    # Filter the cells where the value equals the level you're interested in
    coords_level <- coords_values[coords_values$value == veg_type, ]
     
    
    if (nrow(plot_subset) > 0) {
      # Find nearest plots for each raster pixel of this vegetation type
      nn <- get.knnx(st_drop_geometry(plot_subset[,c("X", "Y")]), coords_level[,c(1,2)], k = 1)
      nearest_plots <- plot_subset[nn$nn.index, ]
      
      # Assign area for this vegetation type in this chunk
      # Count the number of pixels assigned to EACH PLOT ID
      veg_count <- as.data.frame(table(nearest_plots$unique_coordinates_no))
      names(veg_count) = c("unique_coordinates_no", "n_cells")
      
      cell_area <- res(tile_data)[1] * res(tile_data)[2]/1e6
      
      veg_count$area_per_plot <- veg_count$n_cells * cell_area
      
      veg_count$veg_type <- veg_type
      veg_count$tile_number = i
      # Check the points make sense
      # plot to check
   # p =    ggplot() +
   #      geom_spatraster(data = tile_data)+
   #      theme(legend.position = "none") +
   #      geom_sf(data = plot_subset %>% filter(unique_coordinates_no %in% veg_count$unique_coordinates_no), color = "red", size = 1) +
   #      geom_sf_text(data = plot_subset %>% filter(unique_coordinates_no %in% veg_count$unique_coordinates_no), aes(label = unique_coordinates_no)) 
   # 
   # print(p)
      
      # Add to the total area for this vegetation type
     veg_area = rbind(veg_area, veg_count)
    }
  }
}

write_csv(veg_area, "cleaned plot data/raw_inferred_data.csv")

veg_area = read_csv("cleaned plot data/raw_inferred_data.csv")
veg_area2 = veg_area %>% unique() %>% group_by(unique_coordinates_no, veg_type) %>% summarise(n_cells = sum(n_cells),
                                                                                 area_per_plot = sum(area_per_plot)) 
# Print the total area for each vegetation type
summary(veg_area2$area_per_plot)

veg_area3 = veg_area2 %>% mutate(unique_coordinates_no = as.numeric(as.character(unique_coordinates_no))) %>% left_join(data %>% dplyr::select(unique_coordinates_no, decimalLongitude, decimalLatitude, veg_group, veg_subgroup) %>% unique())
# 25 plots with the highest area 
high_influence = veg_area3 %>% filter(area_per_plot > 10000)

library(ozmaps)
t = ozmap_data("country")
library(sf)
lin <- as.data.frame(st_coordinates(t$geometry))%>% filter(X > 128, X<153.7, Y>-38.8, Y < -10.4)
p = ggplot(data = lin, mapping = aes(x=X, y=Y, group = L2)) +
  geom_polygon(color = "black", fill = "white") +
  coord_quickmap() +
  theme_void()

# They are all in areas with the lowest sampling density - it work!!
p+geom_point(data = high_influence, aes(decimalLongitude, decimalLatitude, group = unique_coordinates_no))

# Then multiply by the polygon area and sum then to give a total to estimated coverage of Australian land.
plots = read_csv("cleaned plot data/cleaned_plots.csv")
observations = read_csv("cleaned plot data/neat_species_cover.csv")

plots = plots %>% left_join(veg_area2 %>% mutate(unique_coordinates_no = as.numeric(as.character(unique_coordinates_no))))
observations = observations %>% left_join(veg_area2 %>% mutate(unique_coordinates_no = as.numeric(as.character(unique_coordinates_no)))) 

observations = observations %>% mutate(growth_form = ifelse(growth_form == "herb", "forb", growth_form))

write_csv(observations, "cleaned plot data/individual_species_data.csv")
write_csv(plots, "cleaned plot data/plot_level_data.csv")




