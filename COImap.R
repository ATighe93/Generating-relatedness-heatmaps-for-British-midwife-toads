# R script used to make heatmaps.

library(ggplot2)
library(akima)
library(dplyr)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(raster)


# Load data
data <- read.csv("COI_working_locations.csv")  # columns: Longitude, Latitude, SimilarityScore


# Interpolation
interp_result <- with(data, 
                      interp(x = Longitude, y = Latitude, z = SimilarityScore, 
                             duplicate = "mean"))

# Convert to dataframe
interp_df <- expand.grid(
  lon = interp_result$x,
  lat = interp_result$y
)
interp_df$score <- as.vector(interp_result$z)
interp_df <- interp_df %>% filter(!is.na(score))


# Convert interpolation to raster
r <- rasterFromXYZ(interp_df)  # columns: lon, lat, score
crs(r) <- CRS("+proj=longlat +datum=WGS84")


# Load IUCN range shapefile
iucn_range <- st_read("redlist_species_data_a8cbaaad-e061-4d65-956c-b0e1823162e9/data_0.shp") %>%
  st_transform(4326)

# Convert sf to sp for raster::mask()
iucn_sp <- as_Spatial(iucn_range)

# Mask raster to IUCN polygon
r_crop <- crop(r, extent(iucn_sp))
r_mask <- mask(r_crop, iucn_sp)

# Convert masked raster to dataframe for ggplot
r_df <- as.data.frame(r_mask, xy = TRUE)
colnames(r_df) <- c("lon","lat","score")
r_df <- r_df %>% filter(!is.na(score))

# -----------------------------
# 6. Load land for basemap
# -----------------------------
land <- ne_countries(scale = "medium", returnclass = "sf")

# -----------------------------
# 7. Plot blended heatmap
# -----------------------------
ggplot() +
  # Land background
  geom_sf(data = land, fill = "gray95", color = "gray80") +
  
  # Blended heatmap raster (masked to IUCN range)
  geom_tile(data = r_df, aes(x = lon, y = lat, fill = score)) +
  
  # IUCN range outline
  geom_sf(data = iucn_range, fill = NA, color = "forestgreen", linewidth = 0.7) +
  
  # Color gradient
  scale_fill_gradientn(colors = colorRampPalette(c("blue","deepskyblue","cyan",
                                                   "green","yellowgreen","yellow","gold",
                                                   "orange","red"))(20)) +
  # Coordinate limits
  coord_sf(xlim = c(-10, 20), ylim = c(35, 60)) +
  
  # Theme and labels
  theme_minimal() +
  labs(title = "COI similarity",
       fill = "Similarity")
