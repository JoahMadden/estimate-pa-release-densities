library(sf)
library(tidyverse)
library(ggplot2)
library(ggspatial)
library(raster)
library(units)
library(lwgeom)
library(dplyr)

#citation("rstudio")

# Filepaths for shapefiles
sssi <- "C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/SSSI/Sites_of_Special_Scientific_Interest_(England)___Natural_England.shp"
sac <- "C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/SAC/GB_SAC_OSGB36_20240509.shp"
spa <- "C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/SPA/GB_SPA_OSGB36_20240509.shp"
england <- "C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/England border/united_kingdom_Country_Boundary_level_1.shp"
release_sites <- "C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/apha_pr_2025_wo_zeros.csv"
#county <- "C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/County borders/CED_MAY_2025_EN_BGC.shp"


# Run the following separately for each of SAC, SPA and SSSI

# 1. Import shapefile of protected area
protected_area <- st_read(sac)               #change the designation here (sac/spa/sssi) depending on PA considered
protected_area <- st_union(protected_area)    #merge all the PA
england_boundary <- st_read(england)
#county_borders <- st_read(county)



#convert one shapefile CRS to match the other - standardise so that they are all 27700
england_boundary <- st_transform(england_boundary, crs = 27700)
protected_area <- st_transform(protected_area, crs = 27700)
#county_borders <- st_transform(county_borders, crs = 27700)
#devon <- county_borders [c(54:107), ]
#devon <- st_union(devon)

#ggplot(devon) +   ##
 # geom_sf() +              ###
#  theme_minimal()          ##

#If there are problems with geometry - now ironed out
#st_crs(england_boundary)
#st_crs(protected_area)

#st_is_valid(protected_area)   # Check if geometries are valid
#st_is_valid(england_boundary)

# make geometries valid if not
#protected_area <- st_make_valid(protected_area)
#england_boundary <- st_make_valid(england_boundary)

# 2. Mask protected area with map of England

england_boundary <- england_boundary [1, ] #uses just the England part of the shapoefile
protected_area <- st_intersection(protected_area, england_boundary)

#protected_area <- st_intersection(protected_area, devon)

# 3. Import list of point locations from CSV
points <- read_csv("C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/apha_pr_2025_wo_zeros.csv")

points_sf <- st_as_sf(points, coords = c( "Longitude","Latitude"), crs = 4326)
points_sf <- st_transform(points_sf, crs = 27700)
st_crs(points_sf)

#Filter to include English release sites only
points_sf <- points_sf[st_within(points_sf, england_boundary, sparse = FALSE), ]
#points_sf <- points_sf[st_within(points_sf, devon, sparse = FALSE), ]
#points_sf <- head(points_sf, 100) ## test set of points

# 4. Create buffer zones
buffer_2000m <- st_buffer(points_sf, dist = 2000)
buffer_1000m <- st_buffer(points_sf, dist = 1000)
buffer_500m <- st_buffer(points_sf, dist = 500)
buffer_250m <- st_buffer(points_sf, dist = 250)

st_crs(buffer_2000m)

# 5. Calcualte buffer/PA overlap
# Initialize an empty list to store results
overlap_results <- list()

#########################
n <- nrow(buffer_2000m)
start_time <- Sys.time()

for (i in seq_len(n)) {
  
  # ---- your original code ----
  one_location <- buffer_2000m[i, ]
  overlap_sf <- st_intersection(one_location, protected_area)
  
  if (nrow(overlap_sf) > 0) {
    overlap_sf$overlap_2000m_area_m2 <- st_area(overlap_sf)
    total_2000m_overlap <- sum(overlap_sf$overlap_2000m_area_m2, na.rm = TRUE)
  } else {
    total_2000m_overlap <- set_units(0, "m^2")
  }
  
  overlap_results[[i]] <- data.frame(
    id = one_location$Livestock_Unit_CPH,
    pheas_tot_release = one_location$pheas_tot_release,
    pheas_tot = one_location$pheas_tot,
    all_tot_release = one_location$all_tot_release,
    total_2000m_overlap_m2 = as.numeric(total_2000m_overlap)
  )
  # ---- end of your code ----
  
  # ---- progress + time estimate ----
  if (i %% 10 == 0 || i == n) {   # update every 10 iterations
    elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
    rate <- elapsed / i
    remaining <- rate * (n - i)
    
    cat(sprintf(
      "Progress: %d/%d (%.1f%%) | Elapsed: %.1f sec | Remaining: %.1f sec\n",
      i, n, 100 * i/n, elapsed, remaining
    ))
  }
}

overlap_df <- bind_rows(overlap_results)

########################


# Calculate protected area within 1000m buffer zone




for (i in seq_len(nrow(buffer_1000m))) {
  one_location <- buffer_1000m[i, ]
  overlap_sf <- st_intersection(one_location, protected_area)
  
  if (nrow(overlap_sf) > 0) {
    overlap_sf$overlap_1000m_area_m2 <- st_area(overlap_sf)
    total_1000m_overlap <- sum(overlap_sf$overlap_1000m_area_m2, na.rm = TRUE)
  } else {
    total_1000m_overlap <- set_units(0, "m^2")
  }
  
  overlap_results[[i]] <- data.frame(
    total_1000m_overlap_m2 = as.numeric(total_1000m_overlap)
  )
}

tot_1000m <- bind_rows(overlap_results)
overlap_df$tot_1000m_overlap_m2 <- tot_1000m

# Calculate protected area within 500m buffer zone

for (i in seq_len(nrow(buffer_500m))) {
  one_location <- buffer_500m[i, ]
  overlap_sf <- st_intersection(one_location, protected_area)
  
  if (nrow(overlap_sf) > 0) {
    overlap_sf$overlap_500m_area_m2 <- st_area(overlap_sf)
    total_500m_overlap <- sum(overlap_sf$overlap_500m_area_m2, na.rm = TRUE)
  } else {
    total_500m_overlap <- set_units(0, "m^2")
  }
  
  overlap_results[[i]] <- data.frame(
    total_500m_overlap_m2 = as.numeric(total_500m_overlap)
    
  )
}

tot_500m <- bind_rows(overlap_results)
overlap_df$tot_500m_overlap_m2 <- tot_500m

# Calculate protected area within 250m buffer zone

for (i in seq_len(nrow(buffer_250m))) {
  one_location <- buffer_250m[i, ]
  overlap_sf <- st_intersection(one_location, protected_area)
  
  if (nrow(overlap_sf) > 0) {
    overlap_sf$overlap_250m_area_m2 <- st_area(overlap_sf)
    total_250m_overlap <- sum(overlap_sf$overlap_250m_area_m2, na.rm = TRUE)
  } else {
    total_250m_overlap <- set_units(0, "m^2")
  }
  
  overlap_results[[i]] <- data.frame(
    total_250m_overlap_m2 = as.numeric(total_250m_overlap)
  )
}

tot_250m <- bind_rows(overlap_results)
overlap_df$tot_250m_overlap_m2 <- tot_250m



# Print and Save results
sapply(overlap_df, class)
overlap_df$tot_1000m_overlap_m2 <- as.numeric(unlist(overlap_df$tot_1000m_overlap_m2))
overlap_df$tot_500m_overlap_m2 <- as.numeric(unlist(overlap_df$tot_500m_overlap_m2))
overlap_df$tot_250m_overlap_m2 <- as.numeric(unlist(overlap_df$tot_250m_overlap_m2))

# Change the following filename depending on PA type
write_csv(overlap_df, "C:/Users/jrm208/OneDrive - University of Exeter/Gamebird dispersal/England dispersal mapping/buffer_analysis_results_sac2.csv")




#Plot the map
plot_map <- ggplot() +
  geom_sf(data = enland_boundary, fill = "lightgrey", color = "black") +
  geom_sf(data = protected_area, fill = "green", alpha = 0.5) +
  geom_sf(data = points_sf, color = "red", size = 0.5) + 
  annotation_scale(location = "bl", width_hint = 0.2) +  # Scale bar (bottom-left)
  annotation_north_arrow(location = "tl", which_north = "true",
                         pad_x = unit(0.2, "in"), pad_y = unit(0.2, "in"),
                         style = north_arrow_fancy_orienteering()) +  # North arrow (top-left)
  #geom_sf(data = buffers[["buffer_250m"]], color = "blue", fill = NA, linetype = "dashed") +
  #geom_sf(data = buffers[["buffer_500m"]], color = "purple", fill = NA, linetype = "dashed") +
  #geom_sf(data = buffers[["buffer_1000m"]], color = "orange", fill = NA, linetype = "dashed") +
  geom_sf(data = buffer_2000m, color = "brown", fill = NA, linetype = "dashed") +
  geom_sf(data = buffer_1000m, color = "orange", fill = NA, linetype = "dashed")
  theme_minimal() 
#theme(
#  panel.grid.major = element_line(color = "black"),  # Black major grid lines
#  panel.grid.minor = element_line(color = "black", linetype = "dotted"),  # Black minor grid lines
#  panel.background = element_rect(fill = "white", color = NA)  # White background
#)
# ggtitle("Protected Areas and Buffer Zones Around Points")

# Print map
print(plot_map)


#simple map print?
plot_map <- ggplot() +
  geom_sf(data = devon, fill = "lightgrey", color = "black") +
  geom_sf(data = protected_area [c(1:10),], fill = "green", alpha = 0.5) +
  geom_sf(data = points_sf, color = "red", size = 3) + 
  theme_minimal() 

print(plot_map)




#Plot the map
plot_map <- ggplot() +
  geom_sf(data = devon, fill = NA, color = "black") +
  geom_sf(data = protected_area [c(1:19),], fill = "green", alpha = 0.5) +
  #geom_sf(data = points_sf, color = "red", size = 0.5) + 
  geom_sf(data = buffer_2000m, color = "brown", fill = "brown", linetype = "solid") +
  #annotation_scale(location = "bl", width_hint = 0.2) +  # Scale bar (bottom-left)
  #annotation_north_arrow(location = "tl", which_north = "true",
  #                      pad_x = unit(0.2, "in"), pad_y = unit(0.2, "in"),
  #                     style = north_arrow_fancy_orienteering()) +  # North arrow (top-left)
  #geom_sf(data = buffers[["buffer_250m"]], color = "blue", fill = NA, linetype = "dashed") +
  #geom_sf(data = buffers[["buffer_500m"]], color = "purple", fill = NA, linetype = "dashed") +
  #geom_sf(data = buffers[["buffer_1000m"]], color = "orange", fill = NA, linetype = "dashed") +
  
  theme_minimal() 
#theme(
#  panel.grid.major = element_line(color = "black"),  # Black major grid lines
#  panel.grid.minor = element_line(color = "black", linetype = "dotted"),  # Black minor grid lines
#  panel.background = element_rect(fill = "white", color = NA)  # White background
#)
# ggtitle("Protected Areas and Buffer Zones Around Points")

# Print map
print(plot_map)



