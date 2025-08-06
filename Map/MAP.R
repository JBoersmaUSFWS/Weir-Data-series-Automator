# Load required packages
packs <- c("tidyverse", "sf","ggplot2","rnaturalearth","rnaturalearthdata","ggspatial","ggthemes",
           "cowplot","ggrepel")
lapply(packs, require, character.only = TRUE)

# Get Alaska state boundary
# Load Alaska state boundary
alaska <- ne_states(country = "United States of America", returnclass = "sf") %>%
  subset(name == "Alaska")

# Load towns data

st <- "https://gis.blm.gov/akarcgis/rest/services/Administrative_Boundaries/BLM_AK_Place_Names/MapServer/0/query?where=1%3D1&outFields=*&f=geojson"
Names <- st_read(st)
places_coords <- cbind(Names, st_coordinates(Names))

#conture <- "https://prd-tnm.s3.amazonaws.com/StagedProducts/Small-scale/data/Contours/contakl010a.shp_nt00942.tar.gz"
#lines <- st_read(conture)

# Load ownership data
st_lands <- "https://gis.blm.gov/akarcgis/rest/services/Land_Management/BLM_AK_Administered_Lands_SMA/MapServer/0/query"
bbox <- st_bbox(c(xmin = -162.5, ymin = 58.5, xmax = -160.5, ymax = 59.5), crs = 4326)

# Convert to query string for REST API
geometry_string <- paste(bbox["xmin"], bbox["ymin"], bbox["xmax"], bbox["ymax"], sep = ",")

query_url <- paste0(
  "https://gis.blm.gov/akarcgis/rest/services/Land_Management/BLM_AK_Administered_Lands_SMA/MapServer/0/query?",
  "geometryType=esriGeometryEnvelope&geometry=", geometry_string,
  "&inSR=4326",  # <<<< Tells server bbox is WGS84
  "&spatialRel=esriSpatialRelIntersects",
  "&outFields=*",
  "&returnGeometry=true",
  "&f=geojson"
)

land_subset <- st_read(query_url)

SalmonRiver <- st_read(".\\MAP\\SalmonRiverDrainage.shp")
SalmonRiver_wgs84 <- st_transform(SalmonRiver, crs = 4326)


# Define the site location as an sf POINT object
site_coords <- data.frame(
  lon = -161.766950,
  lat = 58.863600
)

site_sf <- st_as_sf(site_coords, coords = c("lon", "lat"), crs = 4326)

# Create the main map
main_map <- ggplot() +
  geom_sf(data = alaska, fill = "#e6f2ff", color = "gray40") +
  geom_sf(data = site_sf, color = "red", size = 3, shape = 21, fill = "darkred") +
  coord_sf(xlim = c(-170, -130), ylim = c(50, 72), expand = FALSE) +
  theme_map()

# Define the bounding box for the inset (zoomed-in region)
inset_bbox <- st_as_sfc(st_bbox(c(xmin = -162.5, xmax = -160.5,
                                  ymin = 58.5, ymax = 59.5),
                                crs = st_crs(alaska)))
sf::sf_use_s2(FALSE)
weir_lon <- -161.8
weir_lat <- 58.97
lon_buffer <- 0.3
lat_buffer <- 0.15
weir_site <- data.frame(
  lon = -161.767,
  lat = 58.8636,
  label = "Weir Site"
)
land_subset
land_subset <- land_subset%>%
  mutate(admin_agency_full = recode(
    ADMIN_AGENCY_CODE,
    "BLM" = "Bureau of Land Management",
    "FWS" = "Fish and Wildlife Service",
    "NTVALL" = "Native Allotment",
    "NTVPIC" = "Native Lands",
    "PVT" = "Private Lands",
    "ST" = "State Lands",
    "UND" = "Water",
    "USAF" = "Department of Defense"
  ))
# Create the inset map
inset_map <- ggplot() +
  #geom_sf(data = alaska, fill = "#e6f2ff", color = "gray40") +
  geom_sf(data = st_crop(land_subset, inset_bbox), aes(fill = admin_agency_full), color = NA) +
  geom_sf(data = SalmonRiver_wgs84, color = "#4fc3f7", size = 10.5, alpha = 1.5) +
  geom_sf(data = Names, color = "black", size = 1.5, alpha = 0.7) +
  geom_label_repel(
    data = st_crop(places_coords, inset_bbox),
    aes(x = X, y = Y, label = Place),
    size = 3,
    max.overlaps = 20
  ) +
  geom_label_repel(
    data = weir_site,
    aes(x = lon, y = lat, label = label),
    size = 3,
    max.overlaps = 20
  ) +
  #geom_sf(data = tnwr, fill = "green", alpha = 0.3, color = "darkgreen") +
  geom_sf(data = site_sf, color = "red", size = 2, shape = 21, fill = "darkred") +
  coord_sf(
    xlim = c(weir_lon - lon_buffer, weir_lon + lon_buffer),
    ylim = c(weir_lat - lat_buffer, weir_lat + lat_buffer)
  ) +
  annotation_scale(location = "bl", width_hint = 0.4) +
  annotation_north_arrow(location = "bl", which_north = "true",
                         pad_x = unit(0.75, "in"), pad_y = unit(0.5, "in"),
                         style = north_arrow_fancy_orienteering) +
  labs(title = "Salmon River Weir Site, Togiak National Wildlife Refuge",
       subtitle = "Located at 58.8636°N, 161.76695°W",
       caption = "* Map data from USGS: National Boundaries Dataset, Data refreshed February, 2025.") +
  theme_map() +
  scale_fill_manual(
    name = "",
    values = c(
      "Bureau of Land Management" = "#f3e5ab",  # Pale yellow
      "Fish and Wildlife Service" = "#8dd3c7",  # Aqua
      "State Lands" = "#cfe9f5",                      # Baby blue
      "Native Allotment" = "#a67c52",           # Rust brown
      "Native Lands" = "#c49c94",               # Light brown
      "Private Lands" = "#F5F5DC",                    # White
      "Department of Defense" = "#f7cdd0",      # Soft pink
      "Water" = "#4fc3f7"                       # Bright blue
    )
  )+
  theme(
    panel.background  = element_rect(fill = "#4fc3f7", colour = NA),  # map panel
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 8, hjust = 0))

# Combine the main map and inset map
final_map <- ggdraw() +
  draw_plot(inset_map) +
  draw_plot(main_map, x = 0.1, y = 0.25, width = 0.3, height = 0.3)
inset_map
# Display the final map
print(final_map)

ggsave(".\\MAP\\weir_map_final2.png", plot = final_map,
       width = 10, height = 10, dpi = 300, bg = "white")








generate_weir_site_map <- function(
    site_lat,
    site_lon,
    xmin, xmax,
    ymin, ymax,
    map_center_lat = site_lat - 0.04,
    map_center_lon = site_lon,
    title = "Weir Site Map",
    site_label = "Weir Site",
    drainage_shapefile = "./MAP/SalmonRiverDrainage.shp"
) {
  library(sf)
  library(ggplot2)
  library(tidyverse)
  library(ggspatial)
  library(ggthemes)
  library(cowplot)
  library(ggrepel)
  library(rnaturalearth)
  library(rnaturalearthdata)
  
  # Alaska base
  alaska <- ne_states(country = "United States of America", returnclass = "sf") %>%
    filter(name == "Alaska")
  
  # Place names
  places_url <- "https://gis.blm.gov/akarcgis/rest/services/Administrative_Boundaries/BLM_AK_Place_Names/MapServer/0/query?where=1%3D1&outFields=*&f=geojson"
  places <- st_read(places_url, quiet = TRUE)
  places_coords <- cbind(places, st_coordinates(places))
  
  # Bounding box
  bbox <- st_bbox(c(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), crs = 4326)
  
  # Land ownership from REST query
  ownership_query <- paste0(
    "https://gis.blm.gov/akarcgis/rest/services/Land_Management/BLM_AK_Administered_Lands_SMA/MapServer/0/query?",
    "geometryType=esriGeometryEnvelope&geometry=", paste(bbox[c("xmin", "ymin", "xmax", "ymax")], collapse = ","),
    "&inSR=4326&spatialRel=esriSpatialRelIntersects",
    "&outFields=*&returnGeometry=true&f=geojson"
  )
  land <- st_read(ownership_query, quiet = TRUE) %>%
    mutate(admin_agency_full = recode(
      ADMIN_AGENCY_CODE,
      "BLM" = "Bureau of Land Management",
      "FWS" = "Fish and Wildlife Service",
      "NTVALL" = "Native Allotment",
      "NTVPIC" = "Native Lands",
      "PVT" = "Private Lands",
      "ST" = "State Lands",
      "UND" = "Water",
      "USAF" = "Department of Defense",
      .default = "Other"
    ))
  land_cropped <- st_crop(land, bbox)
  
  # River drainage
  drainage <- st_transform(st_read(drainage_shapefile, quiet = TRUE), crs = 4326)
  drainage_cropped <- st_crop(drainage, bbox)
  
  # Weir location
  site_sf <- st_as_sf(data.frame(lon = site_lon, lat = site_lat), coords = c("lon", "lat"), crs = 4326)
  weir_site <- data.frame(lon = site_lon, lat = site_lat, label = site_label)
  
  # Subtitle from coordinates
  subtitle <- paste0("Located at ", sprintf("%.4f", site_lat), "°N, ", sprintf("%.4f", site_lon), "°W")
  
  # Main overview map
  main_map <- ggplot() +
    geom_sf(data = alaska, fill = "#e6f2ff", color = "gray40") +
    geom_sf(data = site_sf, color = "red", size = 3, shape = 21, fill = "darkred") +
    coord_sf(xlim = c(-170, -130), ylim = c(50, 72), expand = FALSE) +
    theme_map()
  
  # Zoomed-in inset map
  inset_map <- ggplot() +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = "#4fc3f7", color = NA) +  # ocean background
    geom_sf(data = land_cropped, aes(fill = admin_agency_full), color = NA) +
    geom_sf(data = drainage_cropped, color = "#4fc3f7", size = 1.2, alpha = 0.7) +
    geom_sf(data = site_sf, color = "red", size = 2, shape = 21, fill = "darkred") +
    geom_label_repel(data = weir_site, aes(x = lon, y = lat, label = label), size = 3) +
    geom_label_repel(data = st_crop(places_coords, bbox), aes(x = X, y = Y, label = Place), size = 3, max.overlaps = 20) +
    coord_sf(
      xlim = c(xmin, xmax),
      ylim = c(ymin, ymax),
      expand = FALSE,
      clip = "on"
    ) +
    annotation_scale(location = "bl", width_hint = 0.4) +
    annotation_north_arrow(location = "bl", which_north = "true",
                           pad_x = unit(0.75, "in"), pad_y = unit(0.5, "in"),
                           style = north_arrow_fancy_orienteering) +
    labs(
      title = title,
      subtitle = subtitle,
      caption = "* Map data from USGS & BLM sources. Refreshed 2025."
    ) +
    theme_map() +
    theme(
      panel.background = element_rect(fill = "#4fc3f7", color = NA),
      legend.position = "bottom",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9),
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 10),
      plot.caption = element_text(size = 8, hjust = 0)
    ) +
    scale_fill_manual(
      name = "",
      values = c(
        "Bureau of Land Management" = "#f3e5ab",
        "Fish and Wildlife Service" = "#8dd3c7",
        "State Lands" = "#cfe9f5",
        "Native Allotment" = "#a67c52",
        "Native Lands" = "#c49c94",
        "Private Lands" = "#F5F5DC",
        "Department of Defense" = "#f7cdd0",
        "Water" = "#4fc3f7",
        "Other" = "grey80"
      )
    )
  
  # Combine inset + overview
  final_map <- ggdraw() +
    draw_plot(inset_map) +
    draw_plot(main_map, x = 0.1, y = 0.25, width = 0.3, height = 0.3)
  
  return(final_map)
}
generate_weir_site_map(
  site_lat = 58.8636,
  site_lon = -161.767,
  xmin = -162.5,
  xmax = -160.5,
  ymin = 58.5,
  ymax = 59.5,
  title = "Salmon River Weir Site, Togiak National Wildlife Refuge",
  site_label = "Weir Site",
  drainage_shapefile = "./MAP/SalmonRiverDrainage.shp"
)

