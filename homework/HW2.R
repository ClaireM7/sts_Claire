# Q1. DESCRIBE YOUR SPATIAL UNIT----

# Load packages
install.packages("tigris")
library(dplyr)
library(sf)
library(ggplot2)
library(ggspatial)
library(scales)
library(readr)
library(tidyr)
library(maps)
library(tigris)
library(grid)

# 1) Load data
read_sf("data/social_infra/tally1km.geojson") 

# 2) Inspect structure
mygrid <- read_sf("data/social_infra/tally1km.geojson")
class(mygrid)
nrow(mygrid)
unique(st_geometry_type(mygrid))

# 3) Basic Q1 answers
n_obs <- nrow(mygrid)
geom_type <- unique(st_geometry_type(mygrid))
n_cities <- n_distinct(mygrid$name)

# 4) Missingness summary
missing_summary <- mygrid %>%
  st_drop_geometry() %>%
  summarise(across(everything(), ~ mean(is.na(.)))) %>%
  pivot_longer(cols = everything(),
               names_to = "variable",
               values_to = "missing_share") %>%
  arrange(desc(missing_share))
missing_summary %>%
  filter(variable == "social_business")
missing_summary

# 5) Spatial structure table
# A short table: rows per city + mean population density + mean outcome
spatial_table <- mygrid %>%
  st_drop_geometry() %>%
  group_by(name) %>%
  summarise(
    n_cells = n(),
    mean_pop_density = mean(pop_density, na.rm = TRUE),
    mean_social_business = mean(social_business, na.rm = TRUE),
    missing_social_business = mean(is.na(social_business))
  ) %>%
  arrange(desc(n_cells))

spatial_table

# Reproject before area calculation
mygrid_proj <- st_transform(mygrid, 3857)

total_area_km2 <- sum(st_area(mygrid_proj)) / 10^6
total_area_km2

city_area_table <- mygrid_proj %>%
  mutate(area_km2 = as.numeric(st_area(geometry)) / 10^6) %>%
  st_drop_geometry() %>%
  group_by(name) %>%
  summarise(
    n_cells = n(),
    total_area_km2 = sum(area_km2, na.rm = TRUE)
  ) %>%
  arrange(desc(n_cells))

city_area_table

# 6) Basic map of spatial units
nyc_grid <- mygrid %>%
  filter(name == "nyc")

q1_map_nyc <- ggplot() +
  geom_sf(
    data = nyc_grid,
    fill = "steelblue",
    color = "white",
    linewidth = 0.1
  ) +
  annotation_scale(location = "bl") +
  labs(
    title = "1 km² Grid Cells in New York City",
    subtitle = "Each polygon represents one 1-square-kilometer grid cell",
    caption = "Source: Social Infrastructure Dataset"
  ) +
  theme_bw()

q1_map_nyc

# Q2 APPLY SPATIAL FILTERS----

# 1) Build a spatial filter geometry for NYC
# Start from the NYC grid cells and merge them into one boundary polygon
nyc_zone <- mygrid %>%
  filter(name == "nyc") %>%
  summarise(geometry = st_union(geometry))

nyc_zone

# 2) Apply spatial filter with st_join(..., left = FALSE)
nyc_filtered <- mygrid %>%
  st_join(nyc_zone, left = FALSE)

# 3) Counts before and after
n_before <- nrow(mygrid)
n_after  <- nrow(nyc_filtered)

# 4) Number of polygons in the filter geometry
n_filter_geom <- nrow(nyc_zone)

# 5) Mean of outcome before and after
mean_before <- mean(mygrid$social_business, na.rm = TRUE)
mean_after  <- mean(nyc_filtered$social_business, na.rm = TRUE)

n_before
n_after
n_filter_geom
mean_before
mean_after

# 6) Map to show the filtered region
q2_map <- ggplot() +
  geom_sf(data = mygrid, fill = "grey90", color = NA) +
  geom_sf(data = nyc_filtered, fill = "dodgerblue", color = NA) +
  coord_sf(
    xlim = c(-74.25, -73.65),
    ylim = c(40.48, 40.95)
  ) +
  annotation_scale(location = "bl") +
  labs(
    title = "Spatial Filter Applied to New York City",
    subtitle = "Blue grid cells are retained after applying the NYC spatial filter",
    caption = "Source: Social Infrastructure Dataset"
  ) +
  theme_bw()

q2_map

# Q3 SPATIAL AGGREGATION----

# Load city boundary polygons
bounds <- read_sf("data/social_infra/bounds.geojson") %>%
  select(name, geometry)

# aggregation
city_agg <- mygrid %>%
  st_drop_geometry() %>%
  group_by(name) %>%
  summarise(
    mean_social_business = mean(social_business, na.rm = TRUE)
  ) %>%
  arrange(desc(mean_social_business))

city_agg


# Ranked table
top5_cities <- city_agg %>%
  st_drop_geometry() %>%
  slice_max(mean_social_business, n = 5)

bottom5_cities <- city_agg %>%
  st_drop_geometry() %>%
  slice_min(mean_social_business, n = 5)

top5_cities
bottom5_cities

# Highest and lowest
highest_city <- city_agg %>%
  st_drop_geometry() %>%
  slice_max(mean_social_business, n = 1)

lowest_city <- city_agg %>%
  st_drop_geometry() %>%
  slice_min(mean_social_business, n = 1)

highest_city
lowest_city

# join aggregated values back to city geometry
city_map <- bounds %>%
  left_join(city_agg, by = "name")

# Q3 map with centroids
city_map <- bounds %>%
  left_join(city_agg, by = "name")

city_centroids <- city_map %>%
  st_centroid()

q3_map <- ggplot() +
  geom_sf(data = city_centroids,
          aes(size = mean_social_business, color = mean_social_business),
          alpha = 0.8) +
  annotation_scale(location = "bl") +
  labs(
    title = "Average Social Business Density by City",
    subtitle = "Cities with higher values are shown with larger points",
    size = "Mean\nsocial_business",
    color = "Mean\nsocial_business",
    caption = "Source: Social Infrastructure Dataset"
  ) +
  theme_bw()

q3_map

# Q4 VISUALIZE SPATIAL VARIATION (IMPROVED) ----
options(tigris_use_cache = TRUE)

# 1) NYC grid data
nyc_grid <- mygrid %>%
  filter(name == "nyc") %>%
  mutate(sb_safe = social_business + 1)

# 2) NYC hotspot (highest social_business cell)
nyc_hotspot <- nyc_grid %>%
  filter(social_business == max(social_business, na.rm = TRUE))

# 3) All 5 NYC borough polygons
nyc_boroughs <- counties(
  state = "NY",
  cb = TRUE,
  class = "sf"
) %>%
  filter(NAME %in% c("New York", "Kings", "Queens", "Bronx", "Richmond")) %>%
  st_transform(st_crs(nyc_grid))

# 4) Borough display name mapping (Richmond → Staten Island for readability)
borough_labels <- nyc_boroughs %>%
  mutate(
    label = case_when(
      NAME == "New York"  ~ "Manhattan",
      NAME == "Kings"     ~ "Brooklyn",
      NAME == "Queens"    ~ "Queens",
      NAME == "Bronx"     ~ "The Bronx",
      NAME == "Richmond"  ~ "Staten Island",
      TRUE ~ NAME
    )
  ) %>%
  st_centroid()

# 5) Hotspot centroid for annotation arrow
hotspot_coords <- nyc_hotspot %>%
  st_centroid() %>%
  st_coordinates() %>%
  as.data.frame()

hotspot_val <- max(nyc_grid$social_business, na.rm = TRUE)
max_sb_label <- label_number(accuracy = 1, scale_cut = cut_short_scale())(hotspot_val)

# Arrow annotation offset (place label to upper-left of hotspot)
arrow_x_end   <- hotspot_coords$X
arrow_y_end   <- hotspot_coords$Y
arrow_x_start <- arrow_x_end - 0.12
arrow_y_start <- arrow_y_end + 0.10

# 6) Build the plot
q4_plot <- ggplot() +
  
  # Borough background
  geom_sf(
    data    = nyc_boroughs,
    fill    = "grey94",
    color   = "grey50",
    linewidth = 0.7
  ) +
  
  # Grid cell heatmap (log-scaled fill)
  geom_sf(
    data  = nyc_grid,
    aes(fill = sb_safe),
    color = alpha("white", 0.5),
    linewidth = 0.04
  ) +
  
  # Hotspot outline — thick border so it pops
  geom_sf(
    data  = nyc_hotspot,
    fill  = NA,
    color = "white",
    linewidth = 1.6
  ) +
  geom_sf(
    data  = nyc_hotspot,
    fill  = NA,
    color = "#FF3333",
    linewidth = 1.0
  ) +
  
  # Color scale
  scale_fill_viridis_c(
    option = "plasma",
    trans  = "log10",
    labels = label_number(scale_cut = cut_short_scale()),
    name   = "Social\nBusinesses"
  ) +
  
  # Borough name labels (white halo for legibility)
  geom_sf_label(
    data  = borough_labels,
    aes(label = label),
    size       = 3.2,
    fontface   = "bold",
    color      = "grey20",
    fill       = alpha("white", 0.65),
    label.size = NA,       # no border on label box
    label.padding = unit(0.15, "lines")
  ) +
  
  # Arrow pointing to the hotspot
  annotate(
    "segment",
    x = arrow_x_start, y = arrow_y_start,
    xend = arrow_x_end,   yend = arrow_y_end,
    arrow = arrow(length = unit(0.25, "cm"), type = "closed"),
    color = "white", linewidth = 1.4   # white halo first
  ) +
  annotate(
    "segment",
    x = arrow_x_start, y = arrow_y_start,
    xend = arrow_x_end,   yend = arrow_y_end,
    arrow = arrow(length = unit(0.25, "cm"), type = "closed"),
    color = "#FF3333", linewidth = 0.8
  ) +
  
  # Hotspot annotation text box
  annotate(
    "label",
    x     = arrow_x_start,
    y     = arrow_y_start + 0.015,
    label = paste0("Hotspot\n", max_sb_label, " businesses\n(Midtown Manhattan)"),
    size       = 3.0,
    fontface   = "bold",
    color      = "#CC0000",
    fill       = alpha("white", 0.85),
    label.size = 0.4,
    hjust      = 0.5,
    vjust      = 0
  ) +
  
  # Map extent
  coord_sf(
    xlim   = c(-74.26, -73.69),
    ylim   = c(40.49, 40.92),
    expand = FALSE
  ) +
  
  # Scale bar + north arrow
  annotation_scale(
    location   = "bl",
    width_hint = 0.18
  ) +
  annotation_north_arrow(
    location = "br",
    style    = north_arrow_minimal(),
    height   = unit(0.6, "cm"),
    width    = unit(0.6, "cm"),
    pad_y    = unit(0.5, "cm")
  ) +
  
  # Titles
  labs(
    title    = "Social Business Hotspots in New York City",
    subtitle = "Commercial social activity is heavily concentrated in Manhattan,\nwith a single peak cell in Midtown dwarfing all other boroughs.",
    x        = "Longitude",
    y        = "Latitude",
    caption  = paste0(
      "Each polygon = 1 km² grid cell  |  Fill = social business count (log₁₀ scale)\n",
      "Red outline marks the highest-density cell  |  Source: Social Infrastructure Dataset"
    )
  ) +
  
  theme_bw(base_size = 12) +
  theme(
    plot.title        = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle     = element_text(hjust = 0.5, color = "grey30", size = 10),
    panel.grid.major  = element_line(color = "grey85", linewidth = 0.4),
    panel.grid.minor  = element_blank(),
    legend.position   = "right",
    legend.title      = element_text(face = "bold", size = 9),
    axis.title        = element_text(face = "bold"),
    plot.caption      = element_text(hjust = 0, size = 8, color = "grey40")
  )

q4_plot

ggsave(
  "q4_nyc_v2.png",
  plot   = q4_plot,
  dpi    = 500,
  width  = 9,
  height = 6
)

#Q5 DETECT SPATIAL CLUSTERS IN YOUR OUTCOME ----

# 1) Start from NYC grid
q5_data <- mygrid %>%
  filter(name == "nyc") %>%
  filter(!is.na(social_business))

# 2) Get centroid coordinates safely
q5_points <- q5_data %>%
  st_centroid()

coords <- st_coordinates(q5_points)

q5_data <- q5_data %>%
  mutate(
    x = coords[, 1],
    y = coords[, 2]
  ) %>%
  filter(
    is.finite(x),
    is.finite(y),
    !is.na(x),
    !is.na(y)
  )

# 3) Run k-means on spatial coordinates
set.seed(123)
km4 <- kmeans(
  q5_data %>% st_drop_geometry() %>% select(x, y),
  centers = 4,
  nstart = 50
)

q5_data <- q5_data %>%
  mutate(cluster = factor(km4$cluster))

# 4) Summarize outcome within clusters
cluster_summary <- q5_data %>%
  st_drop_geometry() %>%
  group_by(cluster) %>%
  summarise(
    n_cells = n(),
    mean_social_business = mean(social_business, na.rm = TRUE),
    median_social_business = median(social_business, na.rm = TRUE),
    sd_social_business = sd(social_business, na.rm = TRUE),
    max_social_business = max(social_business, na.rm = TRUE)
  ) %>%
  arrange(desc(mean_social_business))

print(cluster_summary)

# 5) Identify highest and lowest clusters by average outcome
highest_cluster <- cluster_summary %>%
  slice_max(mean_social_business, n = 1)

lowest_cluster <- cluster_summary %>%
  slice_min(mean_social_business, n = 1)

print(highest_cluster)
print(lowest_cluster)

# 6) Build cluster polygons
cluster_polygons <- q5_data %>%
  group_by(cluster) %>%
  summarise(geometry = st_union(geometry))

# 7) Map A: visualize spatial clusters
q5_map_clusters <- ggplot() +
  geom_sf(
    data = q5_data,
    aes(fill = cluster),
    color = alpha("white", 0.5),
    linewidth = 0.04
  ) +
  geom_sf(
    data = q5_data %>% summarise(geometry = st_union(geometry)),
    fill = NA,
    color = "black",
    linewidth = 0.8
  ) +
  annotation_scale(location = "bl", width_hint = 0.18) +
  annotation_north_arrow(
    location = "tl",
    style = north_arrow_minimal(),
    height = unit(0.5, "cm"),
    width = unit(0.5, "cm")
  ) +
  labs(
    title = "Spatial Clusters of NYC Grid Cells",
    subtitle = "K-means clusters based on grid-cell locations",
    fill = "Cluster",
    x = "Longitude",
    y = "Latitude",
    caption = "Each polygon represents a 1 km² grid cell."
  ) +
  coord_sf(
    xlim = c(-74.26, -73.69),
    ylim = c(40.49, 40.92),
    expand = FALSE
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "right",
    panel.grid.major = element_line(color = "grey85", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0)
  )

print(q5_map_clusters)

# Save map A
ggsave(
  "q5_map_clusters.png",
  plot = q5_map_clusters,
  dpi = 500,
  width = 9,
  height = 6
)

# 8) Create safe outcome variable for plotting
q5_data <- q5_data %>%
  mutate(sb_safe = social_business + 1)

# 9) Map B: outcome within clusters
q5_map_outcome <- ggplot() +
  geom_sf(
    data = q5_data,
    aes(fill = sb_safe),
    color = alpha("white", 0.4),
    linewidth = 0.04
  ) +
  geom_sf(
    data = cluster_polygons,
    fill = NA,
    color = "black",
    linewidth = 0.8
  ) +
  scale_fill_viridis_c(
    option = "plasma",
    trans = "log10",
    labels = label_number(scale_cut = cut_short_scale()),
    name = "Social business"
  ) +
  annotation_scale(location = "bl", width_hint = 0.18) +
  annotation_north_arrow(
    location = "tl",
    style = north_arrow_minimal(),
    height = unit(0.5, "cm"),
    width = unit(0.5, "cm")
  ) +
  labs(
    title = "Social Business Density Within Spatial Clusters",
    subtitle = "Black outlines show k-means cluster boundaries",
    fill = "Social business",
    x = "Longitude",
    y = "Latitude",
    caption = "Each polygon represents a 1 km² grid cell."
  ) +
  coord_sf(
    xlim = c(-74.26, -73.69),
    ylim = c(40.49, 40.92),
    expand = FALSE
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "right",
    panel.grid.major = element_line(color = "grey85", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0)
  )

print(q5_map_outcome)

# Save map B
ggsave(
  "q5_map_outcome.png",
  plot = q5_map_outcome,
  dpi = 500,
  width = 9,
  height = 6
)
