# ╔══════════════════════════════════════════════════════════════════════════╗
# ║  Dataviz Club: San Francisco Trees                                       ║
# ║                                                                          ║
# ║  Course:   Data Analytics with R — ESADE MIBA 2026                       ║
# ║  Project:  San Francisco's Urban Forest                                  ║
# ║  Group:    13                                                            ║
# ║  Members:  Brice Da Costa, Baran Erdogan, Mats Hoffmann,                 ║
# ║            Maria Angelica Mora Zamora, Hiroaki Nakano                    ║
# ║  Date:     March 15th 2026                                               ║
# ╚══════════════════════════════════════════════════════════════════════════╝

# ══════════════════════════════════════════════════════════════════════════════
# 1. LIBRARIES
# ══════════════════════════════════════════════════════════════════════════════

library(tidyverse)    # dplyr, ggplot2, tidyr, stringr, forcats, readr, purrr
library(sf)           # spatial data: read/write shapefiles, spatial joins, CRS
library(lubridate)    # date parsing (mdy_hms) and extraction (year)
library(scales)       # axis formatting: comma, squish
library(mapdeck)      # interactive 3D map (Mapbox-powered)
library(htmlwidgets)  # save mapdeck widget as HTML


# ══════════════════════════════════════════════════════════════════════════════
# 2. CONFIGURATION
# ══════════════════════════════════════════════════════════════════════════════

# Disable S2 spherical geometry engine. The census tract GeoJSON contains
# degenerate edges that crash S2. Planar geometry (GEOS) is perfectly
# accurate at city scale (~12 km across).
sf_use_s2(FALSE)

# Set working directory to the folder containing the data files
# setwd("~/path/to/09_SF_TREES")

# Output folder
if (!dir.exists("plots")) dir.create("plots")

# Mapbox token for mapdeck (required for the 3D density plot)
# Mapbox token provided by team member Maria Mora — kept hardcoded for ease of grading
MAPBOX_TOKEN <- Sys.getenv("MAPBOX_TOKEN")  # set this in your .Renviron file
set_token(MAPBOX_TOKEN)


# ══════════════════════════════════════════════════════════════════════════════
# 3. COLOUR PALETTE
# ══════════════════════════════════════════════════════════════════════════════
# A single, cohesive palette used across all four plots.
# Warm neutral background with green accents reflecting the "urban forest" theme.

PALETTE <- list(
  bg        = "#F7F6F2",    # warm off-white canvas
  bg_panel  = "#F0F0EA",    # slightly darker panel (timeline)
  text      = "#2D3436",    # dark charcoal — primary text
  muted     = "#636E72",    # medium gray — axes, secondary text
  grid      = "#DDDDD5",    # subtle horizontal grid lines
  border    = "#C0C0B8",    # polygon borders (neighbourhoods, tracts)
  road      = "#CCCCC4",    # very faint road skeleton
  line      = "#1A7A3A",    # deep green — timeline line
  area      = "#39D353",    # lighter green — area fill under line
  strip     = "#E8E8E0",    # facet strip background
  dot       = "#2E7D32",    # species dot colour
  density   = c("#E8F5E9", "#A5D6A7", "#66BB6A", "#2E7D32", "#1B5E20", "#0D3B12"),
  shannon   = c("#FFFFFF", "#E8F5E9", "#C8E6C9", "#81C784", "#43A047", "#2E7D32", "#1B5E20")
)


# ══════════════════════════════════════════════════════════════════════════════
# 4. REUSABLE THEME FUNCTIONS
# ══════════════════════════════════════════════════════════════════════════════

# Theme for spatial / map plots (no axes, no grid)
theme_map <- function(base_size = 11) {
  theme_void(base_size = base_size, base_family = "sans") %+replace%
    theme(
      plot.background   = element_rect(fill = PALETTE$bg, color = NA),
      panel.background  = element_rect(fill = PALETTE$bg, color = NA),
      legend.background = element_rect(fill = PALETTE$bg, color = NA),
      legend.key        = element_rect(fill = PALETTE$bg, color = NA),
      legend.title      = element_text(color = PALETTE$text, face = "bold",
                                       size = rel(0.78)),
      legend.text       = element_text(color = PALETTE$text, size = rel(0.72)),
      plot.title        = element_blank(),
      plot.subtitle     = element_blank(),
      plot.margin       = margin(6, 8, 6, 8)
    )
}

# Theme for the time-series line chart (axes + horizontal grid, no titles)
theme_timeseries <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = "sans") %+replace%
    theme(
      plot.background    = element_rect(fill = PALETTE$bg, color = NA),
      panel.background   = element_rect(fill = PALETTE$bg_panel, color = NA,
                                        linewidth = 0),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(color = PALETTE$grid, linewidth = 0.30),
      axis.text          = element_text(color = PALETTE$muted, size = rel(0.80)),
      axis.title.x       = element_blank(),
      axis.title.y       = element_text(color = PALETTE$muted, size = rel(0.85),
                                        angle = 90, margin = margin(r = 8)),
      legend.position    = "none",
      plot.title         = element_blank(),
      plot.subtitle      = element_blank(),
      plot.margin        = margin(8, 16, 8, 10)
    )
}


# ══════════════════════════════════════════════════════════════════════════════
# 5. HELPER FUNCTIONS
# ══════════════════════════════════════════════════════════════════════════════

#' Save a ggplot to the plots/ folder at 300 DPI
#'
#' @param plot   A ggplot object
#' @param name   Filename without path (e.g. "plot_diversity.png")
#' @param width  Width in inches
#' @param height Height in inches
save_plot <- function(plot, name, width, height) {
  path <- file.path("plots", name)
  ggsave(path, plot = plot, width = width, height = height,
         dpi = 300, bg = PALETTE$bg)
  message("  Saved: ", path)
}

#' Read a spatial file and transform to WGS84 (EPSG:4326)
#'
#' @param path  File path to shapefile or GeoJSON
#' @return      An sf object in CRS 4326
read_spatial <- function(path) {
  read_sf(path) %>% st_transform(4326)
}

#' Compute Shannon diversity index for grouped data
#'
#' @param df        A data frame with columns: zone_id, common_name, count
#' @param zone_col  Quoted name of the zone identifier column
#' @return          A tibble with zone_id and shannon columns
compute_shannon <- function(df, zone_col) {
  df %>%
    group_by(.data[[zone_col]]) %>%
    mutate(total = sum(count), p = count / total) %>%
    summarise(
      shannon     = -sum(p * log(p)),
      total_trees = first(total),
      .groups     = "drop"
    )
}

#' Shorten long tree species names for display
#'
#' @param name  Character vector of species names
#' @return      Shortened names
shorten_species <- function(name) {
  case_when(
    name == "Indian Laurel Fig Tree 'Green Gem'" ~ "Indian Laurel Fig",
    name == "Sycamore: London Plane"             ~ "London Plane",
    name == "New Zealand Xmas Tree"              ~ "NZ Xmas Tree",
    TRUE                                         ~ name
  )
}


# ══════════════════════════════════════════════════════════════════════════════
# 6. DATA LOADING & CLEANING
# ══════════════════════════════════════════════════════════════════════════════

message("Loading and cleaning tree data ...")
load("09_sf_trees.RData")

sf_trees_clean <- sf_trees %>%
  # Remove rows with missing or geographically implausible coordinates
  filter(
    !is.na(Longitude), !is.na(Latitude),
    between(Longitude, -122.55, -122.35),
    between(Latitude,   37.60,   37.90)
  ) %>%
  # Replace placeholder species strings with NA
  mutate(qSpecies = ifelse(qSpecies %in% c("Tree(s) ::", "::"),
                           NA_character_, qSpecies)) %>%
  # Split "Scientific :: Common" into two columns
  separate(qSpecies, into = c("science_name", "common_name"),
           sep = "::", fill = "right") %>%
  # Trim whitespace from both columns
  mutate(across(c(science_name, common_name), str_squish)) %>%
  # Fall back to scientific name where common name is missing
  mutate(common_name = ifelse(
    is.na(common_name) | common_name == "",
    science_name, common_name
  ))

message("  -> ", nrow(sf_trees_clean), " trees after cleaning")


# ══════════════════════════════════════════════════════════════════════════════
# 7. GEOGRAPHIC REFERENCE LAYERS
# ══════════════════════════════════════════════════════════════════════════════

# --- 7a. Road network (U.S. Census TIGER/Line 2017) ---
# Stored in data/roads/ subfolder to keep the project root clean
roads_dir   <- file.path("data", "roads")
roads_local <- file.path(roads_dir, "tl_2017_06075_roads.shp")

if (file.exists(roads_local)) {
  message("Loading roads from local file ...")
  sf_roads <- read_spatial(roads_local)
} else {
  message("Downloading SF road network ...")
  dir.create(roads_dir, recursive = TRUE, showWarnings = FALSE)
  temp_dl <- tempfile()
  download.file(
    "https://www2.census.gov/geo/tiger/TIGER2017//ROADS/tl_2017_06075_roads.zip",
    temp_dl, mode = "wb", quiet = TRUE
  )
  unzip(temp_dl, exdir = roads_dir)
  sf_roads <- read_spatial(roads_local)
}

# --- 7b. Neighbourhood boundaries (from professor's GeoJSON) ---
sf_nbh <- read_spatial("Analysis_Neighborhoods_20260305.geojson") %>%
  filter(!grepl("Treasure", nhood, ignore.case = TRUE))   # exclude Treasure Island

# --- 7c. Pre-compute label centroids in projected CRS (avoids warnings) ---
sf_nbh_labels <- sf_nbh %>%
  st_transform(26910) %>%
  mutate(geometry = st_point_on_surface(geometry)) %>%
  st_transform(4326)


# ══════════════════════════════════════════════════════════════════════════════
# 8. CENSUS TRACTS: LOAD, CLIP, REPAIR
# ══════════════════════════════════════════════════════════════════════════════
# Downloaded from: https://data.sfgov.org/d/tmph-tgz9 → Export → GeoJSON
# ~196 land tracts + water tracts. We clip to the city boundary to remove water.

message("Loading and clipping census tracts ...")

sf_tracts_raw <- read_spatial(
  "Census_2020__Tracts_for_San_Francisco_20260311.geojson"
) %>% st_make_valid()

message("  -> ", nrow(sf_tracts_raw), " raw tracts")

# Clip tracts to city boundary (excludes ocean/bay + Treasure Island)
city_boundary <- sf_nbh %>% st_union() %>% st_make_valid()

sf_tracts <- suppressWarnings(
  st_intersection(sf_tracts_raw, city_boundary)
) %>%
  # Repair self-crossing edges created by st_intersection:
  # project to metric → buffer(0) forces geometry rebuild → validate → back to 4326
  st_transform(26910) %>%
  st_buffer(0) %>%
  st_make_valid() %>%
  st_transform(4326) %>%
  filter(!st_is_empty(geometry))

message("  -> ", nrow(sf_tracts), " tracts after clipping")

# Auto-detect the tract identifier column
possible_ids  <- c("tractce20", "TRACTCE20", "geoid20", "GEOID20",
                    "geoid", "GEOID", "tractce", "TRACTCE", "name", "NAME")
tract_id_col  <- intersect(possible_ids, names(sf_tracts))[1]
if (is.na(tract_id_col)) {
  tract_id_col <- setdiff(names(sf_tracts), attr(sf_tracts, "sf_column"))[1]
}
message("  -> Using ID column: ", tract_id_col)


# ══════════════════════════════════════════════════════════════════════════════
# PLOT 1 — 3D TREE DENSITY MAP (mapdeck → HTML)
# ══════════════════════════════════════════════════════════════════════════════
# Using a mapdeck approach: 250m grid cells extruded to 3D height
# proportional to tree count, rendered on a Mapbox dark basemap.

message("Building 3D density map ...")

# Convert trees to spatial points and project to metric CRS (UTM Zone 10N)
trees_utm <- sf_trees_clean %>%
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326) %>%
  st_transform(26910)

# Create 250m square grid and count trees per cell
grid_sf <- st_make_grid(trees_utm, cellsize = 250, square = TRUE) %>%
  st_as_sf() %>%
  mutate(cell_id = row_number())

grid_counts <- st_join(trees_utm, grid_sf, join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(cell_id)) %>%
  count(cell_id, name = "tree_count")

# Join counts back, convert to WGS84 for Mapbox, cap outliers
cap_value <- quantile(grid_counts$tree_count, 0.98)

grid_3d <- grid_sf %>%
  left_join(grid_counts, by = "cell_id") %>%
  mutate(tree_count = replace_na(tree_count, 0)) %>%
  filter(tree_count > 0) %>%
  st_transform(4326) %>%
  mutate(
    tree_count_capped = pmin(tree_count, cap_value),
    elevation_value   = tree_count_capped * 3.5,
    tree_density_bin  = factor(
      cut(tree_count_capped,
          breaks = c(0, 50, 100, 150, 200, 300, Inf),
          labels = c("001 – 050", "051 – 100", "101 – 150", "151 – 200", "201 – 300", "301+"),
          include.lowest = TRUE),
      levels = c("001 – 050", "051 – 100", "101 – 150", "151 – 200", "201 – 300", "301+")
    ))

# Compute neighbourhood label points for the 3D map
# Project to metric CRS first (accurate geometry), then back to 4326
sf_map_labels <- sf_nbh %>%
  st_transform(26910) %>%
  st_centroid() %>%
  st_transform(4326) %>%
  mutate(lon = st_coordinates(.)[, 1],
         lat = st_coordinates(.)[, 2])

# Build the interactive mapdeck widget
map_3d <- mapdeck(
  style   = mapdeck_style("dark"),
  pitch   = 50,
  bearing = -15,
  zoom    = 11.5,
  location = c(-122.44, 37.76)
) %>%
  # Layer 1: faint road network
  add_path(
    data         = sf_roads,
    stroke_colour = "#FFFFFF22",
    stroke_width  = 3,
    layer_id      = "roads",
    update_view   = FALSE
  ) %>%
  # Layer 2: 3D extruded grid cells
  add_polygon(
    data        = grid_3d,
    fill_colour = "tree_density_bin",
    elevation   = "elevation_value",
    palette     = "greens",
    layer_id    = "density_3d",
    legend      = TRUE,
    legend_options = list(title = "Trees per 250m\u00B2"),
    auto_highlight = TRUE,
    tooltip     = "tree_count",
    opacity     = 0.85,
    update_view = FALSE
  ) %>%
  # Layer 3: neighbourhood name labels
  add_text(
    data        = sf_map_labels,
    lon         = "lon",
    lat         = "lat",
    text        = "nhood",
    fill_colour = "#FFFFFF",
    size        = 14,
    anchor      = "center",
    layer_id    = "labels",
    update_view = FALSE
  )

# Save interactive 3D map as HTML
saveWidget(map_3d, "plots/plot_density.html", selfcontained = TRUE)
message("  Saved: plots/plot_density.html")

# ══════════════════════════════════════════════════════════════════════════════
# PLOT 2 — SPECIES DIVERSITY (Shannon Index by Census Tract)
# ══════════════════════════════════════════════════════════════════════════════

message("Computing Shannon diversity ...")

sf_trees_sp <- sf_trees_clean %>%
  filter(!is.na(common_name)) %>%
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326)

# Spatial join: assign each tree to its census tract
trees_with_tract <- st_join(sf_trees_sp, sf_tracts)

# Count species per tract, then compute Shannon index
species_per_tract <- trees_with_tract %>%
  st_drop_geometry() %>%
  filter(!is.na(.data[[tract_id_col]])) %>%
  group_by(.data[[tract_id_col]], common_name) %>%
  summarise(count = n(), .groups = "drop")

shannon_data <- compute_shannon(species_per_tract, tract_id_col)

# Join Shannon values back to tract geometries
sf_diversity <- sf_tracts %>%
  left_join(shannon_data, by = setNames(tract_id_col, tract_id_col))

n_with_data <- sum(!is.na(sf_diversity$shannon))
message("  -> Shannon computed for ", n_with_data, " tracts")

# Lock view to city bounding box (land only)
bbox <- st_bbox(sf_nbh)

plot_diversity <- ggplot() +
  # Base fill
  geom_sf(data = sf_nbh, fill = "#F5F5F0", color = NA) +
  # Census tracts coloured by Shannon
  geom_sf(data = sf_diversity, aes(fill = shannon),
          color = PALETTE$border, linewidth = 0.10, alpha = 0.95) +
  # Faint road skeleton for spatial reference
  geom_sf(data = sf_roads, color = PALETTE$road,
          alpha = 0.06, linewidth = 0.04) +
  # Neighbourhood borders on top
  geom_sf(data = sf_nbh, fill = NA,
          color = PALETTE$border, linewidth = 0.35) +
  # Neighbourhood name labels
  geom_sf_text(data = sf_nbh_labels, aes(label = nhood),
               size = 2.5, color = PALETTE$text,
               fontface = "bold", check_overlap = TRUE, lineheight = 0.8) +
  # White → Green gradient
  scale_fill_gradientn(
    colours  = PALETTE$shannon,
    name     = "Shannon\nIndex (H)",
    limits   = c(0, 4.5),
    breaks   = c(1, 2, 3, 4),
    labels   = c("1", "2", "3", "4"),
    oob      = squish,
    na.value = "#F5F5F0"
  ) +
  coord_sf(xlim = c(bbox["xmin"], bbox["xmax"]),
           ylim = c(bbox["ymin"], bbox["ymax"]),
           expand = TRUE) +
  theme_map() +
  theme(
    legend.position   = "right",
    legend.key.width  = unit(0.35, "cm"),
    legend.key.height = unit(0.60, "cm")
  )

save_plot(plot_diversity, "plot_diversity.png", width = 10, height = 8)


# ══════════════════════════════════════════════════════════════════════════════
# PLOT 3 — TOP 6 SPECIES (Small Multiples)
# ══════════════════════════════════════════════════════════════════════════════

message("Building species small multiples ...")

top6_names <- sf_trees_clean %>%
  filter(!is.na(common_name)) %>%
  count(common_name, sort = TRUE) %>%
  slice_head(n = 6) %>%
  pull(common_name)

species_data <- sf_trees_clean %>%
  filter(common_name %in% top6_names) %>%
  mutate(common_name = shorten_species(common_name)) %>%
  add_count(common_name, name = "tree_count") %>%
  mutate(common_name = fct_reorder(common_name, -tree_count))

plot_species <- ggplot() +
  # Faint road skeleton
  geom_sf(data = sf_roads, color = PALETTE$road,
          linewidth = 0.08, alpha = 0.35) +
  # Individual tree locations
  geom_point(data = species_data, aes(Longitude, Latitude),
             color = PALETTE$dot, shape = 16,
             size = 0.12, alpha = 0.45) +
  facet_wrap(~ common_name, ncol = 3) +
  coord_sf() +
  theme_map() +
  theme(
    strip.background = element_rect(fill = PALETTE$strip, color = NA),
    strip.text       = element_text(color = PALETTE$text, face = "bold",
                                    size = rel(0.72),
                                    margin = margin(3, 3, 3, 3)),
    panel.spacing    = unit(0.3, "lines"),
    legend.position  = "none"
  )

save_plot(plot_species, "plot_species.png", width = 10, height = 8)


# ══════════════════════════════════════════════════════════════════════════════
# PLOT 4 — TREES PLANTED PER YEAR (1968–2020)
# ══════════════════════════════════════════════════════════════════════════════
# Clean line chart with area fill

message("Building timeline ...")

trees_by_year <- sf_trees_clean %>%
  filter(!is.na(PlantDate)) %>%
  mutate(year = year(mdy_hms(PlantDate))) %>%
  filter(between(year, 1968, 2020)) %>%
  count(year)

plot_timeline <- ggplot(trees_by_year, aes(year, n)) +
  # Subtle area fill
  geom_area(fill = PALETTE$area, alpha = 0.10) +
  # Main line
  geom_line(color = PALETTE$line, linewidth = 1.0) +
  scale_x_continuous(
    breaks = seq(1970, 2020, by = 5),
    expand = expansion(mult = c(0.02, 0.04))
  ) +
  scale_y_continuous(
    labels = comma,
    breaks = seq(0, 4000, by = 1000),
    expand = expansion(mult = c(0.02, 0.08))
  ) +
  labs(y = "Trees planted") +
  theme_timeseries()

save_plot(plot_timeline, "plot_timeline.png", width = 16, height = 5)


# ══════════════════════════════════════════════════════════════════════════════
# DISPLAY PLOTS & WIDGET
# ══════════════════════════════════════════════════════════════════════════════

# Display all plots in RStudio
message("Displaying plots in RStudio ...")
print(map_3d)
print(plot_diversity)
print(plot_species)
print(plot_timeline)

message("\n All plots saved to ./plots/")
message("   plot_density.html  — 3D tree density")
message("   plot_diversity.png — Shannon diversity by census tract")
message("   plot_species.png   — Top 6 species small multiples")
message("   plot_timeline.png  — Trees planted per year (1968-2020)")

# Session info for reproducibility
sessionInfo()
