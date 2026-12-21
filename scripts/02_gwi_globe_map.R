# ============================================================
# PROJECT: Personal Portfolio Website
# SCRIPT: 02_gwi_globe_map.R
# AUTHOR: Md. Towfikul Islam
# PURPOSE: GWI Orthographic Globe Visualisation
# DATA SOURCE: Natural Earth
# VERSION: 02.1 — Corrected
# ============================================================


# ------------------------------------------------------------
# 01. LOAD REQUIRED PACKAGES
# ------------------------------------------------------------

library(sf)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)
library(svglite)

message("Step 01: Packages loaded successfully.")


# ------------------------------------------------------------
# 02. DEFINE WEBSITE COLOUR PALETTE
# ------------------------------------------------------------

background_colour <- "#062622"
land_colour       <- "#57AC89"
highlight_colour  <- "#B6F9CD"
connection_colour <- "#D4FC32"
marker_colour     <- "#FFFFFF"
grid_colour       <- "#307364"
globe_colour      <- "#428B79"


# ------------------------------------------------------------
# 03. DEFINE GLOBE PROJECTION
# ------------------------------------------------------------

# Earth radius in metres

earth_radius <- 6371000

# Define globe centre

centre_longitude <- 52
centre_latitude  <- 32

# Orthographic projection

globe_crs <- st_crs(
  "+proj=ortho +lat_0=32 +lon_0=52 +R=6371000 +units=m +no_defs"
)

message("Step 02: Globe projection created.")


# ------------------------------------------------------------
# 04. LOAD WORLD GEOGRAPHICAL BOUNDARIES
# ------------------------------------------------------------

world <- ne_countries(
  scale = "small",
  returnclass = "sf"
)

# Convert to WGS 84

world <- st_transform(world, 4326)

# Convert to Equal Earth projection
# This avoids the previous S2 intersection error

world_projected <- st_transform(world, 8857)

# Repair invalid geographical boundaries

world_projected <- st_make_valid(world_projected)

# Verify geometry validity

stopifnot(
  all(st_is_valid(world_projected))
)

# Select focus countries

focus_projected <- world_projected[
  world_projected$admin %in%
    c("Germany", "Bangladesh"),
]

# Check selected countries

print(focus_projected$admin)

stopifnot(nrow(focus_projected) == 2)

message("Step 03: World boundaries prepared.")


# ------------------------------------------------------------
# 05. CREATE DOTTED LAND SURFACE
# ------------------------------------------------------------

# Distance between points in metres

grid_spacing <- 110000

# Create evenly spaced grid

grid_points <- expand.grid(
  
  x = seq(
    -earth_radius,
    earth_radius,
    by = grid_spacing
  ),
  
  y = seq(
    -earth_radius,
    earth_radius,
    by = grid_spacing
  )
  
)

# Keep points inside the globe

grid_points <- grid_points[
  grid_points$x^2 + grid_points$y^2 <
    (earth_radius * 0.995)^2,
]

# Reset row numbers

rownames(grid_points) <- NULL

# Convert grid to spatial points

grid_sf <- st_as_sf(
  grid_points,
  coords = c("x", "y"),
  crs = globe_crs
)

# Convert points to the same projection as world boundaries

grid_projected <- st_transform(
  grid_sf,
  8857
)

# Verify projected points

stopifnot(!any(st_is_empty(grid_projected)))

# Identify points located on land

land_check <- lengths(
  
  st_intersects(
    grid_projected,
    world_projected
  )
  
) > 0

# Extract land points

land_points <- grid_points[land_check, ]

# Identify Germany and Bangladesh

focus_check <- lengths(
  
  st_intersects(
    grid_projected,
    focus_projected
  )
  
) > 0

# Extract highlighted points

focus_points <- grid_points[focus_check, ]

# Verify successful processing

stopifnot(nrow(land_points) > 0)
stopifnot(nrow(focus_points) > 0)

message(
  "Step 04: Land points created: ",
  nrow(land_points)
)

message(
  "Highlighted points created: ",
  nrow(focus_points)
)


# ------------------------------------------------------------
# 06. CREATE GLOBE OUTLINE
# ------------------------------------------------------------

angle <- seq(
  0,
  2 * pi,
  length.out = 500
)

globe_outline <- data.frame(
  
  x = earth_radius * cos(angle),
  
  y = earth_radius * sin(angle)
  
)

message("Step 05: Globe outline created.")


# ------------------------------------------------------------
# 07. CREATE CURVED GEOGRAPHICAL GRID
# ------------------------------------------------------------

# Convert globe centre to radians

lon_center <- centre_longitude * pi / 180
lat_center <- centre_latitude * pi / 180

# Orthographic projection function

project_globe <- function(lon, lat) {
  
  lon <- lon * pi / 180
  
  lat <- lat * pi / 180
  
  # Determine visible hemisphere
  
  visibility <-
    sin(lat_center) * sin(lat) +
    cos(lat_center) * cos(lat) *
    cos(lon - lon_center)
  
  # Calculate horizontal coordinates
  
  x <- earth_radius *
    cos(lat) *
    sin(lon - lon_center)
  
  # Calculate vertical coordinates
  
  y <- earth_radius * (
    cos(lat_center) * sin(lat) -
      sin(lat_center) * cos(lat) *
      cos(lon - lon_center)
  )
  
  # Hide points behind the globe
  
  x[visibility < 0] <- NA
  y[visibility < 0] <- NA
  
  data.frame(
    x = x,
    y = y
  )
  
}


# Create longitude lines

longitude_grid <- do.call(
  
  rbind,
  
  lapply(
    
    seq(-180, 160, 20),
    
    function(lon) {
      
      points <- project_globe(
        lon,
        seq(-90, 90, by = 1)
      )
      
      points$group <- paste0(
        "longitude_",
        lon
      )
      
      points
      
    }
    
  )
  
)


# Create latitude lines

latitude_grid <- do.call(
  
  rbind,
  
  lapply(
    
    seq(-80, 80, 20),
    
    function(lat) {
      
      points <- project_globe(
        seq(-180, 180, by = 1),
        lat
      )
      
      points$group <- paste0(
        "latitude_",
        lat
      )
      
      points
      
    }
    
  )
  
)


# Combine geographic grid lines

geographic_grid <- rbind(
  longitude_grid,
  latitude_grid
)

message("Step 06: Geographical grid created.")


# ------------------------------------------------------------
# 08. DEFINE MUNICH AND DHAKA LOCATIONS
# ------------------------------------------------------------

locations <- data.frame(
  
  city = c(
    "Munich",
    "Dhaka"
  ),
  
  country = c(
    "Germany",
    "Bangladesh"
  ),
  
  longitude = c(
    11.5820,
    90.4125
  ),
  
  latitude = c(
    48.1351,
    23.8103
  )
  
)

# Convert to spatial points

locations_sf <- st_as_sf(
  locations,
  coords = c("longitude", "latitude"),
  crs = 4326
)

# Transform locations to globe projection

locations_projected <- st_transform(
  locations_sf,
  globe_crs
)

# Extract projected coordinates

locations_xy <- st_coordinates(
  locations_projected
)

locations$x <- locations_xy[, 1]
locations$y <- locations_xy[, 2]

# Verify coordinates

stopifnot(all(is.finite(locations$x)))
stopifnot(all(is.finite(locations$y)))

print(locations)

message("Step 07: Munich and Dhaka identified.")


# ------------------------------------------------------------
# 09. CREATE CURVED CONNECTION LINE
# ------------------------------------------------------------

# Generate intermediate points

curve_position <- seq(
  0,
  1,
  length.out = 200
)

# Create decorative connection arc

connection <- data.frame(
  
  x = (1 - curve_position) *
    locations$x[1] +
    curve_position *
    locations$x[2],
  
  y = (1 - curve_position) *
    locations$y[1] +
    curve_position *
    locations$y[2] +
    950000 * sin(pi * curve_position)
  
)

message("Step 08: Connection line created.")


# ------------------------------------------------------------
# 10. CREATE GLOBE VISUALISATION
# ------------------------------------------------------------

gwi_globe <- ggplot() +
  
  # Globe outline
  
  geom_path(
    data = globe_outline,
    aes(x = x, y = y),
    colour = globe_colour,
    linewidth = 0.45,
    alpha = 0.8
  ) +
  
  # Curved geographical grid
  
  geom_path(
    data = geographic_grid,
    aes(
      x = x,
      y = y,
      group = group
    ),
    colour = grid_colour,
    linewidth = 0.25,
    alpha = 0.65,
    na.rm = TRUE
  ) +
  
  # Dotted continental surface
  
  geom_point(
    data = land_points,
    aes(x = x, y = y),
    colour = land_colour,
    size = 0.48,
    alpha = 0.85,
    shape = 16
  ) +
  
  # Highlight Bangladesh and Germany
  
  geom_point(
    data = focus_points,
    aes(x = x, y = y),
    colour = highlight_colour,
    size = 0.75,
    shape = 16
  ) +
  
  # Outer connection glow
  
  geom_path(
    data = connection,
    aes(x = x, y = y),
    colour = connection_colour,
    linewidth = 3,
    alpha = 0.15,
    lineend = "round"
  ) +
  
  # Main connection line
  
  geom_path(
    data = connection,
    aes(x = x, y = y),
    colour = connection_colour,
    linewidth = 1.1,
    lineend = "round"
  ) +
  
  # Outer marker glow
  
  geom_point(
    data = locations,
    aes(x = x, y = y),
    colour = connection_colour,
    size = 9,
    alpha = 0.20
  ) +
  
  # Lime-green location markers
  
  geom_point(
    data = locations,
    aes(x = x, y = y),
    colour = connection_colour,
    size = 4.5
  ) +
  
  # White marker centres
  
  geom_point(
    data = locations,
    aes(x = x, y = y),
    colour = marker_colour,
    size = 2.5
  ) +
  
  # Preserve circular globe proportions
  
  coord_fixed(
    xlim = c(-6500000, 6500000),
    ylim = c(-6500000, 6500000),
    expand = FALSE
  ) +
  
  # Remove default chart elements
  
  theme_void() +
  
  # Apply website colour palette
  
  theme(
    
    plot.background = element_rect(
      fill = background_colour,
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = background_colour,
      colour = NA
    ),
    
    plot.margin = margin(
      0, 0, 0, 0
    ),
    
    legend.position = "none"
    
  )

message("Step 09: Globe visualisation created.")


# ------------------------------------------------------------
# 11. PREVIEW THE GLOBE
# ------------------------------------------------------------

print(gwi_globe)


# ------------------------------------------------------------
# 12. CREATE TRANSPARENT WEBSITE VERSION
# ------------------------------------------------------------

gwi_globe_transparent <- gwi_globe +
  
  theme(
    
    plot.background = element_rect(
      fill = "transparent",
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = "transparent",
      colour = NA
    )
    
  )


# ------------------------------------------------------------
# 13. EXPORT SVG AND VERIFY OUTPUT
# ------------------------------------------------------------

# Verify image directory

stopifnot(dir.exists("assets/images"))

# Define final output path

output_file <- "assets/images/gwi-globe.svg"

# Create temporary SVG first

temporary_file <- tempfile(
  fileext = ".svg"
)

# Export SVG

ggsave(
  
  filename = temporary_file,
  
  plot = gwi_globe_transparent,
  
  device = svglite::svglite,
  
  width = 8,
  
  height = 8,
  
  units = "in",
  
  bg = "transparent"
  
)

# Verify successful export

stopifnot(file.exists(temporary_file))

stopifnot(file.size(temporary_file) > 1000)

# Check SVG closing tag

svg_content <- readLines(
  temporary_file,
  warn = FALSE
)

stopifnot(
  any(grepl("</svg>", svg_content, fixed = TRUE))
)

# Save verified SVG to website folder

copy_success <- file.copy(
  temporary_file,
  output_file,
  overwrite = TRUE
)

stopifnot(copy_success)

# Verify final file

stopifnot(file.exists(output_file))

stopifnot(
  file.size(output_file) ==
    file.size(temporary_file)
)

# Remove temporary file

unlink(temporary_file)

message("Step 10: SVG exported and verified.")


# ------------------------------------------------------------
# 14. FINAL VERIFICATION AND FILE COMPARISON
# ------------------------------------------------------------

files <- c(
  "assets/images/gwi-connection.svg",
  "assets/images/gwi-globe.svg"
)

results <- data.frame(
  
  Filename = basename(files),
  
  Exists = file.exists(files),
  
  Size_KB = round(
    file.size(files) / 1024,
    2
  )
  
)

print(results)

# Display processing summary

cat("\n")
cat("========================================\n")
cat("GWI GLOBE GENERATION COMPLETED\n")
cat("========================================\n")

cat(
  "Total grid points:",
  nrow(grid_points),
  "\n"
)

cat(
  "Land points:",
  nrow(land_points),
  "\n"
)

cat(
  "Highlighted points:",
  nrow(focus_points),
  "\n"
)

cat(
  "Connection points:",
  nrow(connection),
  "\n"
)

cat(
  "SVG size in KB:",
  round(file.size(output_file) / 1024, 2),
  "\n"
)

cat("========================================\n")
files <- c(
  "assets/images/gwi-connection.svg",
  "assets/images/gwi-globe.svg"
)

data.frame(
  Filename = basename(files),
  Exists = file.exists(files),
  Size_KB = round(file.size(files) / 1024, 2)
)
