# ============================================================
# PROJECT: Personal Portfolio Website
# SCRIPT: 01_gwi_connection_map.R
# AUTHOR: Md. Towfikul Islam
# PURPOSE: Bangladesh-Germany geographical connection map
# DATA SOURCE: Natural Earth
# ============================================================


# ------------------------------------------------------------
# 01. LOAD REQUIRED PACKAGES
# ------------------------------------------------------------

library(sf)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)
library(svglite)


# ------------------------------------------------------------
# 02. DEFINE WEBSITE COLOUR PALETTE
# ------------------------------------------------------------

background_colour <- "#062622"
land_colour       <- "#125044"
boundary_colour   <- "#42816B"
highlight_colour  <- "#56A67B"
connection_colour <- "#D4FC32"
marker_colour     <- "#FFFFFF"
grid_colour       <- "#28594E"


# ------------------------------------------------------------
# 03. LOAD WORLD GEOGRAPHICAL BOUNDARIES
# ------------------------------------------------------------

world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

# Ensure geographical coordinates use WGS 84

world <- st_transform(world, 4326)


# ------------------------------------------------------------
# 04. SELECT BANGLADESH AND GERMANY
# ------------------------------------------------------------

focus_countries <- world[
  world$admin %in% c("Bangladesh", "Germany"),
]

# Verify both countries

print(focus_countries$admin)

stopifnot(nrow(focus_countries) == 2)


# ------------------------------------------------------------
# 05. DEFINE CONNECTION LOCATIONS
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

print(locations)


# ------------------------------------------------------------
# 06. CREATE CURVED CONNECTION LINE
# ------------------------------------------------------------

# Create 200 intermediate points

t <- seq(0, 1, length.out = 200)

# Calculate a decorative curved connection

connection <- data.frame(
  
  longitude =
    (1 - t) * locations$longitude[1] +
    t * locations$longitude[2],
  
  latitude =
    (1 - t) * locations$latitude[1] +
    t * locations$latitude[2] +
    10 * sin(pi * t)
  
)


# ------------------------------------------------------------
# 07. CREATE THE GEOGRAPHICAL MAP
# ------------------------------------------------------------

gwi_map <- ggplot() +
  
  # Geographic grid
  
  geom_vline(
    xintercept = seq(-20, 140, 20),
    colour = grid_colour,
    linewidth = 0.25,
    alpha = 0.6
  ) +
  
  geom_hline(
    yintercept = seq(-20, 80, 20),
    colour = grid_colour,
    linewidth = 0.25,
    alpha = 0.6
  ) +
  
  # World boundaries
  
  geom_sf(
    data = world,
    fill = land_colour,
    colour = boundary_colour,
    linewidth = 0.20
  ) +
  
  # Highlight Bangladesh and Germany
  
  geom_sf(
    data = focus_countries,
    fill = highlight_colour,
    colour = "#A2D8B5",
    linewidth = 0.45
  ) +
  
  # Connection line glow
  
  geom_path(
    data = connection,
    aes(x = longitude, y = latitude),
    colour = connection_colour,
    linewidth = 3.5,
    alpha = 0.15,
    lineend = "round"
  ) +
  
  # Main connection line
  
  geom_path(
    data = connection,
    aes(x = longitude, y = latitude),
    colour = connection_colour,
    linewidth = 1.2,
    lineend = "round"
  ) +
  
  # Outer location glow
  
  geom_point(
    data = locations,
    aes(x = longitude, y = latitude),
    colour = connection_colour,
    size = 10,
    alpha = 0.18
  ) +
  
  # Location markers
  
  geom_point(
    data = locations,
    aes(x = longitude, y = latitude),
    colour = connection_colour,
    size = 5
  ) +
  
  # White marker centres
  
  geom_point(
    data = locations,
    aes(x = longitude, y = latitude),
    colour = marker_colour,
    size = 2.8
  ) +
  
  # Geographical coverage
  
  coord_sf(
    xlim = c(-15, 130),
    ylim = c(-5, 75),
    expand = FALSE,
    default_crs = st_crs(4326)
  ) +
  
  # Remove default chart elements
  
  theme_void() +
  
  # Apply website background
  
  theme(
    
    plot.background = element_rect(
      fill = background_colour,
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = background_colour,
      colour = NA
    ),
    
    plot.margin = margin(0, 0, 0, 0),
    
    legend.position = "none"
    
  )


# ------------------------------------------------------------
# 08. PREVIEW THE MAP
# ------------------------------------------------------------

print(gwi_map)


# ------------------------------------------------------------
# 09. CREATE TRANSPARENT WEBSITE VERSION
# ------------------------------------------------------------

gwi_map_transparent <- gwi_map +
  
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
# 10. EXPORT SVG FOR WEBSITE
# ------------------------------------------------------------

stopifnot(dir.exists("assets/images"))

ggsave(
  
  filename = "assets/images/gwi-connection.svg",
  
  plot = gwi_map_transparent,
  
  device = svglite::svglite,
  
  width = 12,
  
  height = 8,
  
  units = "in",
  
  bg = "transparent"
  
)


# ------------------------------------------------------------
# 11. VERIFY OUTPUT
# ------------------------------------------------------------

message("Map generation completed.")

print(
  file.exists("assets/images/gwi-connection.svg")
)

message("SVG file size in KB:")

print(
  round(
    file.size("assets/images/gwi-connection.svg") / 1024,
    2
  )
)


