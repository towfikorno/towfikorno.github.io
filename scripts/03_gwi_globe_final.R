# ============================================================
# PROJECT: Personal Portfolio Website
# SCRIPT: 03_gwi_globe_final.R
# AUTHOR: Md. Towfikul Islam
# PURPOSE: Final website globe optimisation
# DATA SOURCE: Natural Earth
# VERSION: 03
# ============================================================


# ------------------------------------------------------------
# 01. LOAD EXISTING GLOBE SCRIPT
# ------------------------------------------------------------

source("scripts/02_gwi_globe_map.R")

library(magick)


# ------------------------------------------------------------
# 02. REFINE CONTINENTAL VISIBILITY
# ------------------------------------------------------------

gwi_final <- gwi_globe +
  
  geom_point(
    data = land_points,
    aes(x = x, y = y),
    colour = "#78D6AC",
    size = 0.48,
    alpha = 0.35,
    shape = 16
  ) +
  
  # Restore prominent location markers
  
  geom_point(
    data = locations,
    aes(x = x, y = y),
    colour = "#D4FC32",
    size = 4.5
  ) +
  
  geom_point(
    data = locations,
    aes(x = x, y = y),
    colour = "#FFFFFF",
    size = 2.5
  ) +
  
  # Munich label
  
  geom_text(
    data = locations[locations$city == "Munich", ],
    aes(x = x, y = y, label = city),
    nudge_y = 500000,
    colour = "#FFFFFF",
    fontface = "bold",
    size = 4.5
  ) +
  
  # Dhaka label
  
  geom_text(
    data = locations[locations$city == "Dhaka", ],
    aes(x = x, y = y, label = city),
    nudge_y = -500000,
    colour = "#FFFFFF",
    fontface = "bold",
    size = 4.5
  )


# ------------------------------------------------------------
# 03. PREVIEW FINAL GLOBE
# ------------------------------------------------------------

print(gwi_final)


# ------------------------------------------------------------
# 04. CREATE TRANSPARENT VERSION
# ------------------------------------------------------------

gwi_final_transparent <- gwi_final +
  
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
# 05. EXPORT HIGH-RESOLUTION TEMPORARY PNG
# ------------------------------------------------------------

temporary_png <- tempfile(fileext = ".png")

ggsave(
  
  filename = temporary_png,
  
  plot = gwi_final_transparent,
  
  width = 8,
  
  height = 8,
  
  dpi = 200,
  
  bg = "transparent"
  
)

stopifnot(file.exists(temporary_png))


# ------------------------------------------------------------
# 06. CONVERT TO WEBP
# ------------------------------------------------------------

globe_image <- image_read(temporary_png)

output_file <- "assets/images/gwi-globe-final.webp"

image_write(
  
  globe_image,
  
  path = output_file,
  
  format = "webp",
  
  quality = 90
  
)


# ------------------------------------------------------------
# 07. VERIFY OUTPUT
# ------------------------------------------------------------

stopifnot(file.exists(output_file))

stopifnot(file.size(output_file) > 1000)

# Check exported image information

print(
  image_info(
    image_read(output_file)
  )
)


# ------------------------------------------------------------
# 08. COMPARE ALL THREE VERSIONS
# ------------------------------------------------------------

files <- c(
  
  "assets/images/gwi-connection.svg",
  
  "assets/images/gwi-globe.svg",
  
  "assets/images/gwi-globe-final.webp"
  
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


# ------------------------------------------------------------
# 09. CLEAN TEMPORARY FILE
# ------------------------------------------------------------

unlink(temporary_png)

message("Final globe successfully generated.")

