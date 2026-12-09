# =============================================================================
# Script:       tigerhillshade.r
# Created:      120826
# =============================================================================
#
#
# Overview: using tigris to download tiger/line data and create a hillshade map 
# of a specific location. 
#
#
#
#
# 1. Setup ---------------------------------------------------------------------

#Importing the Libraries 

library(tigris)
library(sf)
library(terra)
library(elevatr)
# Saving downloads for instant re-runs
options(tigris_use_cache = TRUE)


# Tigris function places() to get the bounding box 
# Boundary: cb = TRUE gives the shoreline-clipped version
seattle <- places("WA", cb = TRUE) |> subset(NAME == "Seattle")

# elevatr functions to get the raster
# z is the room level, bigger number means finer cells 
# DEM: z = 12 is roughly 25 m cells at this latitude
elev <- get_elev_raster(seattle, z = 12)

# terra - converting to the terra raster format 
elev <- rast(elev)  


# 2. Projecting to meters and clipping to area ---------------------------------------------------------------------
# sf - bounding box/area of interest from latitude/longitude to UTM zone 10N
seattle <- st_transform(seattle, 32610)  

# terra - raster from latitude/longitude to UTM zone 10N
elev    <- project(elev, "EPSG:32610")

# converting the sf polygon in to terra vetor format - TERRA FUNCTIONS DO NOT TAKE sf DIRECTLY 
elev    <- crop(elev, vect(seattle)) |> mask(vect(seattle))

# 3. Adding shade styles ---------------------------------------------------------------------

#raster math
z      <- 2.5

#terrain() - calculating slope

#Slope - How Steep 
slope  <- terrain(elev * z, "slope",  unit = "radians")

#Aspect - the compass direction 
aspect <- terrain(elev * z, "aspect", unit = "radians")

# Actual hillshade calculation 
hill   <- shade(slope, aspect, angle = 40, direction = 315)

# --- 3. Color ramp for the tint (low -> high) ---
pal <- colorRampPalette(c("#2b4a3f", "#8fae7a", "#e8dcb5", "#f6f1e7"))(100)

# --- 4. Layer: gray hillshade, then semi-transparent tint on top ---

#opening the file 
png("seattle_hillshade.png", width = 2400, height = 3000, res = 300, bg = "transparent")

#framing, cleaning up the margins 
par(mar = c(0, 0, 0, 0))

#drawing the hillshade in graysacle 
plot(hill, col = gray(0:100 / 100), legend = FALSE, axes = FALSE, box = FALSE)


#Plotting the colored elevation
plot(elev, col = pal, alpha = 0.5, legend = FALSE, axes = FALSE, box = FALSE, add = TRUE)

#closing the file and writing to disk
dev.off()