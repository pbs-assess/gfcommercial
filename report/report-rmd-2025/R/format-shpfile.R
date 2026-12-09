# Useful functions for current and future project use
#
#
# Created: November 2, 2022 by Olivia Gemmell, DFO
#
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
### Load and format a shapefile
# ------------------------------------------------------------------------------
# format_shapefiles()
format_shapefiles <- function(filepath,
                              shpfile_name) {
  #' Load and format shapefiles
  #'
  #' @description This function loads a shapefile from a specified filepath,
  #' removes an unnecessary Z dimension, converts it from sf to sp, and sets
  #' the CRS to latlong.
  #'
  #' An error is thrown if the shapefile is not of class
  #' SpatialPolygonsDataFrame
  #'
  #' @param filepath character. The filepath to the shapefile
  #' @param shpfile_name character. The name of the shapefile excluding .shp
  #' @usage format_shapefiles(filepath, shpfile_name)
  #' @return The loaded shapefile as a SpatialPolygonsDataFrame.
  #'
  #' @examples
  #' format_shapefiles(filepath = "data/raw/Shapefiles",
  #' shpfile_name = "SablefishSurveyRandomAreaStrata")

  shp <- sf::read_sf(file.path(
    paste0(filepath),
    paste0(shpfile_name, ".shp")
  ))
  shp <- sf::st_zm(shp) # Removes Z dimension
  shp <- sf::as(shp, Class = "Spatial") # coerces from sf class to sp class
  shp <- sp::spTransform(shp, CRS("+proj=utm +zone=10 +datum=NAD83")) # sets the CRS
  if(class(shp) != "SpatialPolygonsDataFrame"){
    print("Shapefile not of class SpatialPolygonsDataFrame")
  }else{
    return(shp)
  }
}
# END format_shapefiles()
