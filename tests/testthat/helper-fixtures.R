volcano = terra::rast(system.file("raster/volcano.tif", package = "regional"))
vr = sf::st_read(
  system.file("regions/volcano_regions.gpkg", package = "regional"),
  quiet = TRUE
)

raster_3d = terra::rast(
  nrows = 2, ncols = 3, nlyrs = 3,
  xmin = 0, xmax = 3, ymin = 0, ymax = 2
)
raster_values = c(0, 1, 10, 1, 2, 11)
terra::values(raster_3d) = cbind(raster_values, raster_values, raster_values)

region_ids = terra::rast(
  nrows = 1, ncols = 3,
  xmin = 0, xmax = 3, ymin = 0, ymax = 2
)
terra::values(region_ids) = 1:3
regions_3d = sf::st_as_sf(terra::as.polygons(region_ids))
