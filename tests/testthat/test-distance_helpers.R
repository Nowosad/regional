test_that("invalid distance methods fail informatively", {
  expect_error(
    reg_inhomogeneity(regions_3d, raster_3d, dist_fun = "not-a-method"),
    "Unsupported `dist_fun`: \"not-a-method\".",
    fixed = TRUE
  )
  expect_error(
    reg_distinction(regions_3d, raster_3d, dist_fun = "not-a-method"),
    "Unsupported `dist_fun`: \"not-a-method\".",
    fixed = TRUE
  )
})

test_that("distance methods must be scalar strings", {
  expect_error(
    reg_inhomogeneity(regions_3d, raster_3d, dist_fun = character()),
    "`dist_fun` must be a single, non-empty character string.",
    fixed = TRUE
  )
})

test_that("logarithm units are forwarded to philentropy", {
  probability_raster = terra::rast(
    nrows = 1, ncols = 2, nlyrs = 2,
    xmin = 0, xmax = 2, ymin = 0, ymax = 1
  )
  terra::values(probability_raster) = rbind(c(0.5, 0.5), c(0.9, 0.1))

  region_ids = terra::rast(probability_raster[[1]])
  terra::values(region_ids) = 1:2
  cell_regions = sf::st_as_sf(terra::as.polygons(region_ids))
  whole_region = sf::st_as_sf(sf::st_union(cell_regions))

  inh_log2 = reg_inhomogeneity(
    whole_region, probability_raster,
    dist_fun = "jensen-shannon", unit = "log2"
  )
  inh_log = reg_inhomogeneity(
    whole_region, probability_raster,
    dist_fun = "jensen-shannon", unit = "log"
  )
  dis_log2 = reg_distinction(
    cell_regions, probability_raster,
    dist_fun = "jensen-shannon", unit = "log2"
  )
  dis_log = reg_distinction(
    cell_regions, probability_raster,
    dist_fun = "jensen-shannon", unit = "log"
  )

  expect_equal(inh_log2 * log(2), inh_log)
  expect_equal(dis_log2 * log(2), dis_log)
})
