test_that("utils (rescale)", {
  wad_subset <- elsar::get_wad_data()
  wad_rescaled <- rescale_raster(wad_subset)

  expect_equal(class(wad_rescaled)[1], "SpatRaster")
  expect_equal(terra::global(wad_rescaled, "min", na.rm = TRUE)[[1]], 0)
  expect_equal(terra::global(wad_rescaled, "max", na.rm = TRUE)[[1]], 1)
})

test_that("median_from_rast errors explain how to create the side-car", {
  tif <- tempfile(fileext = ".tif")
  r <- terra::rast(nrows = 4, ncols = 4, vals = seq(0, 1, length.out = 16))
  terra::writeRaster(r, tif, overwrite = TRUE)
  unlink(paste0(tif, ".aux.xml"))
  r <- terra::rast(tif)

  # No side-car at all
  expect_error(median_from_rast(r), "Side-car XML not found")
  expect_error(median_from_rast(r), "gdalinfo -hist", fixed = TRUE)

  # Side-car without a histogram (e.g. only statistics were computed)
  writeLines("<PAMDataset></PAMDataset>", paste0(tif, ".aux.xml"))
  expect_error(median_from_rast(r), "No <HistItem>", fixed = TRUE)
  expect_error(median_from_rast(r), "gdalinfo -hist", fixed = TRUE)

  # Following the instruction fixes it
  unlink(paste0(tif, ".aux.xml"))
  sf::gdal_utils("info", tif, options = "-hist", quiet = TRUE)
  expect_true(is.numeric(median_from_rast(r)))
})

test_that("get_file_type() gives each known extension its kind, ignoring a query string", {
  expect_identical(attr(get_file_type("x.tif"), "kind"), "raster")
  expect_identical(attr(get_file_type("x.vrt"), "kind"), "raster")
  expect_identical(attr(get_file_type("x.gpkg"), "kind"), "vector")
  expect_identical(attr(get_file_type("x.fgb"), "kind"), "vector")
  # the value is still the extension: comparisons work as before
  expect_true(get_file_type("x.gpkg") == "gpkg")
  expect_true(get_file_type("x.tif") %in% c("tif", "tiff"))
  z <- get_file_type("/vsicurl/https://zenodo.org/records/1/files/x.tif?download=1")
  expect_true(z == "tif")
  expect_identical(attr(z, "kind"), "raster")
})

test_that("get_file_type() asks GDAL about .json, no extension and unknown extensions", {
  skip_if_not_installed("sf")
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  pts <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 4326))
  sf::st_write(pts, file.path(d, "areas.json"), driver = "GeoJSON", quiet = TRUE)
  j <- get_file_type(file.path(d, "areas.json"))
  expect_true(j == "json")
  expect_identical(attr(j, "kind"), "vector")
  r <- terra::rast(nrows = 2, ncols = 2, vals = 1:4)
  terra::writeRaster(r, file.path(d, "grid.tif"))
  file.copy(file.path(d, "grid.tif"), file.path(d, "grid"))
  n <- get_file_type(file.path(d, "grid"))
  expect_true(n == "raster")
  expect_identical(attr(n, "kind"), "raster")
  file.copy(file.path(d, "grid.tif"), file.path(d, "grid.img2"))
  expect_identical(attr(get_file_type(file.path(d, "grid.img2")), "kind"), "raster")
  writeLines("not geodata", file.path(d, "notes.txt"))
  expect_error(get_file_type(file.path(d, "notes.txt")), "extension '.txt' is not one elsar knows")
  writeLines("not geodata", file.path(d, "blob"))
  expect_error(get_file_type(file.path(d, "blob")), "has no file extension")
})

test_that("get_file_type() says plainly when GDAL cannot read GeoParquet", {
  local_mocked_bindings(gdal_has_driver = function(name) FALSE)
  expect_error(get_file_type("areas.parquet"), "has no Parquet driver")
  local_mocked_bindings(gdal_has_driver = function(name) TRUE)
  expect_identical(attr(get_file_type("areas.parquet"), "kind"), "vector")
})

test_that("elsar_load_data() reads a raster and a vector whose extensions it did not know", {
  skip_if_not_installed("sf")
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  r <- terra::rast(nrows = 2, ncols = 2, vals = 1:4)
  terra::writeRaster(r, file.path(d, "grid.tif"))
  file.copy(file.path(d, "grid.tif"), file.path(d, "grid"))
  expect_s4_class(suppressMessages(elsar_load_data(file_path = d, file_name = "grid")), "SpatRaster")
  pts <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 4326))
  sf::st_write(pts, file.path(d, "pts.fgb"), driver = "FlatGeobuf", quiet = TRUE)
  sf::st_write(pts, file.path(d, "pts.json"), driver = "GeoJSON", quiet = TRUE)
  expect_s3_class(suppressMessages(elsar_load_data(file_path = d, file_name = "pts.fgb")), "sf")
  expect_s3_class(suppressMessages(elsar_load_data(file_path = d, file_name = "pts.json")), "sf")
})
