#' Hydrological enforcing digital elevation model
#'
#' This functions breaches and fills depressions at least cost across a digital elevation model at least cost, so that water always flows down slope and is unable to pool due to processing artefacts.
#' Breaching cuts a path through each depression to ensure water moves down slope and any depression beyond a given distance (`dist`) are filled and given a small slope gradient.
#' This function uses the package WhiteboxTools' function breaches at least-cost breaching (see [Lindsay, 2015](https://onlinelibrary.wiley.com/doi/abs/10.1002/hyp.10648);
#' [Wu and Brown, 2026](https://cran.r-project.org/package=whitebox)).
#'
#' Needs the whitebox package and the WhiteboxTools program: install them
#' with `install.packages("whitebox")` then `whitebox::install_whitebox()`.
#'
#' @param dem A `SpatRaster` of elevation (m) with `NA` outside the catchment
#' @param dist maximum search distance for breach path in cells
#' @param fill If set `TRUE` remaining unbreached depressions will be filled
#' @param flat_increment Elevation increment applied to flat areas (m) so they slope down slope. Default `0.001`
#' @return A hydrological enforced `SpatRaster` digital elevation model (m)
#' @export
hydro_enforce_dem <- function(dem, dist = 20, fill = TRUE, flat_increment = 0.001){
  if (!requireNamespace("whitebox", quietly = TRUE)) {
    stop("hydro_enforce_dem() needs the whitebox package: install.packages(\"whitebox\")")
  }
  if (!isTRUE(whitebox::check_whitebox_binary())) {
    stop("hydro_enforce_dem) needs WhiteboxTools: run whitebox::install_whitebox()")
  }
  if (terra::crs(dem) == "") {
    stop("dem has no coordinate reference system to set one use terra::crs(dem) <- \"EPSG:27700\" (or your own CRS)")
  }

  in_file  <- tempfile(fileext = ".tif")
  out_file <- tempfile(fileext = ".tif")

  terra::writeRaster(dem, in_file, datatype = "FLT4S", NAflag = -9999,
                     gdal = c("COMPRESS=NONE"))

  whitebox::wbt_breach_depressions_least_cost(
    dem = in_file, output = out_file,
    dist = dist, fill = fill, flat_increment = flat_increment
  )

  if (!file.exists(out_file)) stop("WhiteboxTools did not produce an output file")
  out <- terra::toMemory(terra::rast(out_file))
  names(out) <- names(dem)
  out
}

