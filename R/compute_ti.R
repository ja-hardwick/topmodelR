#' Calculates topographic index
#'
#' This function calculates the topographic index of each cell within the digital elevation model using the following formula:
#' `ln(a/tan (beta))`
#' Topographic index orders cells by potential to become saturated and thus generate runoff. First flow direction is calculated (using D8)
#' @param dem A `SpatRaster` breached digital elevation model (m)
#' @param min_slope minimum slope allowed to prevent division by `0` on flat cells, default is `0.001`
#' @param method Method used to calculate flow direction: `"quinn"`, `"fd8"` or `"d8"`.
#' @param seed A random seed for flow directions which enables consistent flow direction calculations only used when `method = D8`
#' @return A `SpatRaster` of topographic index values \eqn{\ln(\mathrm{m})}
#' @export
compute_ti <- function(dem, min_slope = 0.001, method = c("quinn", "fd8", "d8"),
                       seed = 1) {
  method <- match.arg(method)
  if (!inherits(dem, "SpatRaster")) stop("`dem` must be a SpatRaster")

  a <- upslope_area(dem, method, seed)
  tanb <- slope_tanb(dem, min_slope)

  ti <- log(a / tanb)
  names(ti) <- "ti"
  ti
}

#' Upslope area per unit contour length
#' @noRd
upslope_area <- function(dem, method, seed) {
  if (method == "d8") {
    if (!is.null(seed)) withr::local_seed(seed)      # D8 breaks ties at random
    acc <- terra::flowAccumulation(terra::terrain(dem, v = "flowdir"))
    # The upslope area must include the cell itself, so no cell has zero area
    if (terra::global(acc, "min", na.rm = TRUE)[1, 1] < 1) acc <- acc + 1
    return(terra::res(dem)[1] * acc)                 # (cells x cs^2) / cs of contour
  }

  if (!whitebox::check_whitebox_binary())
    stop("method = '", method, "' needs WhiteboxTools: run whitebox::install_whitebox() once")

  f_dem <- tempfile(fileext = ".tif")
  f_sca <- tempfile(fileext = ".tif")
  on.exit(unlink(c(f_dem, f_sca)), add = TRUE)
  terra::writeRaster(dem, f_dem)

  if (method == "quinn") {
    whitebox::wbt_quinn_flow_accumulation(dem = f_dem, output = f_sca,
                                          out_type = "specific contributing area")
  } else {
    whitebox::wbt_fd8_flow_accumulation(dem = f_dem, output = f_sca,
                                        out_type = "specific contributing area")
  }
  a <- terra::rast(f_sca) * 1
  terra::mask(a, dem)
}

#' Slope tan(beta),
#' @noRd
slope_tanb <- function(dem, min_slope = 0.001) {
  dem_pad <- terra::extend(dem, 1)                   # one empty ring of cells
  dem_pad <- terra::focal(dem_pad, w = 3, fun = mean, na.rm = TRUE, na.policy = "only")
  tanb    <- tan(terra::terrain(dem_pad, v = "slope", unit = "radians"))
  tanb    <- terra::mask(terra::crop(tanb, dem), dem)   # back to the original grid and catchment
  terra::clamp(tanb, lower = min_slope)
}
