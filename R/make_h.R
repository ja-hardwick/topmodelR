#' Time-delay histogram for water routing
#'
#' This functions calculates the time-delay histrogram that routes runoff to the catchment outlet. Taking each cells flow path distance to the outlet from [channel_distance()] combined with an inputable velocitiy for both hill slope and in-channel a travel time histogram can be constructed. Cells are grouped by the time step in which the water leaving the cell would arrive at the catchment outlet
#' allowing for the share of the catchment for each time-delay group to be established.
#' @param cd Flow path distance as either `SpatRaster` from [channel_distance()], a matrix/data frame with distance values or just a vector single flow path distances
#' @param vr In-channel river velocity (m per hour)
#' @param vh Hill slope velocity (m per hour), default is `vr`
#' @param dt Time step (hours)
#' @return A numeric vector of the share of catchment water arriving at the outlet after a given time step summing to 1
#' @export
make_h <- function(cd, vr, vh = vr, dt = 1) {
  if (any(c(vr, vh) <= 0)) stop("velocities must be positive")
  if (inherits(cd, "SpatRaster")) cd <- terra::values(cd)
  if (!is.null(dim(cd)) && ncol(cd) == 1) cd <- cd[, 1]
  if (is.null(dim(cd))) {
    tt <- cd / vr
  } else {
    if (!all(c("hill", "chan") %in% colnames(cd)))
      stop("`cd` needs columns (or layers) 'hill' and 'chan', as from channel_distance()")
    tt <- cd[, "hill"] / vh + cd[, "chan"] / vr
  }
  tt <- tt[!is.na(tt)]
  if (!length(tt)) stop("`cd` has no values")
  k <- floor(tt / dt)
  tabulate(k + 1, nbins = max(k) + 1) / length(tt)
}
