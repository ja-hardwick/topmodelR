#' Flow distance to the catchment outlet
#'
#' This function calculates the distance water moves down stream to the catchment outlet along its flow path (D8: to the steepest downstream neighbouring cell) to the catchment outlet. Flow path distance is split
#' into two discrete parts - (i) along the hill slope to the nearest river cell and (ii) along the river downstream to the catchment outlet. The output from this function can be used within [make_h()] to compute the time-delay histogram for the catchment outlet.
#'
#' If a given cells flow path terminates before reaching a river cell, e.g. depression within the digital elevation model, then the whole flow path is counted as hill slope
#'
#' @param dem A `SpatRaster` hydrological enforced digital elevation model (m)
#' @param river_network A optional logical `SpatRaster` of river cells on the same grid as `dem`. If `NULL` river cells are those with than `river-cells` up slope drainage area
#' @param river_cells Number of up slope cells that drain through a given cell, used when `river_network` is set to `NULL`. Deafult value is 400
#' @param seed Set seed to break ties between equally steep neighbouring cells so D8 becomes repeatable, `NULL` can be used is want process to be random
#' @return A `SpatRaster` with two layers: `hill` distance to first river cell (0 on river cells) and `chan` the distance along the river to the outlet
#' @export
channel_distance <- function(dem, river_network = NULL, river_cells = 400, seed = 1) {
  if (!inherits(dem, "SpatRaster")) stop("`dem` must be a SpatRaster")
  if (!is.null(seed)) withr::local_seed(seed)

  fdir <- terra::terrain(dem, v = "flowdir")
  if (is.null(river_network)) river_network <- terra::flowAccumulation(fdir) > river_cells
  terra::compareGeom(dem, river_network)

  cs <- terra::res(dem)[1]
  fd <- terra::values(fdir)[, 1]
  rv <- terra::values(river_network)[, 1] %in% TRUE
  ok <- !is.na(terra::values(dem)[, 1])

  codes <- c(1, 2, 4, 8, 16, 32, 64, 128)
  drow <- c(0, 1, 1, 1, 0, -1, -1, -1)
  dcol <- c(1, 1, 0, -1, -1, -1, 0, 1)
  steps <- cs * c(1, sqrt(2), 1, sqrt(2), 1, sqrt(2), 1, sqrt(2))
  k <- match(fd, codes)
  rc <- terra::rowColFromCell(dem, seq_len(terra::ncell(dem)))
  down <- terra::cellFromRowCol(dem, rc[, 1] + drow[k], rc[, 2] + dcol[k])
  down[!ok] <- NA
  down[!is.na(down) & !ok[down]] <- NA
  len <- steps[k]
  go <- !is.na(down)
  d <- ifelse(go, down, 1)

  to_end <- ifelse(ok & !go, 0, NA)
  hill <- ifelse(ok & rv, 0, NA)
  chan <- ifelse(ok & !go, 0, NA)
  repeat {
    n_to <- ifelse(ok & go, len + to_end[d], to_end)
    n_hill <- ifelse(ok & go & !rv, len + hill[d], hill)
    n_chan <- ifelse(ok & go, ifelse(rv, len, 0) + chan[d], chan)
    if (identical(n_to, to_end) && identical(n_hill, hill) && identical(n_chan, chan)) break
    to_end <- n_to; hill <- n_hill; chan <- n_chan
  }

  lost <- ok & is.na(hill)
  if (any(lost)) {
    message(sum(lost), " cell(s) don't reach the river network; ",
            "their whole flow path counts as hillslope")
    hill[lost] <- to_end[lost]
    chan[lost] <- 0
  }

  out <- c(terra::setValues(terra::rast(dem), hill),
           terra::setValues(terra::rast(dem), chan))
  names(out) <- c("hill", "chan")
  out
}
