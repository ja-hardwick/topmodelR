#' Topographic index classes
#'
#' Takes topographic index values from `compute_ti()` and then divides them into evenly spaced classes to be passed to `run_topmodel()`, the area fraction of each group is also calculated.
#' @param ti A `SpatRaster` of topographic index values
#' @param n number of classes with default set to `16`
#' @return Data frame with one row per class and two columns:
#'  \describe{
#'  \item{Index}{mean topographic index of the class}
#'  \item{Area}{fraction of the catchment in the class, sums to 1}
#'  }
#' @export
make_classes <- function(ti, n = 16) {
  if (!inherits(ti, "SpatRaster")) stop("`ti` must be a SpatRaster")
  if (n < 1) stop("`n` must be at least 1")

  v <- terra::values(ti, na.rm = TRUE)[, 1]
  if (length(v) == 0) stop("`ti` has no values")
  if (min(v) == max(v)) return(data.frame(index = v[1], area = 1))

  breaks <- seq(min(v), max(v), length.out = n + 1)
  cls    <- findInterval(v, breaks, all.inside = TRUE)

  out <- data.frame(index = as.numeric(tapply(v, cls, mean)),
                    area  = as.numeric(table(cls)) / length(v))
  out[order(-out$index), , drop = FALSE] |> `rownames<-`(NULL)
}
