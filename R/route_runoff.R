#' Route runoff to the catchment outlet
#'
#' Delays and spreads flow moving down slope to the outlet using a time-delay histogram; with each time step's flow is divided over the following steps according to `h`.
#'
#' @param gen Runoff generated each time step before routing, in m per time step
#' @param h Time-delay histogram from [make_h()], the share of runoff reaching the outlet after 0, 1, 2, 3 ... time steps; should sum to 1
#' @return Specific discharge at the outlet each time step (m per time step) with the same length as `gen`. Note: runoff generated near the end of the simulation period hasn't reached the outlet point yet so is not included.
#' @export
route_runoff <- function(gen, h){
  n <- length(gen)
  out <- numeric(n)

  for (t in 1:n){
    for (k in seq_along(h)) {
      arrive <- t + k - 1
      if (arrive <= n){
        out[arrive] <- out[arrive] + h[k] * gen[t]
      }
    }
  }
  out
}
