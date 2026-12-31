make_plane <- function(n = 10, cs = 10) {
  z <- matrix(rep(seq(100, 100 - (n - 1), by = -1), each = n), n, n, byrow = FALSE)
  z <- t(z)                                           # rows fall from top to bottom
  terra::rast(z, crs = "EPSG:27700", extent = terra::ext(0, n * cs, 0, n * cs))
}

test_that("returns a SpatRaster named ti on the same grid", {
  dem <- make_plane()
  ti  <- compute_ti(dem, method = "d8")
  expect_s4_class(ti, "SpatRaster")
  expect_equal(names(ti), "ti")
  expect_true(terra::compareGeom(ti, dem))
})

test_that("d8: index rises down slope, with no infinite values", {
  dem <- make_plane()
  ti  <- terra::as.matrix(compute_ti(dem, method = "d8"), wide = TRUE)
  mid <- ti[, 5]                                      # a column down the middle
  expect_true(all(diff(mid) > 0))                     # more upslope area further down
  expect_false(any(is.infinite(ti)))                  # no log(0) on ridge cells
})

test_that("d8 gives the same index with the same seed", {
  dem <- make_plane()
  a <- compute_ti(dem, method = "d8", seed = 1)
  b <- compute_ti(dem, method = "d8", seed = 1)
  expect_equal(terra::values(a), terra::values(b))
})

test_that("slope never falls below min_slope", {
  flat <- terra::rast(matrix(50, 10, 10), crs = "EPSG:27700",
                      extent = terra::ext(0, 100, 0, 100))
  tanb <- slope_tanb(flat, min_slope = 0.001)
  expect_true(all(terra::values(tanb) >= 0.001, na.rm = TRUE))
})

test_that("quinn: index rises down a tilted plane", {
  skip_on_cran()
  skip_if_not(whitebox::check_whitebox_binary(), "WhiteboxTools not installed")
  dem <- make_plane()
  ti  <- terra::as.matrix(compute_ti(dem, method = "quinn"), wide = TRUE)
  expect_true(all(diff(ti[2:9, 5]) > 0))              # interior of the middle column
  expect_false(any(is.infinite(ti)))
})

test_that("bad input gives clear errors", {
  expect_error(compute_ti(matrix(1, 3, 3)), "SpatRaster")
  expect_error(compute_ti(make_plane(), method = "nonsense"), "should be one of")
})
