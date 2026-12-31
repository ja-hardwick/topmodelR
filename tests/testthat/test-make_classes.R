ti_test <- function() {
  set.seed(1)
  terra::rast(matrix(rnorm(400, mean = 7, sd = 1.5), 20, 20),
              crs = "EPSG:27700", extent = terra::ext(0, 200, 0, 200))
}

test_that("areas sum to 1 and rows run from highest index to lowest", {
  cl <- make_classes(ti_test(), n = 16)
  expect_equal(sum(cl$area), 1)
  expect_true(all(diff(cl$index) < 0))
  expect_lte(nrow(cl), 16)
})

test_that("the area-weighted mean index equals the mean of the map (lambda)", {
  ti <- ti_test()
  cl <- make_classes(ti, n = 16)
  expect_equal(sum(cl$index * cl$area), mean(terra::values(ti), na.rm = TRUE))
})

test_that("a constant index gives one class", {
  ti <- terra::rast(matrix(5, 5, 5))
  expect_equal(make_classes(ti), data.frame(index = 5, area = 1))
})
