test_that("loess2d and splines2d do not depend on the order of the columns", {
  set.seed(1)
  noise <- cbind(rnorm(200), rnorm(200, sd = 0.05))

  for (index in list(loess2d(), splines2d())) {
    expect_equal(index(noise), index(noise[, 2:1]))
  }
})

test_that("loess2d does not depend on the scale of the variables", {
  set.seed(1)
  x <- runif(200, -1, 1)
  y <- x^2 + rnorm(200, sd = 0.05)
  index <- loess2d()

  expect_equal(index(cbind(x, y)), index(cbind(10 * x, y)))
  expect_equal(index(cbind(y, x)), index(cbind(y, 10 * x)))
})
