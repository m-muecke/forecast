# A unit test for bats function
test_that("tests for a non-ts object", {
  set.seed(123)
  abc <- rnorm(50, 5, 1)
  fit <- bats(abc, use.box.cox = TRUE, use.parallel = FALSE)
  expect_false(fit$lambda == 0)
  expect_output(print(fit), "Seed States")
  expect_null(attr(fit$seed.states, "lambda"))
  expect_length(residuals(fit), 50L)
  plot(fit)
  expect_equal(bats(1, use.box.cox = TRUE, use.parallel = FALSE)$AIC, -Inf)
  expect_equal(bats(-1, use.box.cox = TRUE, use.parallel = FALSE)$AIC, -Inf)
})

test_that("Test parallel of bats", {
  abc <- rnorm(50, 5, 1)
  skip_on_cran()
  skip_on_ci()
  expect_gt(bats(abc, use.box.cox = TRUE, use.parallel = TRUE)$lambda, 0.999)
})

test_that("bats() works in parallel with a single model combination", {
  fit <- bats(
    USAccDeaths,
    use.box.cox = FALSE,
    use.damped.trend = TRUE,
    use.arma.errors = FALSE,
    use.parallel = TRUE
  )
  expect_null(fit$lambda)
  expect_gt(fit$damping.parameter, 0)
  expect_equal(fit$seasonal.periods, 12)
})

test_that("bats() errors when model is not a bats object", {
  expect_snapshot(error = TRUE, {
    bats(USAccDeaths, model = ses(USAccDeaths))
    bats(USAccDeaths, model = structure(list(), class = c("tbats", "bats")))
  })
})

test_that("bats() errors when refitting a constant model", {
  expect_snapshot(error = TRUE, {
    bats(USAccDeaths, model = bats(ts(rep(5, 30))))
  })
})

test_that("bats() and tbats() refit a previous model", {
  fit <- bats(USAccDeaths, use.parallel = FALSE)
  expect_s3_class(bats(ldeaths, model = fit), "bats")
  expect_s3_class(tbats(ldeaths, model = fit), "bats")
})

test_that("bats() refit keeps the bias adjustment of the model", {
  fit <- bats(
    AirPassengers,
    use.box.cox = TRUE,
    use.trend = FALSE,
    use.arma.errors = FALSE,
    use.parallel = FALSE,
    biasadj = TRUE
  )
  expect_equal(fitted(bats(AirPassengers, model = fit)), fitted(fit))
  refit <- bats(AirPassengers, model = fit, biasadj = FALSE)
  expect_identical(attr(refit$lambda, "biasadj"), FALSE)
  expect_lt(max(fitted(refit) - fitted(fit)), 0)
})

test_that("calcTBATSFaster() follows the state space recursion", {
  n <- 30
  y <- matrix(100 + sin(1:n), nrow = 1)
  ar <- matrix(c(0.4, -0.2), nrow = 1)
  ma <- matrix(0.3, nrow = 1)
  periods <- c(4L, 7L)
  g <- makeBATSGMatrix(0.3, 0.1, c(0.05, 0.02), periods, 2L, 1L)
  bats_model <- list(
    w = makeBATSWMatrix(0.9, periods, ar, ma)$w.transpose,
    g = g$g,
    F = makeFMatrix(0.3, 0.1, 0.9, periods, g$gamma.bold.matrix, ar, ma)
  )
  gamma_bold <- matrix(c(0.05, 0.05, 0.02, 0.02), nrow = 1)
  tbats_model <- list(
    w = makeTBATSWMatrix(0.9, 2L, ar, ma, 4L)$w.transpose,
    g = matrix(c(0.3, 0.1, gamma_bold, 1, 0, 1)),
    F = makeTBATSFMatrix(0.3, 0.1, 0.9, 12, 2L, gamma_bold, ar, ma)
  )

  for (model in list(bats_model, tbats_model)) {
    d <- ncol(model$F)
    x0 <- matrix(seq_len(d) / d)
    # Filled in place, so each needs its own memory
    y_hat <- matrix(0, 1, n)
    e <- matrix(0, 1, n)
    x <- matrix(0, d, n)
    calcTBATSFaster(y, y_hat, model$w, model$F, x, model$g, e, x0)

    previous <- cbind(x0, x[, -n])
    expect_equal(y_hat, model$w %*% previous)
    expect_equal(e, y - y_hat)
    expect_equal(x, model$F %*% previous + model$g %*% e)
  }
})
