test_that("hasStableD() compares the eigenvalues of D with the bound", {
  w <- matrix(c(1, 0.9, 0), nrow = 1)
  F <- rbind(c(1, 0.9, 0), c(0, 0.9, 0), c(0, 0, 0.5))
  for (alpha in c(0.3, 1.5, 2.5)) {
    g <- matrix(c(alpha, 0.1, 0))
    largest <- max(Mod(eigen(F - g %*% w, only.values = TRUE)$values))
    expect_identical(hasStableD(F, g, w, largest + 1e-6), TRUE)
    expect_identical(hasStableD(F, g, w, largest - 1e-6), FALSE)
  }
  expect_identical(hasStableD(F, matrix(c(NaN, 0, 0)), w, 10), FALSE)
})

test_that("checkAdmissibility() rejects parameters outside their bounds", {
  env <- list(F = matrix(1), g = matrix(0.5), w.transpose = matrix(1))
  expect_identical(checkAdmissibility(env), TRUE)
  expect_identical(checkAdmissibility(env, box.cox = 1), FALSE)
  expect_identical(checkAdmissibility(env, small.phi = 0.7), FALSE)
  expect_identical(checkAdmissibility(env, ar.coefs = 1.2), FALSE)
  expect_identical(checkAdmissibility(env, ma.coefs = 1.2), FALSE)
  env$g <- matrix(2.5)
  expect_identical(checkAdmissibility(env), FALSE)
})
