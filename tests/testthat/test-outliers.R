test_that("outlier helper reports PASSED when nothing is flagged", {
  res <- .se_check_outliers(list(a = c(1, 2, 3, 4, 5, 6, 7, 8)))
  expect_equal(res$status, "PASSED")
})

test_that("outlier helper flags an extreme value as NOTE with counts", {
  res <- .se_check_outliers(list(a = c(1, 2, 3, 4, 5, 6, 7, 8, 100)))
  expect_equal(res$status, "NOTE")
  expect_match(res$detail, "1 of 9")
})

test_that("outlier helper reports which group has the hit", {
  res <- .se_check_outliers(list(A = c(1, 2, 3, 4, 5, 6, 7, 8, 100),
                                 B = c(1, 2, 3, 4, 5, 6, 7, 8)))
  expect_match(res$detail, "A: 1")
})

test_that("outlier helper does not assess groups with IQR of zero", {
  res <- .se_check_outliers(list(a = c(5, 5, 5, 5, 5, 5, 6)))
  expect_equal(res$status, "NOTE")
  expect_match(res$detail, "could not be assessed")
})

test_that("residual outlier helper flags a large standardized residual", {
  x <- 1:30
  y <- 2 * x + rep(c(-1, 1), 15)
  y[15] <- y[15] + 60
  expect_equal(.se_check_std_residuals(lm(y ~ x))$status, "NOTE")
})

test_that("residual outlier helper passes on clean data", {
  x <- 1:30
  y <- 2 * x + rep(c(-1, 1), 15)
  expect_equal(.se_check_std_residuals(lm(y ~ x))$status, "PASSED")
})
