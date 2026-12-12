test_that("logistic_interpret accepts text outcomes and states the event", {
  set.seed(1)
  x <- rnorm(60)
  d <- data.frame(x = x,
                  lab = ifelse(rbinom(60, 1, plogis(1.2 * x)) == 1, "Yes", "No"))
  res <- suppressMessages(logistic_interpret(lab ~ x, data = d))
  expect_equal(res$event_level, "Yes")
  expect_equal(res$reference_level, "No")
})

test_that("logistic_interpret rejects numeric outcomes not coded 0/1", {
  d <- data.frame(x = rnorm(30), y = rep(c(1, 2), 15))
  expect_error(logistic_interpret(y ~ x, data = d), "0/1")
})

test_that("analyze routes a binary outcome with a numeric predictor to logistic", {
  set.seed(1)
  x <- rnorm(60)
  d <- data.frame(x = x, y = rbinom(60, 1, plogis(1.2 * x)))
  invisible(capture.output(
    out <- suppressMessages(analyze(formula = y ~ x, data = d))
  ))
  expect_s3_class(out, "statease_logistic")
})
