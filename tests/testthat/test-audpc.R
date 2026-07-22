test_that("audpc calculates correct area for known values", {
  days <- c(10, 20, 30)
  severity <- c(0.1, 0.2, 0.5)

  # Interval 1: (0.1 + 0.2)/2 * 10 = 1.5
  # Interval 2: (0.2 + 0.5)/2 * 10 = 3.5
  # Total AUDPC = 5.0
  expect_equal(audpc(days, severity), 5.0)
})

test_that("audpc handles standardization correctly", {
  days <- c(10, 20, 30)
  severity <- c(0.1, 0.2, 0.5)

  # Total area = 5.0, total duration = 20 -> sAUDPC = 0.25
  expect_equal(audpc(days, severity, standardize = TRUE), 0.25)
})

test_that("audpc returns NA for insufficient data points", {
  expect_true(is.na(audpc(c(10), c(0.5))))
  expect_true(is.na(audpc(numeric(0), numeric(0))))
})

test_that("audpc throws error when vector lengths differ", {
  expect_error(audpc(c(1, 2, 3), c(0.1, 0.2)))
})

test_that("summarise_audpc computes relative metrics correctly", {
  df <- data.frame(
    trt = rep(c("control", "fungicide"), each = 3),
    day = rep(c(0, 7, 14), times = 2),
    sev = c(0.1, 0.4, 0.8, 0.1, 0.2, 0.3)
  )

  res <- summarise_audpc(
    data = df,
    time_col = "day",
    disease_col = "sev",
    group_cols = "trt",
    truncate = FALSE,
    relative_to = "control"
  )

  expect_named(res, c("trt", "audpc", "audpc_relative_pct", "efficacy_pct"))
  expect_equal(res$efficacy_pct[res$trt == "fungicide"] > 0, TRUE)
})
