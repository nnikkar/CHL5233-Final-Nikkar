test_that("Named scoring weights are applied independently of list order", {
  weights <- list(
    known_code = 6L, suspicious_pattern = 2L, outside_range = 4L,
    mad_extreme = 2L, large_gap = 2L, repeated_extreme = 2L,
    common_central = -2L
  )
  ordered <- detect_missing(-30:30, known_codes = -1, scoring_weights = weights)
  reordered <- detect_missing(
    -30:30, known_codes = -1, scoring_weights = rev(weights)
  )

  expect_equal(ordered$value, -1)
  expect_equal(ordered$score, 6)
  expect_identical(reordered, ordered)
})

test_that("Bounds, thresholds, and weights reject malformed input", {
  expect_error(detect_missing(1:20, lower = "18"), "numeric scalar")
  expect_error(detect_missing(1:20, upper = NA_real_), "numeric scalar")
  expect_error(detect_missing(1:20, min_score = Inf), "finite nonnegative")

  weights <- WEIGHTS_DEFAULT
  weights$known_code <- Inf
  expect_error(detect_missing(1:20, scoring_weights = weights), "finite numeric")

  weights$known_code <- c(4, 5)
  expect_error(detect_missing(1:20, scoring_weights = weights), "finite numeric")

  names(weights)[1L] <- "outside_range"
  expect_error(detect_missing(1:20, scoring_weights = weights), "weight name")
})
