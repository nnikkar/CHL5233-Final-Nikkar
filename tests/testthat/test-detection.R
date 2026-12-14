
test_that("Known sentinel values are detected correctly", {

  set.seed(123)
  x <- sample(18:80, 100, replace = TRUE)

  x[1:4] <- 999
  x[5:7] <- -1
  x[8:9] <- 777
  x[10] <- NA_real_

  result <- detect_missing(
    x, lower = 18, upper = 80,
    known_codes = c(-1, 999)
  )

  expect_equal(result$value, c(999, -1, 777))  # reordered values? c(999, 777, -1)
  expect_equal(result$frequency, c(4, 3, 2))   # changed freq to match reordered values
  expect_equal(result$score, c(16, 12, 12))    # changed from result$score bc of altered repeated_extreme, c(16, 12, 10)
  expect_true(all(result$classification == "High"))
})

test_that("Numeric patterns handle decimals and missing values", {

  x <- c(777, -999, 25.5, 77, 111, 777.5, NA, Inf)

  expect_equal(
    pattern_evidence(x),
    c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("Clean numerical data produces no false alarms in a simple case", {

  result <- detect_missing(1:20)

  expect_equal(nrow(result), 0)
})

test_that("Constant data is handled safely", {

  result <- detect_missing(rep(50, 100))

  expect_equal(nrow(result), 0)
})

test_that("Explicit missing and infinite values are excluded", {

  x <- c(1:20, 999, 999, NA, NaN, Inf, -Inf)
  expect_true(999 %in% detect_missing(x)$value)

  expect_identical(
    detect_missing(x),
    detect_missing(c(1:20, 999, 999))
  )
})

test_that("Invalid inputs produce errors", {

  expect_error(detect_missing(character(10)))
  expect_error(detect_missing(numeric(0)))
  expect_error(detect_missing(c(NA_real_, Inf)))
  expect_error(detect_missing(1:20, lower = 80, upper = 18))
  expect_error(detect_missing(1:20, min_score = -1))
})

test_that("Known sentinel codes are optional and customizable", {

  x <- -30:30

  automatic <- detect_missing(x)

  assisted <- detect_missing(x, known_codes = -1)

  expect_false(-1 %in% automatic$value)
  expect_true(-1 %in% assisted$value)
})

test_that("Higher thresholds return a subset of lower-threshold results", {

  x <- c(1:100, 999, 999, 777, -99)

  low <- detect_missing(x, min_score = 2)
  high <- detect_missing(x, min_score = 6)

  expect_true(all(high$value %in% low$value))
})

test_that("Visualization returns a valid ggplot object", {

  x <- c(18:80, 999, 999, 777, -1)

  result <- detect_missing(x, lower = 18, upper = 80)

  expect_s3_class(plot_missing(result), "ggplot")
})

test_that("Empty detection results produce an informative plot", {
  chart <- plot_missing(detect_missing(1:20))
  expect_s3_class(chart, "ggplot")
  expect_match(chart$labels$subtitle, "No candidates met")
})

test_that("Evidence sources use distinct colors and include score annotations", {
  candidates <- detect_missing(c(101:130, 317, 999, 999))
  chart <- plot_missing(candidates)
  built <- ggplot2::ggplot_build(chart)

  expect_setequal(chart$data$evidence_source, c(
    "Code, range, or pattern evidence", "Statistical evidence only"
  ))
  expect_length(unique(built$data[[1L]]$fill), 2L)
  expect_identical(chart$data$annotation, paste0(
    candidates$score, " | ", candidates$classification,
    " | n=", candidates$frequency
  ))

  candidates$evidence_source <- NULL
  expect_identical(
    plot_missing(candidates)$data$evidence_source,
    chart$data$evidence_source
  )
})

test_that("Extreme candidate values do not control the score axis", {
  candidates <- detect_missing(c(101:130, 317, 1e12))
  chart <- plot_missing(candidates)
  built <- ggplot2::ggplot_build(chart)

  expect_true(1e12 %in% candidates$value)
  expect_identical(
    rlang::quo_get_expr(chart$mapping$x),
    quote(.data$score)
  )
  bars <- built$data[[1L]]
  expect_equal(nrow(bars), nrow(candidates))
  bar_index <- match(as.integer(chart$data$candidate), as.numeric(bars$y))
  expect_false(anyNA(bar_index))
  expect_equal(
    bars$xmax[bar_index] - bars$xmin[bar_index],
    chart$data$score
  )
})

