test_that("Evidence labels preserve expected candidates and scores", {
  result <- detect_missing(c(1:30, 317, 999))
  expect_equal(result$value, c(999, 317))
  expect_equal(result$score, c(6, 4))
  expect_identical(result$classification, c("Moderate", "Moderate"))
  expect_identical(result$evidence_source, c(
    "Code, range, or pattern evidence", "Statistical evidence only"
  ))
})

test_that("Supplied codes and bounds contribute to the evidence label", {
  coded <- detect_missing(-30:30, known_codes = -1)
  bounded <- detect_missing(1:20, lower = 2)
  label <- "Code, range, or pattern evidence"
  expect_identical(coded$evidence_source[coded$value == -1], label)
  expect_identical(bounded$evidence_source[bounded$value == 1], label)
})

test_that("An empty candidate table retains a character evidence column", {
  result <- detect_missing(1:20)
  expect_equal(nrow(result), 0L)
  expect_identical(result$evidence_source, character(0))
})
