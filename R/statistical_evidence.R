statistical_evidence <- function(x, lower = -Inf, upper = Inf, known_codes = c(-1, -9, -99, -999, 999, 9999)) {
  result <- candidate_summary(x, known_codes)
  center <- median(x, na.rm = TRUE)
  spread <- stats::mad(x, na.rm = TRUE)
  result$outside_range <- result$value < lower | result$value > upper
  result$mad_distance <- if (is.finite(spread) && spread > 0) {
    abs(result$value - center) / spread
  } else {
    rep(NA_real_, nrow(result))
  }
  result
}
