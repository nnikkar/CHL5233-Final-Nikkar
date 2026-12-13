distribution_evidence <- function(x) {
  x <- x[is.finite(x)]
  result <- candidate_summary(x)
  result$iqr_outlier <- FALSE
  result$large_gap <- FALSE
  if (length(x) > 0) {
    q <- quantile(x, c(0.25, 0.75))
    iqr <- q[2] - q[1]
    if (iqr > 0) {
      result$iqr_outlier <- result$value < q[1] - 1.5 * iqr |
                            result$value > q[2] + 1.5 * iqr
    }
  }
  if (nrow(result) >= 3) {
    gaps <- diff(result$value)
    nearest <- pmin(c(Inf, gaps), c(gaps, Inf))
    result$large_gap <- nearest > 5 * median(gaps)
  }
  result$repeated_extreme <- result$large_gap & result$frequency >= 2  # changed from result$iqr_outlier
  result
}
