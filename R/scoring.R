score_candidates <- function(x, lower = -Inf, upper = Inf, known_codes = c(-1, -9, -99, -999, 999, 9999)) {
  x <- x[is.finite(x)]
  result <- statistical_evidence(x, lower, upper, known_codes)
  dist <- distribution_evidence(x)
  result$suspicious_pattern <- pattern_evidence(result$value)
  result$iqr_outlier <- dist$iqr_outlier
  result$large_gap <- dist$large_gap
  result$repeated_extreme <- dist$repeated_extreme
  result$mad_extreme <- !is.na(result$mad_distance) & result$mad_distance > 5
  result$common_central <- !is.na(result$mad_distance) &
    result$mad_distance <= 1 &
    result$frequency >= max(2, ceiling(0.05 * length(x)))
  result$score <- 4 * result$known_code +
                  2 * result$suspicious_pattern +
                  4 * result$outside_range +
                  2 * result$mad_extreme +
                  2 * result$large_gap +
                  2 * result$repeated_extreme -
                  2 * result$common_central
  result$classification <- ifelse(result$score >= 7, "High",
    ifelse(result$score >= 4, "Moderate",
    ifelse(result$score >= 1, "Low", "No evidence")))
  result[order(-result$score), ]
}
