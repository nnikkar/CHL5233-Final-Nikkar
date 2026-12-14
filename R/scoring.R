WEIGHTS_DEFAULT <- list(
  known_code = 4,
  suspicious_pattern = 2,
  outside_range = 4,
  mad_extreme = 2,
  large_gap = 2,
  repeated_extreme = 2,
  common_central = -2
)

score_candidates <- function(
  x, 
  lower = -Inf, 
  upper = Inf, 
  known_codes = c(-1, -9, -99, -999, 999, 9999),
  scoring_weights = WEIGHTS_DEFAULT
) {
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

  result$score <- scoring_weights[["known_code"]] * result$known_code +
                  scoring_weights[["suspicious_pattern"]] * result$suspicious_pattern +
                  scoring_weights[["outside_range"]] * result$outside_range +
                  scoring_weights[["mad_extreme"]] * result$mad_extreme +
                  scoring_weights[["large_gap"]] * result$large_gap +
                  scoring_weights[["repeated_extreme"]] * result$repeated_extreme +
                  scoring_weights[["common_central"]] * result$common_central
  
  result$classification <- ifelse(result$score >= 7, "High",
    ifelse(result$score >= 4, "Moderate",
    ifelse(result$score >= 1, "Low", "No evidence")))
  result[order(-result$score), ]
}
