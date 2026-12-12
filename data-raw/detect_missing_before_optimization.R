detect_missing <- function(x, lower = -Inf, upper = Inf, min_score = 4, known_codes = numeric(0)) {
  stopifnot(is.numeric(x), !is.complex(x), is.null(dim(x)))
  stopifnot(length(lower) == 1, length(upper) == 1, lower <= upper)
  stopifnot(length(min_score) == 1, is.finite(min_score), min_score >= 0)
  if (!any(is.finite(x))) stop("No finite numerical observations.")

  stopifnot(is.numeric(known_codes), !is.complex(known_codes),
            is.null(dim(known_codes)), all(is.finite(known_codes)))
  result <- score_candidates(x, lower, upper, known_codes)

  labels <- c(
    known_code = "Known missing code",
    suspicious_pattern = "Suspicious numeric pattern",
    outside_range = "Outside valid range",
    mad_extreme = "Extreme MAD distance",
    large_gap = "Large adjacent gap",
    repeated_extreme = "Repeated extreme value",
    common_central = "Common central value (penalty)"
  )

  result$reasons <- vapply(seq_len(nrow(result)), function(i) {
    flags <- unlist(result[i, names(labels)], use.names = FALSE)
    paste(labels[flags], collapse = "; ")
  }, character(1))

  result <- result[result$score >= min_score, ]
  rownames(result) <- NULL
  result
}
