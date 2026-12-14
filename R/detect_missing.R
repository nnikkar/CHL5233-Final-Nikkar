#' Detect Potential Hidden Missing Values
#'
#' Identifies suspicious numerical values using statistical evidence,
#' frequency analysis, numeric patterns and optional domain knowledge.
#'
#' @param x A numeric vector with at least one finite value.
#' @param lower,upper Inclusive valid bounds. Defaults are `-Inf` and `Inf`.
#' @param min_score Minimum score to report. Defaults to 4.
#' @param known_codes Finite numeric codes from the user. Defaults to `numeric(0)`.
#' @param scoring_weights Named list of finite numeric weights, in any order.
#'   Defaults are `known_code = 4`, `suspicious_pattern = 2`,
#'   `outside_range = 4`, `mad_extreme = 2`, `large_gap = 2`,
#'   `repeated_extreme = 2`, and `common_central = -2`.
#' @return A data frame with one row per reported value, including frequency,
#'   evidence flags, score, concern level, reasons, and `evidence_source`.
#' @details Scores of 7 or more are High, 4 to below 7 are Moderate,
#'   1 to below 4 are Low, and below 1 is No evidence.
#'   The reporting threshold is applied separately.
#'
#'   The evidence source is Code, range, or pattern evidence when any
#'   of those flags is present, and Statistical evidence only otherwise.
#'   The label does not change scores. Check candidates against the codebook
#'   or source records before recoding them.
#'
#'   Missing and infinite values are excluded. The IQR flag is returned
#'   for reference and does not contribute points.
#' @importFrom stats median quantile
#' @export
#' @examples
#' x <- c(18:80, 999, 999, 777, -1)
#' detect_missing(x, lower = 18, upper = 80)
detect_missing <- function(x, lower = -Inf, upper = Inf, min_score = 4, known_codes = numeric(0), scoring_weights = WEIGHTS_DEFAULT) {
  # Exception handling for params: check proper data types, assumptions hold for relation 
  # between params, optional list/vector params formatted correctly
  stopifnot(
    "'x' must be a vector of defined numerical values." = is.numeric(x) & !is.complex(x) & is.null(dim(x)) 
  )
  is_numeric_scalar <- function(value) {
    is.numeric(value) && !is.complex(value) && is.null(dim(value)) &&
      length(value) == 1L && !is.na(value)
  }
  stopifnot(
    "'lower' must be a numeric scalar." = is_numeric_scalar(lower),
    "'upper' must be a numeric scalar." = is_numeric_scalar(upper),
    "'lower' must be less than or equal to 'upper'." = lower <= upper,
    "'min_score' must be a finite nonnegative numeric scalar." =
      is_numeric_scalar(min_score) && is.finite(min_score) && min_score >= 0
  )

  stopifnot(
    "'scoring_weights' must be a list." = is.list(scoring_weights),
    "'scoring_weights' must contain each default weight name exactly once." =
      length(scoring_weights) == length(WEIGHTS_DEFAULT) &&
      setequal(names(scoring_weights), names(WEIGHTS_DEFAULT)),
    "'scoring_weights' entries must be finite numeric scalars." =
      all(vapply(scoring_weights, function(weight) {
        is_numeric_scalar(weight) && is.finite(weight)
      }, logical(1)))
  )

  stopifnot(
    "'known_codes' must be a vector of numeric values." = is.numeric(known_codes) & is.null(dim(known_codes)), 
    "'known_codes' must not contain any complex numbers." = !is.complex(known_codes),
    "'known_codes' must contain finite values." = all(is.finite(known_codes))
  )
  
  if (!any(is.finite(x))) stop(
    "'x' must contain finite numerical observations."
  )

  result <- score_candidates(x, lower, upper, known_codes, scoring_weights)

  labels <- c(
    known_code = "Known missing code",
    suspicious_pattern = "Suspicious numeric pattern",
    outside_range = "Outside valid range",
    mad_extreme = "Extreme MAD distance",
    large_gap = "Large adjacent gap",
    repeated_extreme = "Repeated extreme value",
    common_central = "Common central value (penalty)"
  )

  result <- result[result$score >= min_score, ]
  result$reasons <- vapply(seq_len(nrow(result)), function(i) {
    flags <- unlist(result[i, names(labels)], use.names = FALSE)
    paste(labels[flags], collapse = "; ")
  }, character(1))

  # Label the evidence after filtering so scores and candidates are unchanged.
  # These labels describe screening signals and do not confirm missingness.
  code_range_or_pattern <- result$known_code | result$outside_range |
    result$suspicious_pattern
  result$evidence_source <- rep("Statistical evidence only", nrow(result))
  result$evidence_source[code_range_or_pattern] <- "Code, range, or pattern evidence"

  rownames(result) <- NULL
  result
}
