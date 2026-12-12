
baseline_predictions <- function(
    x,
    lower = -Inf,
    upper = Inf,
    known_codes = c(-1, -9, -99, -999, 999, 9999)) {

  valid <- is.finite(x)
  z <- x[valid]

  known <- z %in% known_codes
  outside <- z < lower | z > upper

  mad_flag <- rep(FALSE, length(z))
  iqr_flag <- rep(FALSE, length(z))

  if (length(z) > 0) {

    center <- median(z)
    spread <- mad(z)

    if (spread > 0) {
      mad_flag <- abs(z - center) / spread > 5
    }

    q <- quantile(z, c(0.25, 0.75))
    width <- q[2] - q[1]

    if (width > 0) {
      iqr_flag <- z < q[1] - 1.5 * width |
                  z > q[2] + 1.5 * width
    }
  }

  predictions <- data.frame(
    Known_Codes = known,
    Valid_Range = outside,
    MAD = mad_flag,
    IQR = iqr_flag,
    Statistical_Union = mad_flag | iqr_flag,
    Metadata_Union = known | outside
  )

  output <- predictions[rep(NA_integer_, length(x)), ,
                        drop = FALSE]

  output[valid, ] <- predictions
  rownames(output) <- NULL

  output
}

