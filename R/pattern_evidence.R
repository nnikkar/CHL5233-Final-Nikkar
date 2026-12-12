
pattern_evidence <- function(x) {
  result <- rep(FALSE, length(x))

  whole <- is.finite(x) & x == trunc(x)

  values <- sprintf("%.0f", abs(x[whole]))

  result[whole] <- grepl("^([0-9])\\1{2,}$", values)

  result
}

