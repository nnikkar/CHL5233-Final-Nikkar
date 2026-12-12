candidate_summary <- function(x, known_codes = c(-1, -9, -99, -999, 999, 9999)) {
  stopifnot(is.numeric(x))
  x <- x[!is.na(x)]
  values <- sort(unique(x))
  data.frame(
    value = values,
    frequency = tabulate(match(x, values), nbins = length(values)),
    known_code = values %in% known_codes
  )
}
