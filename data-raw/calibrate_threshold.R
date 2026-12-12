
calibrate_threshold <- function(
    benchmark,
    thresholds = c(2, 4, 6, 8)) {

  datasets <- split(benchmark, benchmark$dataset_id)

  results <- lapply(datasets, function(d) {

    d <- d[is.finite(d$observed), ]

    x <- d$observed
    actual <- d$status == "Hidden"

    scores <- score_candidates(
      x,
      known_codes = numeric(0)
    )

    observation_scores <- scores$score[
      match(x, scores$value)
    ]

    stopifnot(!anyNA(observation_scores))

    do.call(rbind, lapply(thresholds, function(t) {

      predicted <- observation_scores >= t

      data.frame(
        dataset_id = d$dataset_id[1],
        scenario = d$scenario[1],
        missing_rate = d$missing_rate[1],
        threshold = t,
        TP = sum(actual & predicted),
        TN = sum(!actual & !predicted),
        FP = sum(!actual & predicted),
        FN = sum(actual & !predicted)
      )
    }))
  })

  do.call(rbind, results)
}

