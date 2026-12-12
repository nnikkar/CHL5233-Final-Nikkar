
evaluate_benchmark <- function(benchmark, min_score = 4) {

  bounds <- list(
    Age = c(18, 95),
    SBP = c(65, 240),
    Triglycerides = c(30, 1000),
    BP_Change = c(-80, 80),
    Overlap = c(-80, 80)
  )

  codes <- c(-1, -9, -99, -999, 999, 9999)

  datasets <- split(benchmark, benchmark$dataset_id)

  results <- lapply(datasets, function(d) {

    d <- d[is.finite(d$observed), ]

    x <- d$observed
    actual <- d$status == "Hidden"

    limits <- bounds[[d$scenario[1]]]

    predictions <- baseline_predictions(
      x, limits[1], limits[2], codes
    )

    predict_sentinel <- function(lower, upper, known) {

      scores <- score_candidates(
        x, lower, upper, known
      )

      x %in% scores$value[scores$score >= min_score]
    }

    predictions$Sentinelcheck_Automatic <-
      predict_sentinel(-Inf, Inf, numeric(0))

    predictions$Sentinelcheck_Code <-
      predict_sentinel(-Inf, Inf, codes)

    predictions$Sentinelcheck_Range <-
      predict_sentinel(limits[1], limits[2], numeric(0))

    predictions$Sentinelcheck_Full <-
      predict_sentinel(limits[1], limits[2], codes)

    do.call(rbind, lapply(names(predictions), function(method) {

      predicted <- predictions[[method]]

      data.frame(
        dataset_id = d$dataset_id[1],
        scenario = d$scenario[1],
        missing_rate = d$missing_rate[1],
        replicate = d$replicate[1],
        method = method,
        TP = sum(actual & predicted),
        TN = sum(!actual & !predicted),
        FP = sum(!actual & predicted),
        FN = sum(actual & !predicted)
      )
    }))
  })

  output <- do.call(rbind, results)
  rownames(output) <- NULL

  output
}

calculate_metrics <- function(d) {

  safe_divide <- function(a, b) {
    ifelse(b == 0, NA_real_, a / b)
  }

  d$Accuracy <- with(d,
    safe_divide(TP + TN, TP + TN + FP + FN))

  d$Sensitivity <- with(d,
    safe_divide(TP, TP + FN))

  d$Specificity <- with(d,
    safe_divide(TN, TN + FP))

  d$Precision <- with(d,
    safe_divide(TP, TP + FP))

  d$F1 <- with(d,
    safe_divide(2 * TP, 2 * TP + FP + FN))

  d$FPR <- with(d,
    safe_divide(FP, FP + TN))

  d
}

