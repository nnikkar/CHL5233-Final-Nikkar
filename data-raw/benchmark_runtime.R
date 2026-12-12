
set.seed(20261213)

time_function <- function(fun, x) {
  k <- 1L

  repeat {
    elapsed <- system.time({
      for (i in seq_len(k)) invisible(fun(x))
    })[["elapsed"]]

    if (elapsed >= 0.2 || k >= 1024) break

    k <- k * 2L
  }

  1000 * elapsed / k
}

methods <- list(
  Scoring_Engine = function(x) {
    z <- score_candidates(x, known_codes = numeric(0))
    z[z$score >= 4, ]
  },

  Complete_Detection = function(x) {
    detect_missing(x, known_codes = numeric(0))
  }
)

sizes <- c(1000, 10000, 100000)

runtime_results <- do.call(rbind, lapply(sizes, function(n) {

  do.call(rbind, lapply(c("Rounded", "Continuous"), function(profile) {

    do.call(rbind, lapply(1:3, function(rep_id) {

      x <- rnorm(n, 125, 20)

      if (profile == "Rounded") x <- round(x)

      idx <- sample.int(n, round(n * 0.05))

      x[idx] <- rep(c(-99, 777, 999),
                    length.out = length(idx))

      do.call(rbind, lapply(names(methods), function(method) {

        data.frame(
          N = n,
          Unique_Values = length(unique(x)),
          Profile = profile,
          Replicate = rep_id,
          Method = method,
          Runtime_ms = time_function(methods[[method]], x)
        )
      }))
    }))
  }))
}))

runtime_summary <- aggregate(
  Runtime_ms ~ N + Profile + Method,
  data = runtime_results,
  FUN = median
)

print(runtime_summary, row.names = FALSE)

write.csv(runtime_results,
          "Reports/runtime_benchmark.csv",
          row.names = FALSE)

write.csv(runtime_summary,
          "Reports/runtime_summary.csv",
          row.names = FALSE)

