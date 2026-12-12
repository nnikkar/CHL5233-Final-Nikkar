
bounded_sample <- function(draw, n, lower, upper, digits = 0) {
  x <- numeric()

  while (length(x) < n) {
    z <- round(draw(n), digits)
    x <- c(x, z[z >= lower & z <= upper])
  }

  x[seq_len(n)]
}

simulate_dataset <- function(scenario, n = 1000, rate = 0.05) {

  if (scenario == "Age") {
    x <- bounded_sample(function(n) rnorm(n, 50, 18),
                        n, 18, 95)
    codes <- c(-1, 777, 999)
    anchors <- c(18, 90, 95)
  }

  if (scenario == "SBP") {
    x <- bounded_sample(function(n) rnorm(n, 125, 22),
                        n, 65, 240)
    codes <- c(-9, 247, 999)
    anchors <- c(65, 225, 235, 240)
  }

  if (scenario == "Triglycerides") {
    x <- bounded_sample(function(n) rlnorm(n, log(130), 0.65),
                        n, 30, 1000, digits = 1)
    codes <- c(-99, 1003, 9999)
    anchors <- c(111, 450, 777, 999)
  }

  if (scenario == "BP_Change") {
    x <- bounded_sample(function(n) rnorm(n, -5, 15),
                        n, -80, 80)
    codes <- c(-999, -83, 999)
    anchors <- c(-1, -9, -70, 65)
  }

  if (scenario == "Overlap") {
    x <- bounded_sample(function(n) rnorm(n, -5, 15),
                        n, -80, 80)
    codes <- c(12, 777, 999)
    anchors <- c(-1, -9, 12, 12)
  }

  x[seq_along(anchors)] <- anchors

  observed <- x
  status <- rep("Valid", n)

  k <- round(n * rate)
  na_count <- round(n * 0.02)

  eligible <- setdiff(seq_len(n), seq_along(anchors))
  positions <- sample(eligible, k + na_count)

  hidden_idx <- positions[seq_len(k)]
  na_idx <- positions[k + seq_len(na_count)]

  if (k > 0) {
    assigned_codes <- rep(codes, length.out = k)
    observed[hidden_idx] <- assigned_codes[sample.int(k)]
    status[hidden_idx] <- "Hidden"
  }

  observed[na_idx] <- NA_real_
  status[na_idx] <- "Explicit_NA"

  data <- data.frame(
    true_value = x,
    observed = observed,
    status = status
  )

  data[sample.int(n), ]
}

make_benchmark <- function(seed, repetitions) {

  set.seed(seed)

  design <- expand.grid(
    scenario = c("Age", "SBP", "Triglycerides",
                 "BP_Change", "Overlap"),
    missing_rate = c(0, 0.01, 0.05, 0.15),
    replicate = seq_len(repetitions),
    stringsAsFactors = FALSE
  )

  datasets <- lapply(seq_len(nrow(design)), function(i) {

    d <- simulate_dataset(
      scenario = design$scenario[i],
      rate = design$missing_rate[i]
    )

    cbind(
      dataset_id = i,
      design[rep(i, nrow(d)), ],
      d
    )
  })

  benchmark <- do.call(rbind, datasets)
  rownames(benchmark) <- NULL

  benchmark
}

