
pkgload::load_all(".", quiet = TRUE, export_all = TRUE)

source("data-raw/simulate_benchmark.R")
source("data-raw/validate_benchmark.R")
source("data-raw/baseline_methods.R")
source("data-raw/evaluate_benchmark.R")

verify_results <- function(seed, repetitions, reference_file) {

  benchmark <- make_benchmark(seed, repetitions)

  expected_datasets <- 20 * repetitions

  checks <- validate_benchmark(benchmark)

  stopifnot(all(checks == expected_datasets))

  reproduced <- evaluate_benchmark(benchmark, min_score = 4)

  reference <- read.csv(reference_file)

  stopifnot(isTRUE(all.equal(
    reproduced, reference,
    tolerance = 0,
    check.attributes = FALSE
  )))

  cat("Datasets verified:", expected_datasets, "\n")
  cat("Observations verified:", nrow(benchmark), "\n")
  cat("Evaluation results reproduced successfully.\n\n")
}

verify_results(
  seed = 20261211,
  repetitions = 5,
  reference_file = "Reports/development_benchmark.csv"
)

verify_results(
  seed = 20261212,
  repetitions = 30,
  reference_file = "Reports/final_validation_benchmark.csv"
)

capture.output(
  sessionInfo(),
  file = "Reports/session_info.txt"
)

cat("ALL REPRODUCIBILITY CHECKS PASSED.\n")

