
validate_benchmark <- function(benchmark) {

  datasets <- split(benchmark, benchmark$dataset_id)

  checks <- t(vapply(datasets, function(d) {

    c(
      correct_size = nrow(d) == 1000,

      correct_hidden_count =
        sum(d$status == "Hidden") ==
        round(nrow(d) * unique(d$missing_rate)),

      correct_na_count =
        sum(d$status == "Explicit_NA") == 20,

      correct_na_labels =
        all(is.na(d$observed) ==
            (d$status == "Explicit_NA")),

      valid_values_preserved =
        all(d$observed[d$status == "Valid"] ==
            d$true_value[d$status == "Valid"]),

      complete_ground_truth =
        all(is.finite(d$true_value))
    )

  }, logical(6)))

  colSums(checks)
}

