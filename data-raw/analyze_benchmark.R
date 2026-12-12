
scenario_results <- aggregate(
  cbind(TP, TN, FP, FN) ~ scenario + method,
  data = dev_results,
  FUN = sum
)

scenario_results <- calculate_metrics(scenario_results)

zero_results <- aggregate(
  cbind(TP, TN, FP, FN) ~ scenario + method,
  data = subset(dev_results, missing_rate == 0),
  FUN = sum
)

zero_results <- calculate_metrics(zero_results)

write.csv(scenario_results,
          "Reports/scenario_performance.csv",
          row.names = FALSE)

write.csv(zero_results,
          "Reports/zero_missingness_performance.csv",
          row.names = FALSE)

