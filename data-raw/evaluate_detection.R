source("data-raw/simulate_health.R")
detected <- detect_missing(age, lower = 18, upper = 80)

actual <- seq_along(age) %in% 1:9
predicted <- age %in% detected$value

valid <- !is.na(age)
actual <- actual[valid]
predicted <- predicted[valid]

TP <- sum(actual & predicted)
TN <- sum(!actual & !predicted)
FP <- sum(!actual & predicted)
FN <- sum(actual & !predicted)

metrics <- data.frame(
  Accuracy = (TP + TN) / (TP + TN + FP + FN),
  Sensitivity = TP / (TP + FN),
  Specificity = TN / (TN + FP),
  Precision = TP / (TP + FP),
  F1 = 2 * TP / (2 * TP + FP + FN)
)

print(c(TP = TP, TN = TN, FP = FP, FN = FN))
print(metrics)
