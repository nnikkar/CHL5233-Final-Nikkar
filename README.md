
# sentinelcheck

CHL5233H Final Project - University of Toronto

## Overview

We developed this R package to identify potential hidden missing
values in numerical datasets. For example, values such as -1,
777 or 999 may represent missing observations rather than actual
measurements.

The package flags suspicious values and provides the reasons
for each detection without changing the original data.

## Methods

Our approach combines several types of evidence:

| Evidence | Score |
|---|---:|
| Known sentinel code | +4 |
| Suspicious numeric pattern | +2 |
| Outside valid range | +4 |
| MAD distance > 5 | +2 |
| Large adjacent gap | +2 |
| Repeated extreme value | +2 |
| Common central value | -2 |

The default reporting threshold is 4, selected using our
development simulation results.

## Installation

Clone the repository and run the following from the project directory:

```r
devtools::install(".")
library(sentinelcheck)
```

## Example

```r
set.seed(123)

age <- sample(18:80, 100, replace = TRUE)

age[1:4] <- 999
age[5:7] <- -1
age[8:9] <- 777
age[10] <- NA_real_

result <- detect_missing(
  age,
  lower = 18,
  upper = 80,
  known_codes = c(-1, 999)
)

result
plot_missing(result)
```

![Detection results](Reports/sentinel_scores.png)

Detection without known codes or predefined ranges:

```r
detect_missing(age)
```

## Evaluation

We simulated five types of health data: age, systolic blood
pressure, triglycerides, blood pressure change, and data with
overlapping legitimate and sentinel values.

We considered four hidden missingness rates: 0%, 1%, 5% and 15%.

- Development: 100 datasets (100,000 observations)
- Validation: 600 datasets (600,000 observations)

### Validation results

| Metric | Sentinelcheck (Automatic) | IQR | MAD |
|---|---:|---:|---:|
| Accuracy | 98.82% | 97.91% | 97.94% |
| Sensitivity | 82.60% | 82.60% | 66.89% |
| Specificity | 99.73% | 98.77% | 99.69% |
| Precision | 94.63% | 79.21% | 92.51% |
| F1-score | 88.21% | 80.87% | 77.64% |

![Method comparison](Reports/final_method_comparison.png)

![Scenario comparison](Reports/final_scenario_heatmap.png)

When valid ranges were provided using the simulation boundaries,
the range-based method achieved the highest F1-score.

## Computational Performance

We improved the runtime by generating explanations only for
flagged values. For 100,000 continuous observations, runtime
decreased from 3,970 ms to 55 ms on our test computer.

![Runtime comparison](Reports/runtime_optimization.png)

## Testing and Reproducibility

- 19 test assertions passed.
- R CMD check: 0 errors, 0 warnings, 0 notes.
- Both simulation benchmarks were reproduced in a fresh R session.

```r
devtools::test()
```

```bash
Rscript --vanilla data-raw/verify_reproducibility.R
```

## Limitations

The package identifies potential missing codes, not confirmed
missing values. Skewed distributions, legitimate outliers and
overlapping values can affect detection performance.

Our evaluation is based on simulated data rather than actual
clinical datasets.

## Contributors

Mohammad Sadegh Nikkar and Alex Chen

