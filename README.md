# sentinelcheck

**Mohammad Sadegh Nikkar** · CHL5233H final project · MSc Biostatistics, University of Toronto

I developed and tested `sentinelcheck` to help review numeric health data
before analysis. A survey may store `777` for a refusal or `999` for
"don't know." If those codes are treated as measurements, they can distort
the results. The package flags possible codes and shows why each was flagged.

## Install

```r
install.packages('remotes')  # If needed
remotes::install_github('nnikkar/CHL5233-Final-Nikkar')
library(sentinelcheck)
```

Installation from the private repository requires authorized GitHub access.

## Try it

`detect_missing()` screens one numeric vector and returns the flagged values,
their frequencies, scores, and reasons. `plot_missing()` shows those scores
and evidence sources in a chart.

```r
age <- c(18:80, 777, 999, 999, NA_real_)
candidates <- detect_missing(age)
candidates[c('value', 'frequency', 'score', 'evidence_source')]
plot_missing(candidates)

# Add information from the codebook when it is available.
detect_missing(age, lower = 18, upper = 80, known_codes = c(777, 999))
```

## Read the results

| Evidence | Default points |
| --- | ---: |
| Matches a supplied code | +4 |
| Has a repeated-digit pattern | +2 |
| Falls outside supplied bounds | +4 |
| Is more than five scaled MADs from the median | +2 |
| Is separated by a large gap from nearby values | +2 |
| Is isolated and occurs at least twice | +2 |
| Is frequent and close to the median | -2 |

The default reporting threshold is 4. Scores of 7 or more are High, 4 to
below 7 are Moderate, and 1 to below 4 are Low. Use `min_score` to change
the reporting threshold or `scoring_weights` to supply named weights.
The IQR flag is available for reference and adds no points.

**Code, range, or pattern evidence** identifies candidates with any of
those signals. **Statistical evidence only** identifies the remaining
candidates. Both stay visible and use the same scoring rules.

## NHANES example

I used BPD035 from the CDC NHANES 2017–March 2020 Blood Pressure & Cholesterol
questionnaire. It records age when first told of hypertension. The codebook
lists `777` as Refused and `999` as Don't know. The 6,598 explicit NAs matched
the questionnaire skips and were excluded from the comparison.

| Mode | Sentinel observations detected | Valid responses flagged | F1 |
| --- | ---: | ---: | ---: |
| Automatic | 105 of 105 | 0 of 3,492 | 100% |
| With CDC codes supplied | 105 of 105 | 0 of 3,492 | 100% |

Supplying the CDC codes added four points to each candidate. The flagged
values were the same in both runs.

![Automatic NHANES screening showing the scores for 777 and 999](Reports/nhanes_bpd035_automatic.png)

[Candidate table](Reports/nhanes_bpd035_candidate_table.csv) · [Performance table](Reports/nhanes_bpd035_performance.csv)

## Simulation and limitations

I ran 100 replicates per scenario with seeds `523305` and `523606`. In the
independent simulations, starting with priority candidates cut false
flags from 333 to 1 in clean right-skewed data. In a separate right-skewed
scenario, the full list found 98 of 100 planted sentinel observations.
All 98 were classified as Statistical evidence only. This is why I kept
both categories visible.

[Comparison figure](Reports/evidence_review_comparison.png) · [Validation table](Reports/evidence_review_validation.csv)

The scores are screening clues, not probabilities. Skewed data and valid
extremes can produce flags, and a code that overlaps a valid measurement
can be missed. The NHANES result is for one variable. Check the codebook
or source data before changing any value.

## Reproduce

From the repository root, run the scripts below with `devtools` and the
package dependencies installed. The NHANES script also requires `haven`.

```sh
Rscript data-raw/demo_nhanes_bpd035.R
Rscript data-raw/validate_evidence_review.R
```

## Credits and references

I completed this final project. I credit Alex Chen for earlier contributions
to the package. I used ChatGPT (Codex) to help review and revise code, plan
tests and simulations, and edit the documentation. I ran the checks and
reviewed the results in Positron.

- [CDC/NCHS NHANES P_BPQ codebook](https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/P_BPQ.htm#BPD035)
- [R documentation for median absolute deviation](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/mad.html)
- Tukey, J. W. (1977). *Exploratory Data Analysis*. Addison-Wesley.
