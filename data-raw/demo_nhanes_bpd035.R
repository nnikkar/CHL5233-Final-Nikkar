
# Reproduce from the repository root: Rscript data-raw/demo_nhanes_bpd035.R
# Requires haven, devtools, ggplot2, and the package dependencies.
stopifnot(read.dcf("DESCRIPTION", fields = "Package")[1, 1] == "sentinelcheck")
stopifnot(dir.exists("Reports"))
library(ggplot2)
devtools::load_all(".", export_all = FALSE)

cdc_base <- "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2017/DataFiles/"
codebook <- paste0(cdc_base, "P_BPQ.htm#BPD035")
xpt <- tempfile(fileext = ".xpt")
bpq <- tryCatch({
  status <- download.file(paste0(cdc_base, "P_BPQ.XPT"), xpt, mode = "wb")
  stopifnot(status == 0L)
  haven::read_xpt(xpt)
}, finally = unlink(xpt))

x <- as.numeric(bpq$BPD035)
valid <- x %in% 12:80
recorded <- is.finite(x)

# Run automatic detection before supplying any codebook information.
automatic <- sentinelcheck::detect_missing(x)
code_labels <- c("777" = "Refused", "999" = "Don't know")
codes <- as.numeric(names(code_labels))

counts <- c(
  Total = length(x), Valid = sum(valid), Refused = sum(x %in% 777),
  Dont_know = sum(x %in% 999), Explicit_NA = sum(is.na(x))
)
stopifnot(
  all(counts == c(10195, 3492, 1, 104, 6598)),
  all(valid | x %in% codes | is.na(x)),
  all(is.na(x) == !(bpq$BPQ020 %in% 1))
)
cat("CDC codebook:", codebook, "\n")
print(counts)
cat("Codebook counts and questionnaire routing verified.\n")


# Evaluate documented codes among recorded numeric responses only.
assisted <- sentinelcheck::detect_missing(x, known_codes = codes)
detections <- list(Automatic = automatic, "Metadata-assisted" = assisted)

candidate_table <- do.call(rbind, lapply(names(detections), function(mode) {
  result <- detections[[mode]]
  meaning <- unname(code_labels[as.character(result$value)])
  meaning[is.na(meaning)] <- "Valid age response"
  data.frame(
    Mode = rep(mode, nrow(result)),
    result[c("value", "frequency", "score", "classification", "evidence_source")],
    CDC_meaning = meaning
  )
}))

pct <- function(n, d) if (d == 0) NA_real_ else round(100 * n / d, 2)
truth <- x[recorded] %in% codes

performance_table <- do.call(rbind, lapply(names(detections), function(mode) {
  flagged <- x[recorded] %in% detections[[mode]]$value
  tp <- sum(flagged & truth)
  fp <- sum(flagged & !truth)
  fn <- sum(!flagged & truth)
  tn <- sum(!flagged & !truth)
  data.frame(
    Mode = mode, N = length(truth), TP = tp, FP = fp, FN = fn, TN = tn,
    Sensitivity_pct = pct(tp, tp + fn), Specificity_pct = pct(tn, tn + fp),
    Precision_pct = pct(tp, tp + fp), F1_pct = pct(2 * tp, 2 * tp + fp + fn),
    FPR_pct = pct(fp, fp + tn)
  )
}))

print(candidate_table, row.names = FALSE)
print(performance_table, row.names = FALSE)
write.csv(candidate_table, "Reports/nhanes_bpd035_candidate_table.csv",
          row.names = FALSE)
write.csv(performance_table, "Reports/nhanes_bpd035_performance.csv",
          row.names = FALSE)


# Generate three figures from the verified NHANES data.
source_text <- "Source: CDC/NCHS NHANES, 2017–March 2020, P_BPQ (BPD035)."
export_theme <- theme(plot.caption = element_text(hjust = 0, size = 9), plot.margin = margin(14,
    26, 18, 18))
age_plot <- ggplot(data.frame(age = x[valid]), aes(x = age)) + geom_histogram(binwidth = 5,
    boundary = 10, fill = "#0072B2", color = "white", linewidth = 0.3) + scale_x_continuous(breaks = seq(10,
    80, by = 10)) + labs(title = "Age when first told of hypertension", subtitle = "NHANES BPD035 | 3,492 valid responses",
    x = "Recorded age (years)", y = "Unweighted respondent count", caption = paste(source_text,
        "Age codes 12 and 80 are grouped endpoints.", sep = "\n")) + theme_minimal(base_size = 12) +
    export_theme
automatic_plot <- sentinelcheck::plot_missing(automatic) + labs(title = "Automatic screening recovered both CDC codes",
    subtitle = "999 = Don't know | 777 = Refused", caption = paste(source_text, "Dashed line marks the High concern cutoff.",
        sep = "\n")) + export_theme
score_data <- candidate_table
score_data$Candidate <- paste(score_data$value, score_data$CDC_meaning, sep = " | ")
comparison_plot <- ggplot(score_data, aes(x = score, y = Candidate)) + geom_line(aes(group = Candidate),
    color = "#8A929A", linewidth = 1) + geom_point(aes(color = Mode, shape = Mode),
    size = 3.8) + geom_text(aes(label = score), nudge_y = 0.17, size = 3.7) + scale_color_manual(values = c(Automatic = "#0072B2",
    `Metadata-assisted` = "#D55E00")) + scale_shape_manual(values = c(Automatic = 16,
    `Metadata-assisted` = 17)) + scale_x_continuous(breaks = seq(0, 12, 2), limits = c(0,
    13)) + scale_y_discrete(expand = expansion(add = 0.55)) + labs(title = "Supplying CDC codes increased evidence scores",
    subtitle = "Both modes flagged the same two values and 105 observations", x = "Heuristic evidence score",
    y = NULL, color = "Detection mode", shape = "Detection mode", caption = source_text) +
    theme_minimal(base_size = 12) + theme(legend.position = "bottom", panel.grid.major.y = element_blank()) +
    export_theme
plots <- list(nhanes_bpd035_valid_ages = age_plot, nhanes_bpd035_automatic = automatic_plot,
    nhanes_bpd035_score_comparison = comparison_plot)
for (name in names(plots)) {
    path <- file.path("Reports", paste0(name, ".png"))
    ggsave(path, plot = plots[[name]], width = 10, height = 5.5, dpi = 300, bg = "white")
    cat("Saved:", path, "\n")
}
