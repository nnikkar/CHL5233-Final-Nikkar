# Validate both review views on 100 replicates per scenario and seed.
# Run from the repository root: Rscript data-raw/validate_evidence_review.R
stopifnot(read.dcf("DESCRIPTION", fields = "Package")[1, 1] == "sentinelcheck")
devtools::load_all(".", export_all = FALSE)
scenarios <- c("Normal, clean", "Right-skewed, clean", "Right-skewed, valid repeated extremes",
    "Normal, common codes", "Right-skewed, common codes", "Normal, rare unfamiliar code",
    "Right-skewed, rare unfamiliar code", "Normal, overlapping code")
skewed <- c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE)
codes <- list(numeric(0), numeric(0), numeric(0), c(-1, -1, 777, 777, 999, 999),
    c(-1, -1, 777, 777, 999, 999), 317, 681, 120)
outcomes <- function(flagged, hidden) {
    c(TP = sum(flagged & hidden), FP = sum(flagged & !hidden), FN = sum(!flagged &
        hidden), TN = sum(!flagged & !hidden))
}
run_seed <- function(seed) {
    set.seed(seed)
    rows <- lapply(seq_along(scenarios), function(i) {
        totals <- matrix(0L, nrow = 2L, ncol = 4L, dimnames = list(c("Full review",
            "Priority review"), c("TP", "FP", "FN", "TN")))
        for (replicate_id in seq_len(100L)) {
            x <- if (skewed[i]) {
                round(rlnorm(300, meanlog = log(115), sdlog = 0.6), 1)
            }
            else {
                round(rnorm(300, mean = 120, sd = 13))
            }
            if (i == 3L)
                x <- c(x, rep(470, 5), rep(590, 3))
            hidden <- rep(FALSE, length(x))
            if (length(codes[[i]]) > 0L) {
                planted <- sample.int(length(x), length(codes[[i]]))
                x[planted] <- codes[[i]]
                hidden[planted] <- TRUE
            }
            result <- sentinelcheck::detect_missing(x)
            full <- x %in% result$value
            priority <- x %in% result$value[result$evidence_source == "Code, range, or pattern evidence"]
            statistical <- x %in% result$value[result$evidence_source == "Statistical evidence only"]
            stopifnot(identical(full, priority | statistical))
            totals[1L, ] <- totals[1L, ] + outcomes(full, hidden)
            totals[2L, ] <- totals[2L, ] + outcomes(priority, hidden)
        }
        data.frame(seed = seed, scenario = scenarios[i], review = rownames(totals),
            as.data.frame(totals), row.names = NULL)
    })
    do.call(rbind, rows)
}
percent <- function(n, d) round(100 * n/replace(d, d == 0, NA_real_), 2)
validation <- do.call(rbind, lapply(c(523305L, 523606L), run_seed))
validation <- within(validation, {
    sensitivity_pct <- percent(TP, TP + FN)
    specificity_pct <- percent(TN, TN + FP)
    precision_pct <- percent(TP, TP + FP)
    F1_pct <- percent(2 * TP, 2 * TP + FP + FN)
    false_positive_pct <- percent(FP, FP + TN)
})
validation <- validation[c("seed", "scenario", "review", "TP", "FP", "FN", "TN",
    "sensitivity_pct", "specificity_pct", "precision_pct", "F1_pct", "false_positive_pct")]
write.csv(validation, "Reports/evidence_review_validation.csv", row.names = FALSE)
print(validation, row.names = FALSE)

# Plot the independent validation results.
library(ggplot2)
results <- read.csv("Reports/evidence_review_validation.csv")
results <- subset(results, seed == 523606)
stopifnot(nrow(results) == 16L)
plot_data <- rbind(transform(results, Metric = "Sensitivity (%)", Rate = sensitivity_pct),
    transform(results, Metric = "False-positive rate (%)", Rate = false_positive_pct))
scenario_order <- rev(unique(results$scenario))
plot_data <- subset(plot_data, !is.na(Rate))
plot_data$Scenario <- factor(plot_data$scenario, levels = scenario_order)
plot_data$Metric <- factor(plot_data$Metric, levels = c("Sensitivity (%)", "False-positive rate (%)"))
review_plot <- ggplot(plot_data, aes(x = Rate, y = Scenario, color = review, shape = review)) +
    geom_point(size = 3, position = position_dodge(width = 0.45, orientation = "y")) +
    facet_grid(cols = vars(Metric), scales = "free_x") + scale_y_discrete(drop = FALSE) +
    scale_x_continuous(expand = expansion(mult = c(0.04, 0.08))) + scale_color_manual(values = c(`Full review` = "#0072B2",
    `Priority review` = "#D55E00")) + scale_shape_manual(values = c(`Full review` = 16,
    `Priority review` = 17)) + labs(title = "Priority review reduces false flags but can miss unfamiliar codes",
    subtitle = "Independent simulation: seed 523606, 100 replicates per scenario",
    x = NULL, y = NULL, color = NULL, shape = NULL, caption = paste("Sensitivity is undefined when no sentinel codes were planted.",
        "The two panels use different horizontal scales.", sep = "\n")) + theme_minimal(base_size = 12) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0), plot.margin = margin(12, 18, 12,
            12))
ggsave("Reports/evidence_review_comparison.png", review_plot, width = 11, height = 5.8,
    dpi = 300, bg = "white")
