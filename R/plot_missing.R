#' Visualize Potential Hidden Missing Values
#'
#' Plots candidate values against their heuristic evidence scores. Bar colors
#' identify evidence sources. Annotations show scores, concern levels, and
#' frequencies when available.
#'
#' @param result A data frame returned by [detect_missing()].
#' @return A ggplot object. An empty result displays a message.
#' @details Candidate values appear on a categorical axis. The dashed line
#'   marks 7, the cutoff for High concern. Flags guide review and require
#'   verification against the codebook or source data.
#' @examples
#' x <- c(101:130, 317, 999, 999)
#' plot_missing(detect_missing(x))
#' @importFrom rlang .data
#' @export
plot_missing <- function(result) {
  title <- "Potential missing-value codes"

  if (nrow(result) == 0L) {
    return(
      ggplot2::ggplot() +
        ggplot2::labs(
          title = title,
          subtitle = "No candidates met the reporting threshold."
        ) +
        ggplot2::theme_void(base_size = 12)
    )
  }

  colors <- c(
    "Code, range, or pattern evidence" = "#0072B2",
    "Statistical evidence only" = "#D55E00",
    "Evidence source unavailable" = "#666666"
  )

  # Recover the evidence label when plotting an earlier detector result.
  evidence_flags <- c("known_code", "outside_range", "suspicious_pattern")
  if (!"evidence_source" %in% names(result)) {
    result$evidence_source <- "Evidence source unavailable"
    if (all(evidence_flags %in% names(result))) {
      has_code_range_pattern <- with(
        result, known_code | outside_range | suspicious_pattern
      )
      result$evidence_source <- ifelse(
        has_code_range_pattern,
        "Code, range, or pattern evidence",
        "Statistical evidence only"
      )
    }
  }

  # Label candidates on a categorical axis so extreme values cannot stretch it.
  candidate_id <- seq_len(nrow(result))
  result$candidate <- factor(candidate_id, levels = order(result$score))
  value_labels <- stats::setNames(as.character(result$value), candidate_id)

  result$annotation <- paste(result$score, result$classification, sep = " | ")
  if ("frequency" %in% names(result)) {
    result$annotation <- paste0(result$annotation, " | n=", result$frequency)
  }

  ggplot2::ggplot(result, ggplot2::aes(
    x = .data$score, y = .data$candidate, fill = .data$evidence_source
  )) +
    ggplot2::geom_col(width = 0.6, orientation = "y") +
    ggplot2::geom_vline(xintercept = 7, linetype = "dashed", color = "#555555") +
    ggplot2::geom_text(
      ggplot2::aes(label = .data$annotation),
      hjust = -0.1, size = 3.4
    ) +
    ggplot2::scale_y_discrete(labels = value_labels) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0.02, 0.50))
    ) +
    ggplot2::scale_fill_manual(values = colors) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2)) +
    ggplot2::labs(
      title = title,
      subtitle = "Review flagged values against the codebook or source data",
      x = "Heuristic evidence score",
      y = "Candidate value",
      fill = "Evidence source",
      caption = "Dashed line marks the High concern cutoff (score 7)."
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      legend.position = "bottom",
      panel.grid.major.y = ggplot2::element_blank()
    )
}
