
final_scenario <- aggregate(
  cbind(TP, TN, FP, FN) ~ scenario + method,
  data = final_results,
  FUN = sum
)

final_scenario <- calculate_metrics(final_scenario)

selected_methods <- c(
  "Sentinelcheck_Automatic", "IQR", "MAD"
)

scenario_comparison <- subset(
  final_scenario,
  method %in% selected_methods
)

scenario_comparison$Method <- factor(
  scenario_comparison$method,
  levels = selected_methods,
  labels = c("Sentinelcheck", "IQR", "MAD")
)

print(scenario_comparison[, c(
  "scenario", "Method", "Sensitivity",
  "Precision", "F1", "FPR"
)], digits = 4, row.names = FALSE)

write.csv(final_scenario,
          "Reports/final_scenario_performance.csv",
          row.names = FALSE)

p_scenario <- ggplot(
  scenario_comparison,
  aes(Method, scenario, fill = F1)
) +
  geom_tile(color = "white", linewidth = 1.5) +
  geom_text(aes(label = sprintf("%.1f%%", F1 * 100)),
            size = 5, fontface = "bold") +
  scale_fill_gradient(
    low = "#FEE2E2",
    high = "#60A5FA",
    limits = c(0, 1),
    labels = scales::label_percent()
  ) +
  labs(
    title = "Detection Performance Across Healthcare Scenarios",
    subtitle = "Automatic detection without prior metadata",
    x = NULL,
    y = NULL,
    fill = "F1-score"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(p_scenario)

ggsave("Reports/final_scenario_heatmap.png",
       plot = p_scenario,
       width = 11, height = 6, dpi = 300)

