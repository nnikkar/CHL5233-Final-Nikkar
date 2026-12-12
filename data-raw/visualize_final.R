
comparison <- final_overall

comparison$Family <- ifelse(
  grepl("^Sentinelcheck", comparison$method),
  "Sentinelcheck", "Baseline"
)

comparison$Method <- gsub("_", " ", comparison$method)

p_comparison <- ggplot(
  comparison,
  aes(x = reorder(Method, F1),
      y = F1, fill = Family)
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.2f%%", F1 * 100)),
    hjust = -0.15, size = 4
  ) +
  coord_flip() +
  scale_fill_manual(values = c(
    "Sentinelcheck" = "steelblue",
    "Baseline" = "grey65"
  )) +
  scale_y_continuous(
    limits = c(0, 1.10),
    breaks = seq(0, 1, 0.25),
    labels = scales::label_percent()
  ) +
  labs(
    title = "Comparative Detection Performance",
    subtitle = "600 independent datasets | 588,000 evaluable observations per method",
    x = NULL,
    y = "F1-score",
    fill = "Method Family"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.major.y = element_blank()
  )

print(p_comparison)

ggsave(
  "Reports/final_method_comparison.png",
  plot = p_comparison,
  width = 12, height = 7, dpi = 300
)

