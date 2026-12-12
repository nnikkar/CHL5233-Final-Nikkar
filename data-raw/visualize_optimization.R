
library(ggplot2)

comparison <- read.csv("Reports/runtime_optimization.csv")

d <- subset(comparison, Method == "Complete_Detection")

runtime_long <- rbind(
  data.frame(
    N = d$N,
    Profile = d$Profile,
    Version = "Before Optimization",
    Runtime = d$Runtime_ms_Before
  ),
  data.frame(
    N = d$N,
    Profile = d$Profile,
    Version = "After Optimization",
    Runtime = d$Runtime_ms_After
  )
)

p_optimization <- ggplot(
  runtime_long,
  aes(N, Runtime, color = Version, group = Version)
) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.5) +
  facet_wrap(~ Profile) +
  scale_x_log10(
    breaks = c(1000, 10000, 100000),
    labels = c("1K", "10K", "100K")
  ) +
  scale_y_log10(labels = scales::label_comma()) +
  scale_color_manual(values = c(
    "Before Optimization" = "firebrick",
    "After Optimization" = "steelblue"
  )) +
  labs(
    title = "Runtime Optimization of Sentinelcheck",
    subtitle = "Identical detection outputs across 100 development datasets",
    x = "Number of Observations (Log Scale)",
    y = "Runtime in Milliseconds (Log Scale)",
    color = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(p_optimization)

ggsave(
  "Reports/runtime_optimization.png",
  plot = p_optimization,
  width = 12, height = 6, dpi = 300
)

