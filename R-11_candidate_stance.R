library(readxl)
library(dplyr)
library(ggplot2)

stance_counts <- read_excel("data/processed/stance_review_sample.xlsx") |>
  mutate(
    candidate = factor(candidate, levels = c("El-Sayed", "Rogers")),
    stance = factor(
      stance,
      levels = c("Support", "Oppose", "No clear stance", "Unclear")
    )
  ) |>
  count(candidate, stance) |>
  arrange(candidate, stance) |>
  group_by(candidate) |>
  mutate(
    share = n / sum(n),
    label_x = 1 - cumsum(share) + share / 2
  ) |>
  ungroup()

print(stance_counts, n = Inf)

stance_plot <- ggplot(
  stance_counts,
  aes(x = share, y = candidate, fill = stance, group = stance)
) +
  geom_col(width = 0.56) +
  geom_text(
    aes(
      x = label_x,
      label = scales::percent(share, accuracy = 1),
      color = stance == "No clear stance"
    ),
    size = 3.5,
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("FALSE" = "white", "TRUE" = "#111827")) +
  scale_fill_manual(values = c(
    "Support" = "#0A5CA1",
    "Oppose" = "#AC4800",
    "No clear stance" = "#A9AFB7",
    "Unclear" = "#454D57"
  )) +
  scale_x_continuous(
    breaks = seq(0, 1, by = 0.25),
    labels = scales::label_percent(),
    expand = expansion(mult = c(0, 0.025))
  ) +
  labs(
    title = "Stance toward candidates in sampled YouTube comments",
    x = "Share of sampled comments",
    y = NULL,
    fill = NULL,
    caption = "Note. n = 50 candidate-only comments per candidate."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(hjust = 0)
  )

print(stance_plot)

ggsave(
  "candidate_stance_revised.png",
  plot = stance_plot,
  width = 7.4,
  height = 3.4,
  dpi = 300,
  bg = "white"
)