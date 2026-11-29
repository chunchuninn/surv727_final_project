library(tidyverse)

trends <- read_csv(
  trends_path,
  skip = 2,
  col_types = cols(.default = col_character())
) |>
  rename(
    date = Day,
    `El-Sayed` = `Abdul El-Sayed: (Michigan)`,
    Rogers = `Mike Rogers: (Michigan)`
  ) |>
  mutate(date = as.Date(date)) |>
  pivot_longer(
    cols = c(`El-Sayed`, Rogers),
    names_to = "candidate",
    values_to = "index_raw"
  ) |>
  mutate(
    search_interest = as.numeric(if_else(index_raw == "<1", "0.5", index_raw))
  )

trends |>
  summarise(
    first_day = min(date),
    last_day = max(date),
    days = n_distinct(date),
    below_one = sum(index_raw == "<1", na.rm = TRUE)
  ) |>
  print()

trends_plot <- ggplot(
  trends,
  aes(x = date, y = search_interest, color = candidate)
) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("El-Sayed" = "#0072B2", "Rogers" = "#D55E00")) +
  labs(
    title = "Google search interest in Michigan",
    x = NULL,
    y = "Relative search interest (0–100)",
    color = NULL,
    caption = "Source: Google Trends, Web Search, October 3–November 2, 2026."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

print(trends_plot)


trends_summary <- trends |>
  group_by(candidate) |>
  summarise(total_index = sum(search_interest), .groups = "drop") |>
  mutate(index_share_pct = round(100 * total_index / sum(total_index), 1))

print(trends_summary)