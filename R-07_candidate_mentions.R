library(tidyverse)

# 1. Read the comments saved in Step 6
comments_path <- "data/processed/youtube_study_comments.rds"

if (!file.exists(comments_path)) {
  stop("Cannot find youtube_study_comments.rds. Open the 727_finalproject project and check data/processed.")
}

study_comments <- readRDS(comments_path)

# 2. Define the full-name and short-form matching rules
elsayed_full <- "\\babdul[\\s\\p{Pd}]*(?:el|al)[\\s\\p{Pd}]*sayed\\b"
rogers_full <- "\\bmike[\\s\\p{Pd}]*rogers\\b"

elsayed_short <- "\\b(?:abdul|sayed)\\b|\\bel[\\s\\p{Pd}]*sayed\\b"
rogers_short <- "\\b(?:mike|rogers)\\b"

other_rogers <- paste0(
  "\\b(?:mike pence|mike lee|kenny rogers|hal rogers|",
  "alabama(?:'s)? mike rogers|mike rogers of alabama)\\b"
)

has_match <- function(text, pattern) {
  str_detect(text, regex(pattern, ignore_case = TRUE))
}

# 3. Record one TRUE/FALSE value per candidate per comment
coded_comments <- study_comments |>
  mutate(
    comment_text = coalesce(comment_text, ""),
    rogers_text = str_remove_all(
      comment_text,
      regex(other_rogers, ignore_case = TRUE)
    ),
    full_elsayed = has_match(comment_text, elsayed_full),
    full_rogers = has_match(rogers_text, rogers_full),
    broad_elsayed = full_elsayed | has_match(comment_text, elsayed_short),
    broad_rogers = full_rogers | has_match(rogers_text, rogers_short)
  )

# 4. Calculate mention counts and shares under both rules
mention_plot_data <- bind_rows(
  coded_comments |>
    summarise(
      `El-Sayed` = sum(full_elsayed),
      Rogers = sum(full_rogers)
    ) |>
    mutate(rule = "Full names only"),
  coded_comments |>
    summarise(
      `El-Sayed` = sum(broad_elsayed),
      Rogers = sum(broad_rogers)
    ) |>
    mutate(rule = "Full names and short forms")
) |>
  pivot_longer(
    cols = c(`El-Sayed`, Rogers),
    names_to = "candidate",
    values_to = "n"
  ) |>
  group_by(rule) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  mutate(
    rule = factor(
      rule,
      levels = c("Full names and short forms", "Full names only")
    )
  )

print(mention_plot_data)

# 5. Plot and export the comparison
bar_position <- position_dodge(width = 0.75)

mention_plot <- ggplot(
  mention_plot_data,
  aes(x = rule, y = share, fill = candidate)
) +
  geom_col(position = bar_position, width = 0.65) +
  geom_text(
    aes(label = scales::percent(share, accuracy = 0.1)),
    position = bar_position,
    hjust = -0.15,
    size = 3.7
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.25),
    labels = scales::label_percent()
  ) +
  scale_fill_manual(
    values = c("El-Sayed" = "#0072B2", "Rogers" = "#D55E00")
  ) +
  labs(
    title = "Candidate mention shares by name-matching rule",
    x = NULL,
    y = "Share of combined candidate mention counts",
    fill = NULL,
    caption = paste(
      "Source:", format(nrow(coded_comments), big.mark = ","),
      "YouTube comments.",
      "\nA comment mentioning both candidates contributes one count to each."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank()
  )

print(mention_plot)

ggsave(
  "step7_mention_shares.pdf",
  plot = mention_plot,
  width = 8,
  height = 4
)