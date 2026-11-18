library(tidyverse)

screening_path <- 
  "data/processed/youtube_video_screening.csv"

if (!file.exists(screening_path)) {
  stop("data/processed/youtube_video_screening.csv does not exist.")
}

video_screening <- read_csv(
  screening_path,
  show_col_types = FALSE
)

channel_inventory <- video_screening |>
  filter(eligible_auto) |>
  group_by(
    channel_id,
    channel_title
  ) |>
  summarise(
    eligible_video_count = n_distinct(video_id),
    
    elsayed_video_count = sum(
      mentions_elsayed,
      na.rm = TRUE
    ),
    
    rogers_video_count = sum(
      mentions_rogers,
      na.rm = TRUE
    ),
    
    both_video_count = sum(
      mentions_elsayed & mentions_rogers,
      na.rm = TRUE
    ),
    
    first_video_date = min(
      published_at,
      na.rm = TRUE
    ),
    
    last_video_date = max(
      published_at,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  arrange(desc(eligible_video_count))

nrow(channel_inventory)

