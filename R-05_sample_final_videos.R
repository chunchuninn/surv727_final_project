library(tidyverse)

set.seed(727)

final_review_sample <- read_csv(
  "data/processed/youtube_video_screening.csv",
  show_col_types = FALSE
) |>
  filter(
    eligible_auto_v2,
    channel_title %in% c("FOX 2 Detroit", "WOOD TV8", "UpNorthLive")
  ) |>
  arrange(channel_title, video_id) |>
  group_by(channel_title) |>
  slice_sample(n = 10) |>
  ungroup() |>
  select(channel_title, video_id, published_at, title, description, video_url) |>
  mutate(
    video_type = NA_character_,
    final_include = NA_character_
  )

print(count(final_review_sample, channel_title))

review_path <- "data/processed/final_video_review_sample.csv"

if (!file.exists(review_path)) {
  write_csv(final_review_sample, review_path)
}

print(normalizePath(review_path, mustWork = TRUE))