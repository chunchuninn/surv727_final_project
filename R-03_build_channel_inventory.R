library(tidyverse)

video_screening <- read_csv(
  "data/processed/youtube_video_screening.csv",
  show_col_types = FALSE
)

channel_inventory <- video_screening |>
  filter(eligible_auto_v2) |>
  group_by(channel_id, channel_title) |>
  summarise(
    eligible_video_count = n_distinct(video_id),
    elsayed_video_count = sum(mentions_elsayed_v2),
    rogers_video_count = sum(mentions_rogers_v2),
    both_video_count = sum(mentions_elsayed_v2 & mentions_rogers_v2),
    context_only_video_count = sum(
      !mentions_elsayed_v2 & !mentions_rogers_v2
    ),
    first_video_date = min(published_at, na.rm = TRUE),
    last_video_date = max(published_at, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(eligible_video_count), channel_title)

write_csv(
  channel_inventory,
  "data/processed/youtube_channel_inventory.csv"
)

print(nrow(channel_inventory))
print(
  channel_inventory |>
    select(channel_title, eligible_video_count, elsayed_video_count,
           rogers_video_count, context_only_video_count) |>
    slice_head(n = 20),
  n = 20,
  width = Inf
)

