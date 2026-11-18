library(tidyverse)

formal_videos <- read_csv(
  "data/processed/youtube_formal_unique_videos.csv",
  show_col_types = FALSE
)

nrow(formal_videos)

video_screening <- formal_videos |>
  mutate(
    combined_text = str_c(
      coalesce(title, ""),
      coalesce(description, ""),
      sep = " "
    ),
    
    mentions_elsayed = str_detect(
      combined_text,
      regex(
        "abdul\\s+el[- ]?sayed|el[- ]?sayed",
        ignore_case = TRUE
      )
    ),
    
    mentions_rogers = str_detect(
      combined_text,
      regex(
        "\\bmike\\s+rogers\\b",
        ignore_case = TRUE
      )
    ),
    
    mentions_michigan = str_detect(
      combined_text,
      regex("\\bmichigan\\b", ignore_case = TRUE)
    ),
    
    mentions_senate = str_detect(
      combined_text,
      regex(
        "\\bsenate\\b|\\bsenator\\b|\\bsenatorial\\b",
        ignore_case = TRUE
      )
    ),
    
    candidate_group = case_when(
      mentions_elsayed & mentions_rogers ~ "Both",
      mentions_elsayed ~ "El-Sayed",
      mentions_rogers ~ "Rogers",
      TRUE ~ "Neither"
    ),
    
    eligible_auto =
      (mentions_elsayed | mentions_rogers) &
      (mentions_michigan | mentions_senate)
  )

video_screening |>
  count(
    candidate_group,
    eligible_auto
  )
video_screening |>
  count(eligible_auto)

set.seed(727)

video_screening |>
  filter(eligible_auto) |>
  slice_sample(n = 25) |>
  select(
    title,
    channel_title,
    candidate_group,
    video_url
  ) |>
  View()

set.seed(727)

video_screening |>
  filter(!eligible_auto) |>
  slice_sample(n = 25) |>
  select(
    title,
    channel_title,
    candidate_group,
    video_url
  ) |>
  View()

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  video_screening,
  "data/processed/youtube_video_screening.csv"
)



