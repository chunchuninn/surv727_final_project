library(tidyverse)

# Read the deduplicated formal video dataset
formal_videos <- read_csv(
  "data/processed/youtube_formal_unique_videos.csv",
  show_col_types = FALSE
)

nrow(formal_videos)


# Create candidate-mention and screening variables
video_screening <- formal_videos |>
  mutate(
    combined_text = str_c(
      coalesce(title, ""),
      coalesce(description, ""),
      sep = " "
    ),
    
    # Mention of Abdul El-Sayed
    mentions_elsayed = str_detect(
      combined_text,
      regex(
        "abdul\\s+el[- ]?sayed|el[- ]?sayed",
        ignore_case = TRUE
      )
    ),
    
    # Mention of Mike Rogers
    mentions_rogers = str_detect(
      combined_text,
      regex(
        "\\bmike\\s+rogers\\b",
        ignore_case = TRUE
      )
    ),
    
    # Additional election-context terms
    mentions_michigan = str_detect(
      combined_text,
      regex(
        "\\bmichigan\\b",
        ignore_case = TRUE
      )
    ),
    
    mentions_senate = str_detect(
      combined_text,
      regex(
        "\\bsenate\\b|\\bsenator\\b|\\bsenatorial\\b",
        ignore_case = TRUE
      )
    ),
    
    # Classify which candidate is mentioned
    candidate_group = case_when(
      mentions_elsayed & mentions_rogers ~ "Both",
      mentions_elsayed ~ "El-Sayed",
      mentions_rogers ~ "Rogers",
      TRUE ~ "Neither"
    ),
    
    # Original, stricter screening rule
    eligible_strict =
      (mentions_elsayed | mentions_rogers) &
      (mentions_michigan | mentions_senate),
    
    # New, broader screening rule:
    # retain any video mentioning either candidate
    eligible_auto = mentions_elsayed | mentions_rogers,
    
    mentions_elsayed_v2 = str_detect(
      combined_text,
      regex(
        "abdul\\s+(el|al)[- ]?sayed|\\bel[- ]?sayed\\b",
        ignore_case = TRUE
      )
    ),
    
    mentions_rogers_v2 = str_detect(
      combined_text,
      regex("\\bmike\\s+rogers\\b|#mikerogers\\b", ignore_case = TRUE)
    ),
    
    mentions_rogers_lastname = str_detect(
      combined_text,
      regex("\\brogers\\b", ignore_case = TRUE)
    ),
    
    mentions_michigan_v2 = str_detect(
      combined_text,
      regex("\\bmichigan(?:ders?)?\\b", ignore_case = TRUE)
    ),
    
    eligible_auto_v2 =
      mentions_elsayed_v2 |
      mentions_rogers_v2 |
      (mentions_michigan_v2 & mentions_senate) |
      (mentions_michigan_v2 & mentions_rogers_lastname)
    
    
  )


# Examine the screening results
video_screening |>
  count(
    candidate_group,
    eligible_strict,
    eligible_auto
  )

video_screening |>
  count(
    eligible_auto
  )


# Save the complete screening dataset
dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  video_screening,
  "data/processed/youtube_video_screening.csv"
)


#Randomly select 25 automatically included videos
set.seed(727)

auto_included_sample <- video_screening |>
  filter(eligible_auto) |>
  slice_sample(n = 25) |>
  mutate(
    review_group = "Automatically included"
  )


#Randomly select 25 automatically excluded videos
set.seed(727)

auto_excluded_sample <- video_screening |>
  filter(!eligible_auto) |>
  slice_sample(n = 25) |>
  mutate(
    review_group = "Automatically excluded"
  )


#Combine the two groups into a manual-review table
screening_review_sample <- bind_rows(
  auto_included_sample,
  auto_excluded_sample
) |>
  mutate(
    review_id = row_number(),
    manual_relevant = NA_character_,
    review_notes = NA_character_
  ) |>
  select(
    review_id,
    review_group,
    title,
    description,
    channel_title,
    candidate_group,
    eligible_strict,
    eligible_auto,
    video_url,
    manual_relevant,
    review_notes
  )


#Check and save the review sample
nrow(screening_review_sample)

write_csv(
  screening_review_sample,
  "data/processed/screening_review_sample.csv"
)

View(screening_review_sample)

