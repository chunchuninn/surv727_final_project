library(tidyverse)

review_path <- 
  "data/processed/screening_review_completed.csv"

if (!file.exists(review_path)) {
  stop("The completed screening review file does not exist.")
}

screening_review_completed <- read_csv(
  review_path,
  skip = 1,
  show_col_types = FALSE
)

screening_review_validated <- screening_review_completed |>
  mutate(
    manual_relevant = str_to_title(
      str_trim(manual_relevant)
    ),
    
    review_group = str_trim(review_group),
    review_notes = str_trim(review_notes),
    
    auto_relevant =
      review_group == "Automatically included",
    
    manual_yes =
      manual_relevant == "Yes",
    
    screening_agreement =
      auto_relevant == manual_yes
  )

nrow(screening_review_validated)

screening_review_validated |>
  count(manual_relevant)

screening_review_validated |>
  count(
    review_group,
    manual_relevant
  )


screening_review_validated |>
  count(screening_agreement)


screening_review_validated |>
  count(
    review_group,
    manual_relevant,
    review_notes,
    sort = TRUE
  )


write_csv(
  screening_review_validated,
  "data/processed/screening_review_validated.csv"
)

screening_rule_test <- screening_review_validated |>
  mutate(
    combined_text = str_c(
      coalesce(title, ""),
      coalesce(description, ""),
      sep = " "
    ),
    
    mentions_elsayed_v2 = str_detect(
      combined_text,
      regex(
        "abdul\\s+(el|al)[- ]?sayed|\\bel[- ]?sayed\\b",
        ignore_case = TRUE
      )
    ),
    
    mentions_rogers_v2 = str_detect(
      combined_text,
      regex(
        "\\bmike\\s+rogers\\b|#mikerogers\\b",
        ignore_case = TRUE
      )
    ),
    
    mentions_rogers_lastname = str_detect(
      combined_text,
      regex(
        "\\brogers\\b",
        ignore_case = TRUE
      )
    ),
    
    mentions_michigan_v2 = str_detect(
      combined_text,
      regex(
        "\\bmichigan(?:ders?)?\\b",
        ignore_case = TRUE
      )
    ),
    
    mentions_senate_v2 = str_detect(
      combined_text,
      regex(
        "\\bsenate\\b|\\bsenator\\b|\\bsenatorial\\b",
        ignore_case = TRUE
      )
    ),
    
    eligible_auto_v2 =
      mentions_elsayed_v2 |
      mentions_rogers_v2 |
      (
        mentions_michigan_v2 &
          mentions_senate_v2
      ) |
      (
        mentions_michigan_v2 &
          mentions_rogers_lastname
      ),
    
    agreement_v2 =
      eligible_auto_v2 == manual_yes
  )