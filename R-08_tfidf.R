library(tidyverse)
library(tidytext)

# 1. Read the comments saved in Step 6
study_comments <- readRDS("data/processed/youtube_study_comments.rds")

# 2. Recreate the final name-matching rule from Step 7
elsayed_pattern <- paste0(
  "\\b(?:(?:abdul[\\s\\p{Pd}]*)?el|abdul[\\s\\p{Pd}]+al)",
  "[\\s\\p{Pd}]*sayed\\b|\\b(?:abdul|sayed)\\b"
)

rogers_pattern <- "\\bmike[\\s\\p{Pd}]*rogers\\b|\\b(?:mike|rogers)\\b"

other_rogers <- paste0(
  "\\b(?:mike pence|mike lee|kenny rogers|hal rogers|",
  "alabama(?:'s)? mike rogers|mike rogers of alabama)\\b"
)

tfidf_comments <- study_comments |>
  mutate(
    comment_text = coalesce(comment_text, ""),
    rogers_text = str_remove_all(
      comment_text, regex(other_rogers, ignore_case = TRUE)
    ),
    mentions_elsayed = str_detect(
      comment_text, regex(elsayed_pattern, ignore_case = TRUE)
    ),
    mentions_rogers = str_detect(
      rogers_text, regex(rogers_pattern, ignore_case = TRUE)
    ),
    group = case_when(
      mentions_elsayed & mentions_rogers ~ "Both",
      mentions_elsayed ~ "El-Sayed only",
      mentions_rogers ~ "Rogers only",
      TRUE ~ "Neither"
    ),
    group = factor(
      group,
      levels = c("El-Sayed only", "Rogers only", "Both", "Neither")
    )
  ) |>
  select(comment_id, group, comment_text)

group_sizes <- tfidf_comments |>
  count(group, name = "group_n")

print(group_sizes)

# 3. Calculate TF-IDF with one document per comment
name_tokens <- c(
  "abdul", "el", "al", "sayed", "elsayed", "alsayed",
  "abdulelsayed", "abdulalsayed", "mike", "rogers", "mikerogers"
)

top_terms <- tfidf_comments |>
  unnest_tokens(word, comment_text) |>
  anti_join(tidytext::stop_words, by = "word") |>
  filter(
    !word %in% c(name_tokens, "michigan", "vote", "dr", "senate"),
    str_detect(word, "^\\p{L}+$")
  ) |>
  count(group, comment_id, word) |>
  bind_tf_idf(word, comment_id, n) |>
  group_by(group, word) |>
  summarise(
    comments_with_word = n(),
    total_tfidf = sum(tf_idf),
    .groups = "drop"
  ) |>
  left_join(group_sizes, by = "group") |>
  mutate(mean_tfidf = total_tfidf / group_n) |>
  filter(comments_with_word >= 5) |>
  group_by(group) |>
  slice_max(mean_tfidf, n = 10, with_ties = FALSE) |>
  ungroup() |>
  arrange(group, desc(mean_tfidf)) |>
  select(group, word, comments_with_word, mean_tfidf)

print(top_terms, n = 40)

# 4. Plot and export the top terms
tfidf_plot <- ggplot(
  top_terms,
  aes(
    x = mean_tfidf,
    y = reorder_within(word, mean_tfidf, group)
  )
) +
  geom_col(fill = "#39749D", width = 0.7) +
  facet_wrap(~ group, scales = "free_y", ncol = 2) +
  scale_y_reordered() +
  labs(
    title = "Top terms in YouTube comments by candidate mention group",
    x = "Mean TF-IDF",
    y = NULL,
    caption = paste(
      "Up to 10 terms per group. Terms appeared in at least five comments",
      "within the group. Neither indicates no candidate name match."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank())

print(tfidf_plot)

ggsave(
  "step8_tfidf_terms_all_groups.pdf",
  plot = tfidf_plot,
  width = 9,
  height = 8
)