library(httr2)
library(purrr)
library(dplyr)
library(tibble)
library(lubridate)
library(readr)
library(tidyr)

youtube_key <- Sys.getenv("YOUTUBE_API_KEY")

if (!nzchar(youtube_key)) {
  stop("YouTube API key is missing.")
}


search_youtube <- function(query,
                           published_after,
                           published_before,
                           max_pages = 1) {
  
  results <- list()
  page_token <- NULL
  
  for (page_number in seq_len(max_pages)) {
    
    request_object <- request(
      "https://www.googleapis.com/youtube/v3/search"
    ) |>
      req_url_query(
        part = "snippet",
        q = query,
        type = "video",
        order = "date",
        maxResults = 50,
        publishedAfter = published_after,
        publishedBefore = published_before,
        regionCode = "US",
        relevanceLanguage = "en",
        key = youtube_key
      )
    
    if (!is.null(page_token)) {
      request_object <- request_object |>
        req_url_query(pageToken = page_token)
    }
    
    response <- request_object |>
      req_perform()
    
    body <- resp_body_json(
      response,
      simplifyVector = FALSE
    )
    
    page_results <- map_dfr(body$items, function(item) {
      tibble(
        video_id = item$id$videoId,
        title = item$snippet$title,
        description = item$snippet$description,
        published_at = ymd_hms(item$snippet$publishedAt),
        channel_id = item$snippet$channelId,
        channel_title = item$snippet$channelTitle,
        search_query = query
      )
    })
    
    results[[page_number]] <- page_results
    page_token <- body$nextPageToken
    
    if (is.null(page_token)) {
      break
    }
  }
  
  bind_rows(results)
  
}

# Search terms used for the pilot collection
pilot_queries <- c(
  '"Abdul El-Sayed" "Michigan Senate"',
  '"Abdul El-Sayed" election',
  '"Abdul El-Sayed" Michigan',
  '"Mike Rogers" "Michigan Senate"',
  '"Mike Rogers" election',
  '"Mike Rogers" Michigan',
  '"Michigan Senate election" 2026',
  '"Michigan Senate race" 2026',
  '"Michigan Senate debate" 2026',
  '"El-Sayed" "Mike Rogers"'
)

# Run each search query
if (FALSE) { 
pilot_search_results <- map_dfr(
    pilot_queries,
    function(current_query) {
      search_youtube(
        query = current_query,
        published_after = "2026-10-03T00:00:00Z",
        published_before = "2026-11-03T00:00:00Z",
        max_pages = 1
      )
    }
  )
  
  # Check the number of search-result rows before removing duplicates
  nrow(pilot_search_results)
  
  pilot_search_results |>
    count(search_query, sort = TRUE)
  
  pilot_videos <- pilot_search_results |>
    group_by(video_id) |>
    summarise(
      title = first(title),
      description = first(description),
      published_at = first(published_at),
      channel_id = first(channel_id),
      channel_title = first(channel_title),
      
      matched_queries = paste(
        unique(search_query),
        collapse = " | "
      ),
      
      query_count = n_distinct(search_query),
      
      .groups = "drop"
    ) |>
    mutate(
      video_url = paste0(
        "https://www.youtube.com/watch?v=",
        video_id
      )
    ) |>
    arrange(desc(published_at))
  
    dir.create(
    "data/raw",
    recursive = TRUE,
    showWarnings = FALSE
     )
  
    write_csv(
    pilot_search_results,
    "data/raw/youtube_search_pilot_all_queries.csv"
      )
  
    write_csv(
    pilot_videos,
    "data/raw/youtube_search_pilot_unique_videos.csv"
      )
}
date_windows <- tribble(
  ~window_id, ~start_local,           ~end_local,
  "w01",      "2026-10-03 00:00:00", "2026-10-10 00:00:00",
  "w02",      "2026-10-10 00:00:00", "2026-10-17 00:00:00",
  "w03",      "2026-10-17 00:00:00", "2026-10-24 00:00:00",
  "w04",      "2026-10-24 00:00:00", "2026-10-29 00:00:00",
  "w05",      "2026-10-29 00:00:00", "2026-10-30 00:00:00",
  "w06",      "2026-10-30 00:00:00", "2026-10-31 00:00:00",
  "w07",      "2026-10-31 00:00:00", "2026-11-01 00:00:00",
  "w08",      "2026-11-01 00:00:00", "2026-11-02 00:00:00",
  "w09",      "2026-11-02 00:00:00", "2026-11-03 00:00:00"
)

to_youtube_time <- function(x) {
  x |>
    ymd_hms(tz = "America/Detroit") |>
    with_tz("UTC") |>
    format("%Y-%m-%dT%H:%M:%SZ")
}

date_windows <- date_windows |>
  mutate(
    published_after = to_youtube_time(start_local),
    published_before = to_youtube_time(end_local)
  )

search_plan <- crossing(
  tibble(search_query = pilot_queries),
  date_windows |>
    select(
      window_id,
      published_after,
      published_before
    )
)

nrow(search_plan)

dir.create(
  "data/raw",
  recursive = TRUE,
  showWarnings = FALSE
)
formal_data_path <- "data/raw/youtube_search_formal_all_queries.csv"

if (!file.exists(formal_data_path)) {
  
  formal_search_results <- pmap_dfr(
    search_plan,
    function(search_query,
             window_id,
             published_after,
             published_before) {
      
      Sys.sleep(1.2)
      
      search_youtube(
        query = search_query,
        published_after = published_after,
        published_before = published_before,
        max_pages = 1
      ) |>
        mutate(
          window_id = window_id,
          window_start = published_after,
          window_end = published_before
        )
    }
  )
  
  write_csv(
    formal_search_results,
    formal_data_path
  )
  
} else {
  
  formal_search_results <- read_csv(
    formal_data_path,
    show_col_types = FALSE
  )
}

formal_videos <- formal_search_results |>
  group_by(video_id) |>
  summarise(
    title = first(title),
    description = first(description),
    published_at = first(published_at),
    channel_id = first(channel_id),
    channel_title = first(channel_title),
    
    matched_queries = paste(
      sort(unique(search_query)),
      collapse = " | "
    ),
    
    query_count = n_distinct(search_query),
    
    matched_windows = paste(
      sort(unique(window_id)),
      collapse = " | "
    ),
    
    search_hit_count = n(),
    
    .groups = "drop"
  ) |>
  mutate(
    video_url = paste0(
      "https://www.youtube.com/watch?v=",
      video_id
    )
  ) |>
  arrange(published_at)    
nrow(formal_videos)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  formal_videos,
  "data/processed/youtube_formal_unique_videos.csv"
)    
    
    
