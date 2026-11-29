library(httr2)

final_review <- readxl::read_excel(
  "data/processed/final_video_review_sample.xlsx"
)

final_videos <- final_review |>
  dplyr::filter(tolower(trimws(final_include)) == "yes")

final_videos <- final_videos |>
  dplyr::mutate(
    video_id = trimws(video_id),
    video_id = dplyr::if_else(
      is.na(video_id) | video_id %in% c("", "NA"),
      stringr::str_match(video_url, "[?&]v=([A-Za-z0-9_-]{11})(?:&|#|$)")[, 2],
      video_id
    )
  )

if (anyNA(final_videos$video_id)) {
  stop("One or more videos are still missing a video ID.")
}

youtube_key <- Sys.getenv("YOUTUBE_API_KEY")
if (!nzchar(youtube_key)) {
  stop("The YOUTUBE_API_KEY environment variable is not set.。")
}

get_video_comments <- function(video_id) {
  pages <- list()
  page_token <- NULL
  
  repeat {
    req <- request("https://www.googleapis.com/youtube/v3/commentThreads") |>
      req_url_query(
        part = "snippet",
        videoId = video_id,
        order = "time",
        maxResults = 100,
        textFormat = "plainText",
        key = youtube_key
      )
    
    if (!is.null(page_token)) {
      req <- req_url_query(req, pageToken = page_token)
    }
    
    response <- req |>
      req_retry(
        max_tries = 3,
        is_transient = function(resp) {
          status <- resp_status(resp)
          status == 429 || status >= 500
        }
      ) |>
      req_error(is_error = function(resp) FALSE) |>
      req_perform()
    
    page <- resp_body_json(response)
    
    if (resp_status(response) >= 400) {
      reason <- page$error$errors[[1]]$reason
      if (identical(reason, "commentsDisabled")) {
        message("Comments disabled for video: ", video_id)
        return(NULL)
      }
      stop("YouTube API error for ", video_id, ": ", page$error$message)
    }
    
    comments <- purrr::map(page$items, ~ .x$snippet$topLevelComment)
    
    pages[[length(pages) + 1L]] <- tibble::tibble(
      video_id = rep(video_id, length(comments)),
      comment_id = purrr::map_chr(comments, ~ .x$id),
      published_at = purrr::map_chr(comments, ~ .x$snippet$publishedAt),
      comment_text = purrr::map_chr(comments, ~ .x$snippet$textDisplay)
    )
    
    page_token <- page$nextPageToken
    if (is.null(page_token)) break
  }
  
  dplyr::bind_rows(pages)
}

youtube_comments <- dplyr::bind_rows(
  lapply(unique(final_videos$video_id), get_video_comments)
) |>
  dplyr::distinct(comment_id, .keep_all = TRUE)

print(nrow(youtube_comments))
print(dplyr::n_distinct(youtube_comments$video_id))