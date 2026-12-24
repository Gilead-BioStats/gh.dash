build_pr_activity_search_url <- function(
  user,
  since_date,
  type = c("review-requested", "author"),
  repos = character(0),
  max_length = 2000L
) {
  type <- match.arg(type)
  user <- as.character(user)[[1]]
  since_date <- as.character(since_date)[[1]]
  repos <- unique(trimws(as.character(repos)))
  repos <- repos[!is.na(repos) & nzchar(repos)]

  date_filter <- if (identical(type, "author")) "created:>=" else "updated:>="
  base_url <- paste0(
    "https://github.com/pulls?q=is:open+is:pr+",
    type,
    ":",
    utils::URLencode(user, reserved = FALSE),
    "+",
    date_filter,
    since_date
  )

  if (!length(repos)) {
    return(base_url)
  }

  repo_filter <- if (length(repos) == 1L) {
    paste0("+repo:", repos)
  } else {
    paste0(
      "+(",
      paste0("repo:", repos, collapse = "+OR+"),
      ")"
    )
  }
  full_url <- paste0(base_url, repo_filter)

  if (nchar(full_url, type = "bytes") <= max_length) full_url else base_url
}
