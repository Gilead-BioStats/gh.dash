#' Summarize PR activity by user
#'
#' `summarize_pr_activity_by_user()` retrieves pull requests and reviews for a
#' set of repositories and summarizes activity counts by GitHub user.
#'
#' @param repos Character vector of repositories in the form `owner/repo`.
#' @param token Optional GitHub personal access token. Defaults to the token
#'   discovered automatically by the gh package when `NULL`. For different
#'   credentials by owner, pass a list with `default` and `owners` (a named
#'   character vector of tokens keyed by owner).
#' @param days Number of days to look back from today (inclusive).
#' @param use_cache Logical indicating whether to use local disk cache for
#'   pull request review payloads. Defaults to `TRUE`.
#' @param cache_dir Optional cache directory path. When `NULL`, a platform-
#'   appropriate default cache location is used.
#' @param review_method Review retrieval method. The default `"rest"` preserves
#'   existing behavior. Experimental `"graphql"` batches requests per repository
#'   and fails on incomplete responses; it bypasses the disk review cache.
#'
#' @return A data frame with columns `user`, `prs_opened`, `prs_opened_active`,
#'   `prs_reviewed`, `prs_pending_review`, `total_activity`,
#'   `pending_review_repos`, and `opened_active_repos`.
#'   `prs_opened_active` counts PRs the user created within the lookback
#'   window that are still open (not closed or merged).
#'   `opened_active_repos` is a list-column where each element is a character
#'   vector of unique `owner/repo` names contributing to that user's active
#'   opened count.
#'   `prs_pending_review` counts open PRs where the user is currently a
#'   requested reviewer. `pending_review_repos` is a list-column where each
#'   element is a character vector of unique `owner/repo` names contributing
#'   to that user's pending review count. `total_activity` equals
#'   `prs_opened + prs_reviewed` and does not include `prs_pending_review`.
#' @examples
#' \dontrun{
#' summarize_pr_activity_by_user(c("tidyverse/ggplot2"), days = 365)
#' }
#' @export
summarize_pr_activity_by_user <- function(
  repos,
  token = NULL,
  days = 365,
  use_cache = TRUE,
  cache_dir = NULL,
  review_method = c("rest", "graphql")
) {
  validate_repo_vector(repos)
  days <- validate_lookback_days(days)
  use_cache <- isTRUE(use_cache)
  cache_dir <- resolve_pr_activity_cache_dir(cache_dir)
  review_method <- match.arg(review_method)

  since_date <- Sys.Date() - days

  append_unique_repo <- function(repos_list, key, owner_repo) {
    existing <- repos_list[[key]]
    if (is.null(existing)) {
      repos_list[[key]] <- owner_repo
    } else if (!owner_repo %in% existing) {
      repos_list[[key]] <- c(existing, owner_repo)
    }
    repos_list
  }

  opened_counts <- integer(0)
  opened_active_counts <- integer(0)
  opened_active_repos_list <- list()
  reviewed_counts <- integer(0)
  pending_counts <- integer(0)
  pending_repos_list <- list()
  pulls_cache <- new.env(parent = emptyenv())
  reviews_cache <- new.env(parent = emptyenv())

  for (owner_repo in repos) {
    repo_parts <- split_repo_slug(owner_repo)
    owner <- repo_parts$owner
    repo <- repo_parts$repo
    owner_token <- repo_token(token, owner)

    pulls_cache_key <- paste(owner, repo, as.character(since_date), sep = "|")
    if (exists(pulls_cache_key, envir = pulls_cache, inherits = FALSE)) {
      pulls <- get(pulls_cache_key, envir = pulls_cache, inherits = FALSE)
    } else {
      pulls <- fetch_pull_requests_since(owner, repo, owner_token, since_date)
      assign(pulls_cache_key, pulls, envir = pulls_cache)
    }

    if (!length(pulls)) {
      next
    }

    batch_key <- paste0(pulls_cache_key, "|graphql")
    if (review_method == "graphql" &&
        !exists(batch_key, envir = reviews_cache, inherits = FALSE)) {
      assign(batch_key, fetch_pull_request_reviews_batch(pulls, owner_token), envir = reviews_cache)
    }
    for (pr_idx in seq_along(pulls)) {
      pr <- pulls[[pr_idx]]
      author <- first_non_empty(
        as.character(pr$user$login),
        ""
      )
      created_at <- parse_github_timestamp(pr$created_at)

      if (nzchar(author) && !is.na(created_at) && created_at >= since_date) {
        opened_counts <- increment_named_count(opened_counts, author)
      }

      pr_state <- tolower(as.character(pr$state %||% ""))

      if (nzchar(author) && !is.na(created_at) && created_at >= since_date &&
        pr_state == "open") {
        opened_active_counts <- increment_named_count(opened_active_counts, author)
        opened_active_repos_list <- append_unique_repo(opened_active_repos_list, author, owner_repo)
      }

      if (pr_state == "open" && length(pr$requested_reviewers) > 0L) {
        for (reviewer_obj in pr$requested_reviewers) {
          reviewer_login <- as.character(reviewer_obj$login %||% "")
          if (nzchar(reviewer_login)) {
            pending_counts <- increment_named_count(pending_counts, reviewer_login)
            pending_repos_list <- append_unique_repo(pending_repos_list, reviewer_login, owner_repo)
          }
        }
      }

      number <- suppressWarnings(as.integer(pr$number))
      if (is.na(number)) {
        next
      }

      updated_at <- first_non_empty(as.character(pr$updated_at), "")

      review_cache_key <- paste(owner, repo, number, updated_at, use_cache, sep = "|")
      if (review_method == "graphql") {
        reviews <- get(batch_key, envir = reviews_cache, inherits = FALSE)[[pr_idx]]
      } else if (exists(review_cache_key, envir = reviews_cache, inherits = FALSE)) {
        reviews <- get(review_cache_key, envir = reviews_cache, inherits = FALSE)
      } else {
        reviews <- fetch_pull_request_reviews_cached(
          owner = owner,
          repo = repo,
          pull_number = number,
          updated_at = updated_at,
          token = owner_token,
          use_cache = use_cache,
          cache_dir = cache_dir
        )
        assign(review_cache_key, reviews, envir = reviews_cache)
      }

      if (!length(reviews)) {
        next
      }

      reviewers <- unique(vapply(reviews, function(review) {
        submitted_at <- parse_github_timestamp(review$submitted_at)
        login <- as.character(review$user$login %||% "")
        state <- toupper(as.character(review$state %||% ""))

        if (
          nzchar(login) &&
            !is.na(submitted_at) &&
            submitted_at >= since_date &&
            state != "PENDING"
        ) {
          return(login)
        }

        ""
      }, character(1), USE.NAMES = FALSE))

      reviewers <- reviewers[nzchar(reviewers)]
      if (length(reviewers)) {
        for (reviewer in reviewers) {
          reviewed_counts <- increment_named_count(reviewed_counts, reviewer)
        }
      }
    }
  }

  users <- sort(unique(c(names(opened_counts), names(reviewed_counts), names(pending_counts))))
  if (!length(users)) {
    empty <- data.frame(
      user = character(0),
      prs_opened = integer(0),
      prs_opened_active = integer(0),
      prs_reviewed = integer(0),
      prs_pending_review = integer(0),
      total_activity = integer(0),
      stringsAsFactors = FALSE
    )
    empty$pending_review_repos <- I(list())
    empty$opened_active_repos <- I(list())
    return(empty)
  }

  opened <- as.integer(vapply(users, function(user) {
    value <- unname(opened_counts[user])
    if (!length(value) || is.na(value)) 0L else as.integer(value)
  }, integer(1)))
  reviewed <- as.integer(vapply(users, function(user) {
    value <- unname(reviewed_counts[user])
    if (!length(value) || is.na(value)) 0L else as.integer(value)
  }, integer(1)))
  pending <- as.integer(vapply(users, function(user) {
    value <- unname(pending_counts[user])
    if (!length(value) || is.na(value)) 0L else as.integer(value)
  }, integer(1)))
  opened_active <- as.integer(vapply(users, function(user) {
    value <- unname(opened_active_counts[user])
    if (!length(value) || is.na(value)) 0L else as.integer(value)
  }, integer(1)))
  opened_active_repos_out <- lapply(users, function(user) {
    r <- opened_active_repos_list[[user]]
    if (is.null(r)) character(0) else r
  })
  pending_repos_out <- lapply(users, function(user) {
    r <- pending_repos_list[[user]]
    if (is.null(r)) character(0) else r
  })
  total <- opened + reviewed

  out <- data.frame(
    user = users,
    prs_opened = opened,
    prs_opened_active = opened_active,
    prs_reviewed = reviewed,
    prs_pending_review = pending,
    total_activity = total,
    stringsAsFactors = FALSE
  )
  out$pending_review_repos <- pending_repos_out
  out$opened_active_repos <- opened_active_repos_out

  out[order(-out$total_activity, -out$prs_opened, -out$prs_reviewed, out$user), , drop = FALSE]
}

#' Increment named integer counter
#'
#' Internal helper to increment a named integer vector for a given key.
#'
#' @param counts Named integer vector
#' @param key Character scalar key to increment
#' @return Updated named integer vector
#' @keywords internal
increment_named_count <- function(counts, key) {
  current <- unname(counts[key])
  if (!length(current) || is.na(current)) {
    current <- 0L
  }
  counts[key] <- as.integer(current) + 1L
  counts
}

#' Resolve cache directory for PR activity
#'
#' Internal helper to determine where PR activity cache files are stored.
#'
#' @param cache_dir Optional user-provided cache directory
#' @return Character scalar cache directory path
#' @keywords internal
resolve_pr_activity_cache_dir <- function(cache_dir = NULL) {
  if (!is.null(cache_dir) && nzchar(cache_dir)) {
    return(path.expand(cache_dir))
  }

  if (identical(Sys.info()[["sysname"]], "Darwin")) {
    base <- path.expand("~/Library/Caches")
  } else if (identical(.Platform$OS.type, "windows")) {
    base <- Sys.getenv("LOCALAPPDATA", unset = path.expand("~"))
  } else {
    base <- Sys.getenv("XDG_CACHE_HOME", unset = path.expand("~/.cache"))
  }

  file.path(base, "gh.dash", "pr-review-cache")
}

#' Fetch pull request reviews with local cache
#'
#' Internal helper that reads/writes review payloads on disk keyed by repo,
#' pull number, and PR `updated_at` timestamp to avoid repeat API calls.
#'
#' @param owner Repository owner
#' @param repo Repository name
#' @param pull_number Pull request number
#' @param updated_at Pull request updated timestamp
#' @param token GitHub personal access token
#' @param use_cache Logical indicating whether cache should be used
#' @param cache_dir Directory for cache files
#' @return List of review objects
#' @keywords internal
fetch_pull_request_reviews_cached <- function(
  owner,
  repo,
  pull_number,
  updated_at,
  token,
  use_cache,
  cache_dir
) {
  if (!isTRUE(use_cache) || !nzchar(updated_at)) {
    return(fetch_pull_request_reviews(owner, repo, pull_number, token))
  }

  cache_path <- build_pr_review_cache_path(
    owner = owner,
    repo = repo,
    pull_number = pull_number,
    updated_at = updated_at,
    cache_dir = cache_dir
  )

  cached <- read_pr_review_cache(cache_path)
  if (!is.null(cached)) {
    return(cached)
  }

  reviews <- fetch_pull_request_reviews(owner, repo, pull_number, token)
  write_pr_review_cache(cache_path, reviews)
  reviews
}

#' Build cache path for pull request reviews
#'
#' @param owner Repository owner
#' @param repo Repository name
#' @param pull_number Pull request number
#' @param updated_at Pull request updated timestamp
#' @param cache_dir Directory for cache files
#' @return Character scalar cache file path
#' @keywords internal
build_pr_review_cache_path <- function(owner, repo, pull_number, updated_at, cache_dir) {
  safe_updated <- sanitize_cache_component(updated_at)
  file.path(
    cache_dir,
    sanitize_cache_component(owner),
    sanitize_cache_component(repo),
    sprintf("pr-%s-%s.rds", as.integer(pull_number), safe_updated)
  )
}

#' Sanitize cache path component
#'
#' @param x Character value to sanitize for file paths
#' @return Character scalar with safe path characters
#' @keywords internal
sanitize_cache_component <- function(x) {
  value <- first_non_empty(as.character(x), "unknown")
  gsub("[^A-Za-z0-9._-]", "_", value)
}

#' Read pull request review cache
#'
#' @param path Cache file path
#' @return Cached review list or NULL
#' @keywords internal
read_pr_review_cache <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }

  tryCatch(readRDS(path), error = function(...) NULL)
}

#' Write pull request review cache
#'
#' @param path Cache file path
#' @param reviews Review list payload
#' @return Invisibly TRUE
#' @keywords internal
write_pr_review_cache <- function(path, reviews) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tryCatch(saveRDS(reviews, path), error = function(...) NULL)
  invisible(TRUE)
}
