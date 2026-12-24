checked_request <- function(request, metrics) {
  function(endpoint, ...) {
    metrics$calls <- metrics$calls + 1L
    result <- tryCatch(request(endpoint, ...), error = function(err) {
      if (grepl("rate.?limit|secondary rate", conditionMessage(err),
                ignore.case = TRUE)) {
        metrics$rate_limits <- if (is.null(metrics$rate_limits)) 1L else
          metrics$rate_limits + 1L
      }
      is_404 <- inherits(err, "http_error_404") ||
        (inherits(err, c("gh_error", "github_error")) && gh.dash:::has_status_code(err, 404))
      if (is_404 && identical(endpoint, "GET /repos/{owner}/{repo}/compare/{base}...{head}")) {
        metrics$not_found <- metrics$not_found + 1L
        stop(err)
      }
      metrics$errors <- metrics$errors + 1L
      stop("Benchmark API request failed; incomplete report discarded.", call. = FALSE)
    })
    if (identical(endpoint, "POST /graphql") && length(result$errors)) {
      metrics$errors <- metrics$errors + 1L
      error_text <- paste(unlist(result$errors, use.names = FALSE), collapse = " ")
      if (grepl("rate.?limit|secondary rate", error_text, ignore.case = TRUE)) {
        metrics$rate_limits <- if (is.null(metrics$rate_limits)) 1L else
          metrics$rate_limits + 1L
      }
      stop("Benchmark GraphQL response contained errors; incomplete report discarded.", call. = FALSE)
    }
    result
  }
}

guarded_pull_snapshot <- function(repos, token, fetch_pulls, request,
                                  days = 365L, route_token = NULL) {
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  metrics$rate_limits <- 0L
  if (is.null(route_token)) route_token <- function(owner) token
  testthat::local_mocked_bindings(
    gh = checked_request(request, metrics),
    .package = "gh"
  )
  pulls <- setNames(lapply(repos, function(slug) {
    parts <- gh.dash:::split_repo_slug(slug)
    fetch_pulls(parts$owner, parts$repo, route_token(parts$owner),
                Sys.Date() - as.integer(days))
  }), repos)
  if (metrics$errors > 0L || metrics$rate_limits > 0L) {
    stop("Benchmark snapshot contained API errors.", call. = FALSE)
  }
  list(pulls = pulls, calls = metrics$calls, errors = metrics$errors,
       not_found = metrics$not_found, rate_limits = metrics$rate_limits)
}
