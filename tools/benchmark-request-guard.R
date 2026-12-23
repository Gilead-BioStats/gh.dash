checked_request <- function(request, metrics) {
  function(endpoint, ...) {
    metrics$calls <- metrics$calls + 1L
    result <- tryCatch(request(endpoint, ...), error = function(err) {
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
      stop("Benchmark GraphQL response contained errors; incomplete report discarded.", call. = FALSE)
    }
    result
  }
}

guarded_pull_snapshot <- function(repos, token, fetch_pulls, request) {
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  testthat::local_mocked_bindings(
    gh = checked_request(request, metrics),
    .package = "gh"
  )
  pulls <- setNames(lapply(repos, function(slug) {
    parts <- gh.dash:::split_repo_slug(slug)
    fetch_pulls(parts$owner, parts$repo, token, Sys.Date() - 365L)
  }), repos)
  if (metrics$errors > 0L) stop("Benchmark snapshot contained API errors.", call. = FALSE)
  pulls
}
