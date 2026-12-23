guard_file <- testthat::test_path("..", "..", "tools", "benchmark-request-guard.R")

test_that("benchmark guard rejects GraphQL errors and unexpected 404s", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  graphql <- checked_request(function(...) list(data = list(), errors = list(list(message = "error"))), metrics)
  expect_error(graphql("POST /graphql"), "GraphQL response contained errors")
  expect_equal(metrics$errors, 1L)

  missing <- checked_request(function(...) {
    stop(structure(list(message = "not found"), class = c("http_error_404", "error", "condition")))
  }, metrics)
  expect_error(missing("GET /repos/{owner}/{repo}"), "incomplete report discarded")
  expect_equal(metrics$errors, 2L)
  expect_error(missing("GET /repos/{owner}/{repo}/compare/{base}...{head}"), class = "http_error_404")
  expect_equal(metrics$not_found, 1L)
  expect_equal(metrics$errors, 2L)
  expect_identical(checked_request(function(...) list(data = list()), metrics)("POST /graphql"),
                   list(data = list()))
})

test_that("snapshot aborts on suppressed-looking PR listing failures, including later pages", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  for (status in c(403L, 404L)) {
    for (failure_page in c(1L, 2L)) {
      request <- function(endpoint, ..., page) {
        if (page == failure_page) {
          stop(structure(list(message = "API failure"),
                         class = c(paste0("http_error_", status), "error", "condition")))
        }
        rep(list(list(updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))), 100L)
      }
      expect_error(
        guarded_pull_snapshot("owner/repo", "token", gh.dash:::fetch_pull_requests_since, request),
        "incomplete report discarded"
      )
    }
  }
})
