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

test_that("benchmark snapshot routes owner credentials without recording them", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  tokens <- list(default = "registry-token",
                 owners = c("Gilead-BioStats" = "repositories-token"))
  observed <- character()
  snapshot <- guarded_pull_snapshot(
    c("Gilead-BioStats/one", "other/two"), tokens,
    function(owner, repo, token, since_date) {
      observed[[length(observed) + 1L]] <<- token
      list()
    },
    request = function(...) list(),
    days = 30L,
    route_token = function(owner) gh.dash:::repo_token(tokens, owner)
  )
  expect_identical(observed, c("repositories-token", "registry-token"))
  expect_equal(length(snapshot$pulls), 2L)
  expect_false(any(c("registry-token", "repositories-token") %in% names(snapshot)))
})

test_that("benchmark request guard counts rate limits without exposing response text", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  guarded <- checked_request(function(...) {
    stop(structure(
      list(message = "API rate limit exceeded for private payload"),
      class = c("http_error_403", "error", "condition")
    ))
  }, metrics)
  expect_error(guarded("GET /repos/{owner}/{repo}"), "incomplete report discarded")
  expect_equal(metrics$rate_limits, 1L)
  expect_equal(metrics$errors, 1L)
})

test_that("quota guard checks all routed credentials and polls at bounded intervals", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  api_calls <- quota_checks <- character()
  request <- function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      quota_checks <<- c(quota_checks, .token)
      return(list(resources = list(
        core = list(remaining = if (.token == "owner-token") 4900L else 4800L),
        graphql = list(remaining = if (.token == "owner-token") 900L else 800L)
      )))
    }
    api_calls <<- c(api_calls, .token)
    if (identical(endpoint, "POST /graphql")) {
      return(list(data = list(rateLimit = list(cost = 3L))))
    }
    list(data = list())
  }
  guard <- benchmark_new_quota_guard(
    c("registry-token", "owner-token"), request,
    minimum_core = 4000L, minimum_graphql = 500L,
    core_reserve = 1000L, graphql_reserve = 250L,
    graphql_request_headroom = 100L,
    rest_check_every = 2L, graphql_check_every = 2L
  )
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  wrapped <- checked_request(request, metrics, guard)
  wrapped("GET /one", .token = "registry-token")
  wrapped("GET /two", .token = "owner-token")
  phase_metrics <- new.env(parent = emptyenv())
  phase_metrics$current <- "PR activity"
  phase_metrics$quota_probe_seconds <- c("PR activity" = 0)
  old <- options(gh.dash.benchmark_phase_metrics = phase_metrics)
  on.exit(options(old), add = TRUE)
  probe_start <- guard$probe_seconds
  wrapped("GET /three", .token = "owner-token")
  wrapped("POST /graphql", .token = "owner-token")
  expect_identical(api_calls, c("registry-token", "owner-token",
                                "owner-token", "owner-token"))
  expect_length(quota_checks, 4L)
  expect_equal(guard$core_remaining, 4798)
  expect_equal(guard$graphql_remaining, 797)
  expect_equal(guard$probe_calls, 4L)
  expect_equal(phase_metrics$quota_probe_seconds[["PR activity"]],
               guard$probe_seconds - probe_start)
})

test_that("snapshot API calls are guarded and route quota checks across credentials", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  tokens <- c("registry-token", "owner-token")
  actual_tokens <- character()
  request <- function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      return(list(resources = list(
        core = list(remaining = 5000L), graphql = list(remaining = 2000L)
      )))
    }
    actual_tokens <<- c(actual_tokens, .token)
    list(data = list())
  }
  guard <- benchmark_new_quota_guard(
    tokens, request, rest_check_every = 1L
  )
  token_config <- list(default = tokens[[1L]],
                       owners = c("owner" = tokens[[2L]]))
  snapshot <- guarded_pull_snapshot(
    c("owner/one", "other/two"), token_config,
    function(owner, repo, token, since_date) {
      gh::gh("GET /repos/{owner}/{repo}/pulls", owner = owner, repo = repo,
             .token = token)
      list()
    },
    request = request,
    route_token = function(owner) gh.dash:::repo_token(token_config, owner),
    budget = guard
  )
  expect_identical(actual_tokens, c("owner-token", "registry-token"))
  expect_equal(snapshot$calls, 2L)
  expect_equal(snapshot$quota_probe_calls, 2L)
})

test_that("quota guard stops before crossing reserves and sanitizes probe failures", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  quota_checks <- 0L
  api_calls <- 0L
  request <- function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      quota_checks <<- quota_checks + 1L
      core_remaining <- if (quota_checks == 1L) 5000L else 900L
      return(list(resources = list(
        core = list(remaining = core_remaining),
        graphql = list(remaining = 1000L)
      )))
    }
    api_calls <<- api_calls + 1L
    list(data = list())
  }
  guard <- benchmark_new_quota_guard(
    "private-token", request, rest_check_every = 1L
  )
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  wrapped <- checked_request(request, metrics, guard)
  wrapped("GET /one", .token = "private-token")
  expect_error(wrapped("GET /two", .token = "private-token"), "safety reserve")
  expect_equal(api_calls, 1L)
  expect_false(grepl("private-token", conditionMessage(
    tryCatch(wrapped("GET /two", .token = "private-token"),
             error = identity)
  ), fixed = TRUE))

  broken <- benchmark_new_quota_guard
  expect_error(
    broken("secret-token", function(...) stop("secret-token private payload")),
    "Unable to verify API quota"
  )
  expect_error(
    broken("secret-token", function(...) list(resources = list())),
    "Unable to verify API quota"
  )
})

test_that("quota guard fails closed without GraphQL cost and for unrouted tokens", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  request <- function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      return(list(resources = list(
        core = list(remaining = 5000L), graphql = list(remaining = 1000L)
      )))
    }
    list(data = list())
  }
  guard <- benchmark_new_quota_guard("known-token", request)
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  wrapped <- checked_request(request, metrics, guard)
  expect_error(wrapped("GET /api", .token = "other-token"), "Unrecognized API")
  expect_error(wrapped("POST /graphql", .token = "known-token"), "cost was unavailable")
  expect_equal(metrics$errors, 1L)
})

test_that("quota guard stops before GraphQL point reserve is crossed", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  quota_checks <- 0L
  graphql_calls <- 0L
  request <- function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      quota_checks <<- quota_checks + 1L
      return(list(resources = list(
        core = list(remaining = 5000L),
        graphql = list(remaining = if (quota_checks == 1L) 1000L else 200L)
      )))
    }
    graphql_calls <<- graphql_calls + 1L
    list(data = list(rateLimit = list(cost = 600L)))
  }
  guard <- benchmark_new_quota_guard(
    "graphql-token", request, graphql_check_every = 5L
  )
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  wrapped <- checked_request(request, metrics, guard)
  wrapped("POST /graphql", .token = "graphql-token")
  expect_error(wrapped("POST /graphql", .token = "graphql-token"),
               "safety reserve")
  expect_equal(graphql_calls, 1L)
  expect_equal(quota_checks, 1L)
})

test_that("quota guard fails closed if one GraphQL response consumes the reserve", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  request <- function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      return(list(resources = list(
        core = list(remaining = 5000L), graphql = list(remaining = 1000L)
      )))
    }
    list(data = list(rateLimit = list(cost = 800L)))
  }
  guard <- benchmark_new_quota_guard("graphql-token", request)
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  wrapped <- checked_request(request, metrics, guard)
  expect_error(wrapped("POST /graphql", .token = "graphql-token"),
               "safety reserve")
  expect_equal(metrics$errors, 1L)
})
