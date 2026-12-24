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
  expect_identical(metrics$failure_endpoint_category, "repository_metadata")
  expect_error(missing("GET /repos/{owner}/{repo}/compare/{base}...{head}"), class = "http_error_404")
  expect_equal(metrics$not_found, 1L)
  expect_equal(metrics$errors, 2L)
  expect_identical(checked_request(function(...) list(data = list()), metrics)("POST /graphql"),
                   list(data = list()))
})

test_that("only explicitly optional 404 endpoints are exempted", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  missing_request <- function(...) {
    stop(structure(
      list(message = "private repository and path"),
      class = c("http_error_404", "error", "condition")
    ))
  }
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- metrics$rate_limits <- 0L
  guarded <- checked_request(missing_request, metrics)
  endpoints <- c(
    "GET /repos/{owner}/{repo}",
    "GET /repos/{owner}/{repo}/releases",
    "GET /repos/{owner}/{repo}/milestones",
    "GET /repos/{owner}/{repo}/pulls",
    "GET /repos/{owner}/{repo}/pulls/{pull_number}/reviews",
    "GET /repos/{owner}/{repo}/git/trees/{ref}",
    "GET /repos/{owner}/{repo}/contents/{path}",
    "POST /graphql"
  )
  categories <- c(
    "repository_metadata", "releases", "milestones", "open_pull_requests",
    "pull_request_reviews", "repository_tree", "repository_contents", "graphql"
  )
  for (i in seq_along(endpoints)) {
    expect_error(guarded(endpoints[[i]]), "incomplete report discarded")
    expect_identical(metrics$failure_endpoint_category, categories[[i]])
  }
  expect_equal(metrics$errors, length(endpoints))
  expect_equal(metrics$not_found, 0L)

  tree_error <- testthat::with_mocked_bindings(
    tryCatch(
      gh.dash:::fetch_repo_git_tree(
        "private-owner", "private-repo", "main", "fixture-token"
      ),
      error = identity
    ),
    .package = "gh",
    gh = checked_request(missing_request, metrics)
  )
  expect_match(conditionMessage(tree_error), "incomplete report discarded")
  expect_identical(metrics$failure_endpoint_category, "repository_tree")
  contents_error <- testthat::with_mocked_bindings(
    tryCatch(
      gh.dash:::fetch_repo_file_content(
        "private-owner", "private-repo", "tests/testthat/test.R",
        "main", "fixture-token"
      ),
      error = identity
    ),
    .package = "gh",
    gh = checked_request(missing_request, metrics)
  )
  expect_match(conditionMessage(contents_error), "incomplete report discarded")
  expect_identical(metrics$failure_endpoint_category, "repository_contents")

  branch <- testthat::with_mocked_bindings(
    gh.dash:::fetch_branch_comparison(
      "private-owner", "private-repo", "main", "dev", "fixture-token"
    ),
    .package = "gh",
    gh = checked_request(missing_request, metrics)
  )
  asset_url <- paste0(
    "https://api.github.com/repos/private-owner/private-repo/",
    "releases/assets/98765"
  )
  asset <- testthat::with_mocked_bindings(
    tryCatch(
      gh.dash:::fetch_release_asset_content(asset_url, "fixture-token"),
      error = identity
    ),
    .package = "gh",
    gh = checked_request(missing_request, metrics)
  )
  expect_null(branch)
  expect_match(conditionMessage(asset), "incomplete report discarded")
  expect_equal(metrics$not_found, 1L)
  expect_equal(metrics$errors, length(endpoints) + 3L)
  expect_identical(metrics$failure_endpoint_category, "release_asset_download")
  expect_identical(
    benchmark_endpoint_category(
      "GET /repos/{owner}/{repo}/compare/{base}...{head}"
    ),
    "branch_comparison"
  )
  expect_identical(
    benchmark_endpoint_category(asset_url),
    "release_asset_download"
  )
  expect_false(benchmark_expected_404_endpoint(asset_url))
  expect_false(benchmark_expected_404_endpoint(endpoints[[7L]]))
})

test_that("listed coverage asset 404s fail closed but absent assets need no request", {
  source(guard_file, local = TRUE)
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- metrics$rate_limits <- 0L
  releases <- list(list(
    draft = FALSE, prerelease = FALSE,
    assets = list(list(
      name = "coverage-summary.json",
      url = "https://api.github.com/repos/fixture/repo/releases/assets/123"
    ))
  ))
  testthat::with_mocked_bindings(
    {
      expect_error(
        gh.dash:::fetch_coverage_percent(
          "fixture", "repo", "fixture-token", releases = releases
        ),
        "incomplete report discarded"
      )
      expect_equal(metrics$errors, 1L)
      expect_equal(metrics$not_found, 0L)
      expect_identical(metrics$failure_endpoint_category, "release_asset_download")
      releases[[1L]]$assets <- list()
      absent <- gh.dash:::fetch_coverage_percent(
        "fixture", "repo", "fixture-token", releases = releases
      )
      expect_true(is.na(absent$coverage_percent))
      expect_equal(metrics$calls, 1L)
    },
    .package = "gh",
    gh = checked_request(function(...) {
      stop(structure(
        list(message = "private token and URL"),
        class = c("http_error_404", "error", "condition")
      ))
    }, metrics)
  )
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
        paste0("Benchmark snapshot failed: http_", status)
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
  reserve_error <- tryCatch(
    wrapped("GET /two", .token = "private-token"),
    error = identity
  )
  expect_identical(reserve_error$category, "quota_reserve_reached")
  expect_equal(reserve_error$observations$quota_core_remaining, 900)
  expect_equal(reserve_error$observations$quota_core_required, 1000)
  expect_equal(api_calls, 1L)
  expect_false(grepl("private-token", conditionMessage(reserve_error), fixed = TRUE))

  broken <- benchmark_new_quota_guard
  probe_error <- tryCatch(
    broken("secret-token", function(...) {
      stop(structure(
        list(message = "private URL and token"),
        class = c("http_error_403", "error", "condition")
      ))
    }),
    error = identity
  )
  expect_identical(probe_error$category, "quota_probe_failure")
  expect_equal(probe_error$observations$quota_probe_http_status, 403)
  expect_false(grepl("private", conditionMessage(probe_error), fixed = TRUE))
  missing_quota <- tryCatch(
    broken("secret-token", function(...) list(resources = list())),
    error = identity
  )
  expect_identical(missing_quota$category, "quota_probe_failure")
})

test_that("quota guard refreshes quota when GraphQL cost is not returned", {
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
  result <- wrapped("POST /graphql", .token = "known-token")
  expect_identical(result, list(data = list()))
  expect_equal(metrics$errors, 1L)
  expect_identical(
    metrics$failure_categories,
    "unrecognized_token_route"
  )
  expect_equal(guard$probe_calls, 2L)
  expect_equal(guard$graphql_remaining, 1000)
})

test_that("issue-count GraphQL calls without cost refresh quota safely", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)

  run_issue_count <- function(request) {
    guard <- benchmark_new_quota_guard("fixture-token", request)
    metrics <- new.env(parent = emptyenv())
    metrics$calls <- metrics$errors <- metrics$not_found <-
      metrics$rate_limits <- 0L
    result <- testthat::with_mocked_bindings(
      tryCatch(
        gh.dash:::fetch_issue_counts("fixture-org", "fixture-repo", "fixture-token"),
        error = identity
      ),
      .package = "gh",
      gh = checked_request(request, metrics, guard)
    )
    list(result = result, guard = guard, metrics = metrics)
  }

  quota_probes <- 0L
  query_text <- NULL
  success <- run_issue_count(function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      quota_probes <<- quota_probes + 1L
      return(list(resources = list(
        core = list(remaining = 5000L),
        graphql = list(remaining = 1000L)
      )))
    }
    args <- list(...)
    query_text <<- args$query
    list(data = list(
      open_total = list(issueCount = 3L),
      closed_total = list(issueCount = 4L),
      o90 = list(issueCount = 5L),
      c90 = list(issueCount = 6L)
    ))
  })
  expect_identical(success$result$issues_snapshot, list(open = 3L, closed = 4L))
  expect_identical(success$result$issues_90day, list(opened = 5L, closed = 6L))
  expect_false(grepl("rateLimit", query_text, fixed = TRUE))
  expect_equal(quota_probes, 2L)
  expect_equal(success$metrics$calls, 1L)
  expect_equal(success$metrics$errors, 0L)
  expect_equal(success$guard$graphql_remaining, 1000)

  reserve_probes <- 0L
  reserve <- run_issue_count(function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      reserve_probes <<- reserve_probes + 1L
      return(list(resources = list(
        core = list(remaining = 5000L),
        graphql = list(remaining = if (reserve_probes == 1L) 1000L else 750L)
      )))
    }
    list(data = list(
      open_total = list(issueCount = 1L),
      closed_total = list(issueCount = 2L),
      o90 = list(issueCount = 3L),
      c90 = list(issueCount = 4L)
    ))
  })
  expect_identical(reserve$result$category, "quota_reserve_reached")
  expect_equal(reserve$result$observations$quota_graphql_remaining, 750)
  expect_equal(reserve$result$observations$quota_graphql_required, 750)
  expect_equal(reserve$metrics$calls, 1L)
  expect_equal(reserve$metrics$errors, 1L)

  probe_count <- 0L
  probe_failure <- run_issue_count(function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      probe_count <<- probe_count + 1L
      if (probe_count > 1L) {
        stop(structure(
          list(message = "private token and URL"),
          class = c("http_error_403", "error", "condition")
        ))
      }
      return(list(resources = list(
        core = list(remaining = 5000L),
        graphql = list(remaining = 1000L)
      )))
    }
    list(data = list(
      open_total = list(issueCount = 1L),
      closed_total = list(issueCount = 2L),
      o90 = list(issueCount = 3L),
      c90 = list(issueCount = 4L)
    ))
  })
  expect_identical(probe_failure$result$category, "quota_probe_failure")
  expect_equal(probe_failure$result$observations$quota_probe_http_status, 403)
  expect_false(grepl("private", conditionMessage(probe_failure$result), fixed = TRUE))
  expect_equal(probe_failure$metrics$errors, 1L)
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
  reserve_error <- tryCatch(
    wrapped("POST /graphql", .token = "graphql-token"),
    error = identity
  )
  expect_identical(reserve_error$category, "quota_reserve_reached")
  expect_equal(reserve_error$observations$quota_graphql_remaining, 400)
  expect_equal(reserve_error$observations$quota_graphql_required, 750)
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
  reserve_error <- tryCatch(
    wrapped("POST /graphql", .token = "graphql-token"),
    error = identity
  )
  expect_identical(reserve_error$category, "quota_reserve_reached")
  expect_equal(reserve_error$observations$quota_graphql_remaining, 200)
  expect_equal(metrics$errors, 1L)
})

test_that("safe_gh propagates quota probe failures but preserves expected 404s", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)

  probes <- 0L
  probe_request <- function(endpoint, ..., .token) {
    if (identical(endpoint, "GET /rate_limit")) {
      probes <<- probes + 1L
      if (probes == 1L) {
        return(list(resources = list(
          core = list(remaining = 5000L), graphql = list(remaining = 2000L)
        )))
      }
      stop(structure(
        list(message = "private token and URL"),
        class = c("http_error_403", "error", "condition")
      ))
    }
    list(data = list())
  }
  guard <- benchmark_new_quota_guard(
    "fixture-token", probe_request, rest_check_every = 1L
  )
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- metrics$rate_limits <- 0L
  probe_failure <- testthat::with_mocked_bindings(
    {
      gh.dash:::safe_gh(
        gh::gh, "GET /repos/{owner}/{repo}", owner = "fixture",
        repo = "repo", .token = "fixture-token"
      )
      tryCatch(
        gh.dash:::safe_gh(
          gh::gh, "GET /repos/{owner}/{repo}", owner = "fixture",
          repo = "repo", .token = "fixture-token"
        ),
        error = identity
      )
    },
    .package = "gh",
    gh = checked_request(probe_request, metrics, guard)
  )
  expect_identical(probe_failure$category, "quota_probe_failure")
  expect_equal(probe_failure$observations$quota_probe_http_status, 403)
  expect_equal(metrics$calls, 1L)
  expect_equal(metrics$errors, 1L)
  expect_false(grepl("private", conditionMessage(probe_failure), fixed = TRUE))

  missing_request <- function(endpoint, ..., .token) {
    stop(structure(
      list(message = "private missing resource"),
      class = c("http_error_404", "error", "condition")
    ))
  }
  missing_guard <- benchmark_new_quota_guard(
    "fixture-token",
    function(endpoint, ..., .token) {
      list(resources = list(
        core = list(remaining = 5000L), graphql = list(remaining = 2000L)
      ))
    }
  )
  missing_metrics <- new.env(parent = emptyenv())
  missing_metrics$calls <- missing_metrics$errors <-
    missing_metrics$not_found <- missing_metrics$rate_limits <- 0L
  missing_result <- testthat::with_mocked_bindings(
    gh.dash:::safe_gh(
      gh::gh,
      "GET /repos/{owner}/{repo}/compare/{base}...{head}",
      owner = "fixture", repo = "repo", base = "main", head = "dev",
      .token = "fixture-token"
    ),
    .package = "gh",
    gh = checked_request(missing_request, missing_metrics, missing_guard)
  )
  expect_null(missing_result)
  expect_equal(missing_metrics$not_found, 1L)
  expect_equal(missing_metrics$errors, 0L)
})

test_that("report rendering captures failures and warnings without exposing them", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  directory <- file.path(getwd(), paste0(".benchmark-render-helper-", Sys.getpid()))
  dir.create(directory, recursive = TRUE)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  output <- file.path(directory, "index.html")
  failed <- benchmark_capture_report_render(
    function() {
      warning("private warning")
      stop("private report payload and token")
    },
    output
  )
  expect_true(failed$failed)
  expect_false(failed$output_exists)
  expect_false(any(grepl("private", failed$messages, fixed = TRUE)))

  completed <- benchmark_capture_report_render(
    function() {
      message("Report phase PR activity: 0.001 seconds")
      writeLines("<html></html>", output)
    },
    output
  )
  expect_false(completed$failed)
  expect_true(completed$output_exists)
  expect_true(any(grepl("Report phase PR activity", completed$messages,
                        fixed = TRUE)))
})

test_that("render failure categories prefer sanitized API status over generic errors", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  api_metrics <- new.env(parent = emptyenv())
  review_metrics <- new.env(parent = emptyenv())
  api_metrics$failure_categories <- "http_401"
  api_metrics$errors <- 1L
  review_metrics$errors <- 0L
  expect_identical(
    benchmark_render_failure_category(api_metrics, review_metrics),
    "http_401"
  )
  for (category in c(
    "quota_reserve_reached", "quota_probe_failure",
    "graphql_cost_unavailable", "quota_guard_failure"
  )) {
    api_metrics$failure_categories <- category
    expect_identical(
      benchmark_render_failure_category(api_metrics, review_metrics),
      category
    )
  }
  api_metrics$failure_categories <- character()
  api_metrics$errors <- 0L
  expect_identical(
    benchmark_render_failure_category(api_metrics, review_metrics),
    "report_render_failure"
  )
})

test_that("failed API status codes are categorized without preserving error text", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  categories <- c(`401` = "http_401", `403` = "http_403", `404` = "http_404")
  for (status in names(categories)) {
    metrics <- new.env(parent = emptyenv())
    metrics$calls <- metrics$errors <- metrics$not_found <-
      metrics$rate_limits <- 0L
    request <- checked_request(function(...) {
      stop(structure(
        list(message = "private URL and response payload"),
        class = c(paste0("http_error_", status), "error", "condition")
      ))
    }, metrics)
    expect_error(
      request("GET /repos/{owner}/{repo}"),
      "Benchmark API request failed; incomplete report discarded."
    )
    expect_identical(metrics$failure_categories, unname(categories[[status]]))
  }
})

test_that("snapshot diagnostics expose sanitized HTTP and network categories", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  secret <- "https://api.github.com/repos/private-org/private-repo?token=secret-token"
  for (status in c(401L, 403L, 404L, 500L)) {
    expected <- switch(as.character(status),
                       "401" = "http_401", "403" = "http_403",
                       "404" = "http_404", "other_http_network")
    request <- function(endpoint, ..., .token) {
      stop(structure(
        list(message = paste(secret, "quota rate limit"),
             response = list(status = status)),
        class = c(paste0("http_error_", status), "error", "condition")
      ))
    }
    result <- tryCatch(
      guarded_pull_snapshot(
        "private-org/private-repo", "secret-token",
        function(owner, repo, token, since_date) {
          gh::gh("GET /repos/{owner}/{repo}/pulls", owner = owner,
                 repo = repo, .token = token)
        },
        request = request
      ),
      error = identity
    )
    expect_match(conditionMessage(result), expected, fixed = TRUE)
    expect_false(grepl(secret, conditionMessage(result), fixed = TRUE))
    expect_false(grepl("secret-token", conditionMessage(result), fixed = TRUE))
    expect_false(grepl("private-org", conditionMessage(result), fixed = TRUE))
    expect_false(grepl("private-repo", conditionMessage(result), fixed = TRUE))
  }

  network_error <- tryCatch(
    guarded_pull_snapshot(
      "private-org/private-repo", "secret-token",
      function(owner, repo, token, since_date) {
        gh::gh("GET /repos/{owner}/{repo}/pulls", owner = owner,
               repo = repo, .token = token)
      },
      request = function(...) stop(secret)
    ),
    error = identity
  )
  expect_match(conditionMessage(network_error), "other_http_network", fixed = TRUE)
  expect_false(grepl(secret, conditionMessage(network_error), fixed = TRUE))
})

test_that("snapshot diagnostics identify unrecognized routed credentials", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  request <- function(endpoint, ..., .token) {
    list(resources = list(
      core = list(remaining = 5000L), graphql = list(remaining = 1000L)
    ))
  }
  budget <- benchmark_new_quota_guard("known-token", request)
  result <- tryCatch(
    guarded_pull_snapshot(
      "owner/repo", "known-token",
      function(owner, repo, token, since_date) {
        gh::gh("GET /repos/{owner}/{repo}/pulls", owner = owner,
               repo = repo, .token = "unrecognized-private-token")
      },
      request = request,
      budget = budget
    ),
    error = identity
  )
  expect_match(conditionMessage(result), "unrecognized_token_route", fixed = TRUE)
  expect_false(grepl("unrecognized-private-token", conditionMessage(result),
                     fixed = TRUE))
  expect_false(grepl("owner/repo", conditionMessage(result), fixed = TRUE))

  budget$core_remaining <- budget$core_reserve
  quota_error <- tryCatch(
    guarded_pull_snapshot(
      "owner/repo", "known-token",
      function(owner, repo, token, since_date) {
        gh::gh("GET /repos/{owner}/{repo}/pulls", owner = owner,
               repo = repo, .token = token)
      },
      request = request,
      budget = budget
    ),
    error = identity
  )
  expect_match(conditionMessage(quota_error), "quota_reserve_reached", fixed = TRUE)
})

test_that("bounded quota waiting uses every credential's reset and simulated time", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  wall_time <- 1000
  elapsed_time <- 0
  poll <- 0L
  sleeps <- numeric()
  tokens <- c("default-token", "owner-token")
  request <- function(endpoint, ..., .token) {
    poll <<- poll + 1L
    cycle <- ceiling(poll / length(tokens))
    core_low <- cycle == 1L && identical(.token, "default-token")
    graphql_low <- cycle == 1L && identical(.token, "owner-token")
    list(resources = list(
      core = list(
        remaining = if (core_low) 3000L else 5000L,
        limit = 5000L, reset = if (core_low) 1010L else 5000L
      ),
      graphql = list(
        remaining = if (graphql_low) 800L else 5000L,
        limit = 5000L, reset = if (graphql_low) 1040L else 5000L
      )
    ))
  }
  wait_state <- new.env(parent = emptyenv())
  snapshot <- benchmark_wait_for_quota(
    tokens, request, minimum_core = 4000L, minimum_graphql = 1000L,
    max_wait_seconds = 60L, wait_state = wait_state,
    now = function() wall_time,
    elapsed = function() elapsed_time,
    sleep = function(seconds) {
      sleeps <<- c(sleeps, seconds)
      wall_time <<- wall_time + seconds
      elapsed_time <<- elapsed_time + seconds
    },
    job_started_elapsed = 0, workflow_timeout_seconds = 120L,
    workflow_reserve_seconds = 30L
  )
  expect_equal(sleeps, 45)
  expect_equal(wait_state$waited_seconds, 45)
  expect_equal(snapshot$probe_calls, 4L)
  expect_equal(snapshot$core, c(5000, 5000))
  expect_equal(snapshot$graphql, c(5000, 5000))
  guard <- benchmark_new_quota_guard(
    tokens, request, initial_quota = snapshot
  )
  expect_equal(guard$probe_calls, 4L)
  expect_equal(poll, 4L)
})

test_that("bounded quota waiting stops on cap, infeasible quota, and timeout", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  sleeps <- 0L
  low_quota <- function(endpoint, ..., .token) {
    list(resources = list(
      core = list(remaining = 3000L, limit = 5000L, reset = 2000L),
      graphql = list(remaining = 800L, limit = 5000L, reset = 2000L)
    ))
  }
  wait_state <- new.env(parent = emptyenv())
  expect_error(
    benchmark_wait_for_quota(
      "token", low_quota, 4000L, 1000L, 20L, wait_state,
      now = function() 1000, elapsed = function() 0,
      sleep = function(seconds) sleeps <<- sleeps + 1L,
      job_started_elapsed = 0
    ),
    "wait cap"
  )
  expect_equal(sleeps, 0L)

  infeasible <- function(endpoint, ..., .token) {
    list(resources = list(
      core = list(remaining = 3000L, limit = 3500L, reset = 2000L),
      graphql = list(remaining = 800L, limit = 5000L, reset = 2000L)
    ))
  }
  expect_error(
    benchmark_wait_for_quota(
      "token", infeasible, 4000L, 1000L, 18000L,
      new.env(parent = emptyenv()),
      now = function() 1000, elapsed = function() 0,
      sleep = function(seconds) sleeps <<- sleeps + 1L,
      job_started_elapsed = 0
    ),
    "cannot support"
  )
  expect_equal(sleeps, 0L)

  near_timeout <- function(endpoint, ..., .token) {
    list(resources = list(
      core = list(remaining = 3000L, limit = 5000L, reset = 1001L),
      graphql = list(remaining = 800L, limit = 5000L, reset = 1001L)
    ))
  }
  expect_error(
    benchmark_wait_for_quota(
      "token", near_timeout, 4000L, 1000L, 18000L,
      new.env(parent = emptyenv()),
      now = function() 1000, elapsed = function() 21000,
      sleep = function(seconds) sleeps <<- sleeps + 1L,
      job_started_elapsed = 0
    ),
    "workflow timeout"
  )
  expect_equal(sleeps, 0L)
})

test_that("bounded quota wait cap is cumulative across pair boundaries", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  wall_time <- 1000
  elapsed_time <- 0
  polls <- 0L
  sleeps <- numeric()
  request <- function(endpoint, ..., .token) {
    polls <<- polls + 1L
    if (polls == 2L) {
      return(list(resources = list(
        core = list(remaining = 5000L, limit = 5000L, reset = 5000L),
        graphql = list(remaining = 5000L, limit = 5000L, reset = 5000L)
      )))
    }
    reset <- if (polls == 1L) 1001L else wall_time + 10L
    list(resources = list(
      core = list(remaining = 3000L, limit = 5000L, reset = reset),
      graphql = list(remaining = 800L, limit = 5000L, reset = reset)
    ))
  }
  wait_state <- new.env(parent = emptyenv())
  wait_args <- list(
    tokens = "token", request = request,
    minimum_core = 4000L, minimum_graphql = 1000L,
    max_wait_seconds = 20L, wait_state = wait_state,
    now = function() wall_time,
    elapsed = function() elapsed_time,
    sleep = function(seconds) {
      sleeps <<- c(sleeps, seconds)
      wall_time <<- wall_time + seconds
      elapsed_time <<- elapsed_time + seconds
    },
    job_started_elapsed = 0
  )
  do.call(benchmark_wait_for_quota, wait_args)
  expect_equal(wait_state$waited_seconds, 6)
  expect_error(do.call(benchmark_wait_for_quota, wait_args), "wait cap")
  expect_equal(sleeps, 6)
})

test_that("next-pair quota floors account for the largest completed pair", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  state <- list(rows = list(
    data.frame(
      pair = rep(1L, 4L),
      all_gh_calls = c(1500L, 1600L, 1700L, 1800L),
      graphql_cost = c(700L, 800L, 900L, 1000L)
    ),
    data.frame(
      pair = rep(2L, 4L),
      all_gh_calls = rep(100L, 4L),
      graphql_cost = rep(100L, 4L)
    )
  ))
  expect_equal(
    benchmark_required_pair_quota(state),
    list(minimum_core = 7600, minimum_graphql = 4150)
  )
})

test_that("quota wait remains fail-fast unless explicitly enabled with a bounded cap", {
  skip_if_not(file.exists(guard_file))
  source(guard_file, local = TRUE)
  expect_equal(
    benchmark_quota_wait_settings("false", ""),
    list(enabled = FALSE, max_wait_seconds = 0)
  )
  expect_equal(
    benchmark_quota_wait_settings("true", "120"),
    list(enabled = TRUE, max_wait_seconds = 120)
  )
  expect_error(benchmark_quota_wait_settings("true", ""), "integer")
  expect_error(benchmark_quota_wait_settings("true", "18001"), "integer")
  expect_error(benchmark_quota_wait_settings("maybe", "120"), "must be true or false")
})
