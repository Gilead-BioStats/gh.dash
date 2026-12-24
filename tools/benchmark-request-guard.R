benchmark_record_quota_probe <- function(guard, seconds) {
  guard$probe_seconds <- guard$probe_seconds + seconds
  guard$probe_calls <- guard$probe_calls + length(guard$tokens)
  phase_metrics <- getOption("gh.dash.benchmark_phase_metrics")
  if (is.environment(phase_metrics)) {
    phase <- phase_metrics$current
    if (is.character(phase) && length(phase) == 1L &&
        phase %in% names(phase_metrics$quota_probe_seconds)) {
      phase_metrics$quota_probe_seconds[[phase]] <-
        phase_metrics$quota_probe_seconds[[phase]] + seconds
    }
  }
  invisible(NULL)
}

benchmark_refresh_quota <- function(guard, request, initial = FALSE) {
  started <- proc.time()[["elapsed"]]
  core <- graphql <- rep(NA_real_, length(guard$tokens))
  failed <- FALSE
  for (i in seq_along(guard$tokens)) {
    response <- suppressWarnings(tryCatch(
      request("GET /rate_limit", .token = guard$tokens[[i]]),
      error = function(err) {
        failed <<- TRUE
        NULL
      }
    ))
    resources <- if (is.list(response)) response$resources else NULL
    core_resource <- if (is.list(resources)) resources$core else NULL
    graphql_resource <- if (is.list(resources)) resources$graphql else NULL
    core_value <- if (is.list(core_resource)) core_resource$remaining else NULL
    graphql_value <- if (is.list(graphql_resource)) {
      graphql_resource$remaining
    } else {
      NULL
    }
    valid <- function(x) {
      (is.integer(x) || is.numeric(x)) && length(x) == 1L &&
        !is.na(x) && is.finite(x) && x >= 0
    }
    if (!valid(core_value) || !valid(graphql_value)) {
      failed <- TRUE
    } else {
      core[[i]] <- as.numeric(core_value)
      graphql[[i]] <- as.numeric(graphql_value)
    }
  }
  elapsed <- proc.time()[["elapsed"]] - started
  benchmark_record_quota_probe(guard, elapsed)
  if (failed) {
    stop("Unable to verify API quota; benchmark stopped before the next request.",
         call. = FALSE)
  }
  threshold_core <- if (initial) guard$minimum_core else guard$core_reserve
  threshold_graphql <- if (initial) guard$minimum_graphql else guard$graphql_reserve
  if (any(core < threshold_core) || any(graphql < threshold_graphql)) {
    stop("API quota safety reserve reached; benchmark stopped before the next request.",
         call. = FALSE)
  }
  guard$core_remaining <- min(core)
  guard$graphql_remaining <- min(graphql)
  guard$rest_since_check <- 0L
  guard$graphql_since_check <- 0L
  invisible(guard)
}

benchmark_new_quota_guard <- function(
  tokens,
  request,
  minimum_core = 4500L,
  minimum_graphql = 1000L,
  core_reserve = 1000L,
  graphql_reserve = 250L,
  graphql_request_headroom = 500L,
  rest_check_every = 20L,
  graphql_check_every = 5L
) {
  if (!is.character(tokens) || !length(tokens) ||
      anyNA(tokens) || any(!nzchar(tokens))) {
    stop("Benchmark quota guard requires every routed credential.", call. = FALSE)
  }
  guard <- new.env(parent = emptyenv())
  guard$tokens <- unique(tokens)
  guard$minimum_core <- as.numeric(minimum_core)
  guard$minimum_graphql <- as.numeric(minimum_graphql)
  guard$core_reserve <- as.numeric(core_reserve)
  guard$graphql_reserve <- as.numeric(graphql_reserve)
  guard$graphql_request_headroom <- as.numeric(graphql_request_headroom)
  guard$rest_check_every <- as.integer(rest_check_every)
  guard$graphql_check_every <- as.integer(graphql_check_every)
  if (anyNA(c(guard$rest_check_every, guard$graphql_check_every)) ||
      guard$rest_check_every < 1L || guard$graphql_check_every < 1L ||
      guard$core_reserve < 1 || guard$graphql_reserve < 1 ||
      guard$graphql_request_headroom < 1 ||
      guard$core_reserve >= guard$minimum_core ||
      guard$graphql_reserve + guard$graphql_request_headroom >=
        guard$minimum_graphql) {
    stop("Invalid benchmark quota guard configuration.", call. = FALSE)
  }
  guard$core_remaining <- 0
  guard$graphql_remaining <- 0
  guard$rest_since_check <- 0L
  guard$graphql_since_check <- 0L
  guard$probe_calls <- 0L
  guard$probe_seconds <- 0
  benchmark_refresh_quota(guard, request, initial = TRUE)
  guard
}

benchmark_quota_before_request <- function(guard, request, endpoint, args) {
  if (is.null(guard)) return(invisible(NULL))
  is_graphql <- identical(endpoint, "POST /graphql")
  credential <- args$.token
  if (is.null(credential)) credential <- guard$tokens[[1L]]
  if (!is.character(credential) || length(credential) != 1L ||
      is.na(credential) || !credential %in% guard$tokens) {
    stop("Unrecognized API credential route; benchmark stopped before the request.",
         call. = FALSE)
  }
  if (guard$rest_since_check >= guard$rest_check_every ||
      (is_graphql &&
       guard$graphql_since_check >= guard$graphql_check_every)) {
    benchmark_refresh_quota(guard, request, initial = FALSE)
  }
  if (guard$core_remaining <= guard$core_reserve ||
      (is_graphql &&
       guard$graphql_remaining <=
         guard$graphql_reserve + guard$graphql_request_headroom)) {
    stop("API quota safety reserve reached; benchmark stopped before the next request.",
         call. = FALSE)
  }
  guard$core_remaining <- guard$core_remaining - 1
  guard$rest_since_check <- guard$rest_since_check + 1L
  if (is_graphql) {
    guard$graphql_remaining <- guard$graphql_remaining - 1
    guard$graphql_since_check <- guard$graphql_since_check + 1L
  }
  invisible(NULL)
}

benchmark_quota_after_request <- function(guard, endpoint, result) {
  if (is.null(guard) || !identical(endpoint, "POST /graphql")) return(TRUE)
  cost <- result$data$rateLimit$cost
  if (!(is.integer(cost) || is.numeric(cost)) || length(cost) != 1L ||
      is.na(cost) || !is.finite(cost) || cost < 1) {
    return("cost_unavailable")
  }
  guard$graphql_remaining <- guard$graphql_remaining - (as.numeric(cost) - 1)
  if (guard$graphql_remaining <= guard$graphql_reserve) {
    return("reserve_reached")
  }
  TRUE
}

checked_request <- function(request, metrics, budget = NULL) {
  function(endpoint, ...) {
    benchmark_quota_before_request(budget, request, endpoint, list(...))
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
    quota_status <- benchmark_quota_after_request(budget, endpoint, result)
    if (identical(quota_status, "cost_unavailable")) {
      metrics$errors <- metrics$errors + 1L
      stop("GraphQL quota cost was unavailable; benchmark stopped fail-closed.",
           call. = FALSE)
    }
    if (identical(quota_status, "reserve_reached")) {
      metrics$errors <- metrics$errors + 1L
      stop("GraphQL quota safety reserve reached; benchmark stopped fail-closed.",
           call. = FALSE)
    }
    result
  }
}

guarded_pull_snapshot <- function(repos, token, fetch_pulls, request,
                                  days = 365L, route_token = NULL, budget = NULL) {
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  metrics$rate_limits <- 0L
  if (is.null(route_token)) route_token <- function(owner) token
  probe_seconds_before <- if (is.null(budget)) 0 else budget$probe_seconds
  probe_calls_before <- if (is.null(budget)) 0L else budget$probe_calls
  testthat::local_mocked_bindings(
    gh = checked_request(request, metrics, budget),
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
       not_found = metrics$not_found, rate_limits = metrics$rate_limits,
       quota_probe_calls = if (is.null(budget)) 0L else
         budget$probe_calls - probe_calls_before,
       quota_probe_seconds = if (is.null(budget)) 0 else
         budget$probe_seconds - probe_seconds_before)
}
