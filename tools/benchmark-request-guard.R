benchmark_record_quota_probe <- function(guard, seconds) {
  guard$probe_seconds <- guard$probe_seconds + seconds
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

benchmark_quota_field <- function(resource, field) {
  value <- if (is.list(resource)) resource[[field]] else NULL
  if ((is.integer(value) || is.numeric(value)) && length(value) == 1L &&
      !is.na(value) && is.finite(value) && value >= 0) {
    as.numeric(value)
  } else {
    NA_real_
  }
}

benchmark_quota_observation_names <- function() {
  c(
    "quota_core_remaining", "quota_graphql_remaining",
    "quota_core_required", "quota_graphql_required",
    "quota_probe_http_status"
  )
}

benchmark_quota_failure <- function(category, observations = list()) {
  allowed <- c(
    "quota_reserve_reached", "quota_probe_failure",
    "graphql_cost_unavailable", "quota_guard_failure"
  )
  if (!category %in% allowed) category <- "quota_guard_failure"
  safe <- setNames(as.list(rep(NA_real_, length(benchmark_quota_observation_names()))),
                   benchmark_quota_observation_names())
  if (is.list(observations)) {
    for (name in intersect(names(observations), names(safe))) {
      value <- observations[[name]]
      if ((is.integer(value) || is.numeric(value)) && length(value) == 1L &&
          !is.na(value) && is.finite(value) && value >= 0) {
        safe[[name]] <- as.numeric(value)
      }
    }
  }
  structure(
    list(
      message = paste0("Benchmark quota guard failure: ", category, "."),
      call = NULL,
      category = category,
      observations = safe
    ),
    class = c("benchmark_quota_failure", "error", "condition")
  )
}

benchmark_quota_failure_category <- function(err) {
  if (inherits(err, "benchmark_quota_failure") &&
      is.character(err$category) && length(err$category) == 1L) {
    return(err$category)
  }
  NULL
}

benchmark_record_quota_failure <- function(metrics, category, observations = list()) {
  benchmark_record_api_failure_category(metrics, category)
  if (identical(category, "graphql_cost_unavailable")) {
    metrics$graphql_cost_unavailable <- TRUE
  }
  for (name in intersect(names(observations), benchmark_quota_observation_names())) {
    value <- observations[[name]]
    if ((is.integer(value) || is.numeric(value)) && length(value) == 1L &&
        !is.na(value) && is.finite(value) && value >= 0) {
      metrics[[name]] <- as.numeric(value)
    }
  }
  invisible(NULL)
}

benchmark_read_quota <- function(tokens, request) {
  if (!is.character(tokens) || !length(tokens) ||
      anyNA(tokens) || any(!nzchar(tokens))) {
    stop("Benchmark quota guard requires every routed credential.", call. = FALSE)
  }
  tokens <- unique(tokens)
  started <- proc.time()[["elapsed"]]
  count <- length(tokens)
  core <- graphql <- core_limit <- graphql_limit <-
    core_reset <- graphql_reset <- rep(NA_real_, count)
  probe_http_status <- rep(NA_real_, count)
  failed <- FALSE
  for (i in seq_len(count)) {
    response <- suppressWarnings(tryCatch(
      request("GET /rate_limit", .token = tokens[[i]]),
      error = function(err) {
        failed <<- TRUE
        status <- benchmark_http_status(err)
        if (!is.na(status) && status >= 0) {
          probe_http_status[[i]] <<- as.numeric(status)
        }
        NULL
      }
    ))
    resources <- if (is.list(response)) response$resources else NULL
    core_resource <- if (is.list(resources)) resources$core else NULL
    graphql_resource <- if (is.list(resources)) resources$graphql else NULL
    core[[i]] <- benchmark_quota_field(core_resource, "remaining")
    graphql[[i]] <- benchmark_quota_field(graphql_resource, "remaining")
    core_limit[[i]] <- benchmark_quota_field(core_resource, "limit")
    graphql_limit[[i]] <- benchmark_quota_field(graphql_resource, "limit")
    core_reset[[i]] <- benchmark_quota_field(core_resource, "reset")
    graphql_reset[[i]] <- benchmark_quota_field(graphql_resource, "reset")
    if (is.na(core[[i]]) || is.na(graphql[[i]])) failed <- TRUE
  }
  elapsed <- proc.time()[["elapsed"]] - started
  if (failed) {
    observed_core <- core[is.finite(core)]
    observed_graphql <- graphql[is.finite(graphql)]
    observed_status <- probe_http_status[is.finite(probe_http_status)]
    stop(benchmark_quota_failure("quota_probe_failure", list(
      quota_core_remaining = if (length(observed_core)) min(observed_core) else NA_real_,
      quota_graphql_remaining = if (length(observed_graphql)) min(observed_graphql) else NA_real_,
      quota_probe_http_status = if (length(observed_status)) {
        observed_status[[1L]]
      } else NA_real_
    )))
  }
  list(
    tokens = unique(tokens),
    core = core, graphql = graphql,
    core_limit = core_limit, graphql_limit = graphql_limit,
    core_reset = core_reset, graphql_reset = graphql_reset,
    probe_calls = count, probe_seconds = elapsed
  )
}

benchmark_apply_quota_snapshot <- function(
  guard,
  snapshot,
  initial = FALSE,
  preserve_graphql_headroom = FALSE
) {
  if (!is.list(snapshot) || !identical(snapshot$tokens, guard$tokens) ||
      !is.numeric(snapshot$core) || length(snapshot$core) != length(guard$tokens) ||
      !is.numeric(snapshot$graphql) ||
      length(snapshot$graphql) != length(guard$tokens) ||
      anyNA(snapshot$core) || anyNA(snapshot$graphql) ||
      any(!is.finite(snapshot$core)) || any(!is.finite(snapshot$graphql))) {
    stop(benchmark_quota_failure("quota_probe_failure"))
  }
  threshold_core <- if (initial) guard$minimum_core else guard$core_reserve
  threshold_graphql <- if (initial) {
    guard$minimum_graphql
  } else {
    guard$graphql_reserve +
      if (preserve_graphql_headroom) guard$graphql_request_headroom else 0
  }
  if (any(snapshot$core < threshold_core) ||
      any(snapshot$graphql < threshold_graphql) ||
      (preserve_graphql_headroom &&
       (any(snapshot$core <= threshold_core) ||
        any(snapshot$graphql <= threshold_graphql)))) {
    stop(benchmark_quota_failure("quota_reserve_reached", list(
      quota_core_remaining = min(snapshot$core),
      quota_graphql_remaining = min(snapshot$graphql),
      quota_core_required = threshold_core,
      quota_graphql_required = threshold_graphql
    )))
  }
  guard$core_remaining <- min(snapshot$core)
  guard$graphql_remaining <- min(snapshot$graphql)
  guard$rest_since_check <- 0L
  guard$graphql_since_check <- 0L
  invisible(guard)
}

benchmark_refresh_quota <- function(
  guard,
  request,
  initial = FALSE,
  preserve_graphql_headroom = FALSE
) {
  snapshot <- benchmark_read_quota(guard$tokens, request)
  benchmark_record_quota_probe(guard, snapshot$probe_seconds)
  guard$probe_calls <- guard$probe_calls + snapshot$probe_calls
  benchmark_apply_quota_snapshot(
    guard, snapshot, initial, preserve_graphql_headroom
  )
}

benchmark_wait_for_quota <- function(
  tokens,
  request,
  minimum_core,
  minimum_graphql,
  max_wait_seconds,
  wait_state,
  now = function() as.numeric(Sys.time()),
  elapsed = function() unname(proc.time()[["elapsed"]]),
  sleep = Sys.sleep,
  job_started_elapsed = elapsed(),
  workflow_timeout_seconds = 21600,
  workflow_reserve_seconds = 3600,
  reset_grace_seconds = 5
) {
  if (!is.environment(wait_state) ||
      !is.numeric(max_wait_seconds) || length(max_wait_seconds) != 1L ||
      is.na(max_wait_seconds) || !is.finite(max_wait_seconds) ||
      max_wait_seconds <= 0 || max_wait_seconds != floor(max_wait_seconds) ||
      !is.numeric(minimum_core) || length(minimum_core) != 1L ||
      !is.finite(minimum_core) || minimum_core <= 0 ||
      !is.numeric(minimum_graphql) || length(minimum_graphql) != 1L ||
      !is.finite(minimum_graphql) || minimum_graphql <= 0 ||
      !is.numeric(workflow_timeout_seconds) ||
      length(workflow_timeout_seconds) != 1L ||
      !is.finite(workflow_timeout_seconds) ||
      !is.numeric(workflow_reserve_seconds) ||
      length(workflow_reserve_seconds) != 1L ||
      !is.finite(workflow_reserve_seconds) ||
      workflow_timeout_seconds <= workflow_reserve_seconds ||
      max_wait_seconds > workflow_timeout_seconds - workflow_reserve_seconds ||
      !is.numeric(reset_grace_seconds) || length(reset_grace_seconds) != 1L ||
      !is.finite(reset_grace_seconds) || reset_grace_seconds < 0) {
    stop("Invalid bounded quota-wait configuration.", call. = FALSE)
  }
  if (is.null(wait_state$waited_seconds)) wait_state$waited_seconds <- 0
  if (is.null(wait_state$probe_calls)) wait_state$probe_calls <- 0L
  if (is.null(wait_state$probe_seconds)) wait_state$probe_seconds <- 0
  repeat {
    snapshot <- benchmark_read_quota(tokens, request)
    wait_state$probe_calls <- wait_state$probe_calls + snapshot$probe_calls
    wait_state$probe_seconds <- wait_state$probe_seconds + snapshot$probe_seconds
    core_low <- which(snapshot$core < minimum_core)
    graphql_low <- which(snapshot$graphql < minimum_graphql)
    if (!length(core_low) && !length(graphql_low)) {
      snapshot$probe_calls <- wait_state$probe_calls
      snapshot$probe_seconds <- wait_state$probe_seconds
      return(snapshot)
    }
    if ((length(core_low) &&
         (anyNA(snapshot$core_limit[core_low]) ||
          any(snapshot$core_limit[core_low] < minimum_core))) ||
        (length(graphql_low) &&
         (anyNA(snapshot$graphql_limit[graphql_low]) ||
          any(snapshot$graphql_limit[graphql_low] < minimum_graphql)))) {
      stop("Current API quota cannot support the next benchmark pair.",
           call. = FALSE)
    }
    reset_times <- c(snapshot$core_reset[core_low],
                     snapshot$graphql_reset[graphql_low])
    if (!length(reset_times) || anyNA(reset_times) ||
        any(!is.finite(reset_times))) {
      stop("Unable to determine API quota reset; benchmark stopped.",
           call. = FALSE)
    }
    now_seconds <- as.numeric(now())
    elapsed_seconds <- as.numeric(elapsed()) - job_started_elapsed
    if (length(now_seconds) != 1L || is.na(now_seconds) ||
        !is.finite(now_seconds) || length(elapsed_seconds) != 1L ||
        is.na(elapsed_seconds) || !is.finite(elapsed_seconds)) {
      stop("Unable to determine bounded quota-wait time; benchmark stopped.",
           call. = FALSE)
    }
    delay <- max(
      1, reset_grace_seconds,
      ceiling(max(reset_times) + reset_grace_seconds - now_seconds)
    )
    if (wait_state$waited_seconds + delay > max_wait_seconds) {
      stop("Benchmark quota-wait cap would be exceeded; pair not started.",
           call. = FALSE)
    }
    if (elapsed_seconds + delay + workflow_reserve_seconds >
        workflow_timeout_seconds) {
      stop("Quota wait would leave insufficient time before the workflow timeout.",
           call. = FALSE)
    }
    cat(sprintf(
      "Quota is below the next-pair requirement; waiting %d seconds (bounded quota wait).\n",
      delay
    ))
    tryCatch(sleep(delay), error = function(err) {
      stop("Quota wait failed; benchmark stopped before the next pair.",
           call. = FALSE)
    })
    wait_state$waited_seconds <- wait_state$waited_seconds + delay
  }
}

benchmark_required_pair_quota <- function(
  state,
  core_floor = 4500,
  graphql_floor = 1000,
  core_reserve = 1000,
  graphql_reserve = 250,
  graphql_request_headroom = 500
) {
  minimum_core <- core_floor
  minimum_graphql <- graphql_floor
  if (length(state$rows)) {
    rows <- do.call(rbind, state$rows)
    if (!all(c("pair", "all_gh_calls", "graphql_cost") %in% names(rows)) ||
        anyNA(rows$all_gh_calls) || anyNA(rows$graphql_cost) ||
        any(!is.finite(rows$all_gh_calls)) ||
        any(!is.finite(rows$graphql_cost)) ||
        any(rows$all_gh_calls < 0) || any(rows$graphql_cost < 0)) {
      stop("Unable to estimate quota for the next benchmark pair.",
           call. = FALSE)
    }
    core_cost <- tapply(rows$all_gh_calls, rows$pair, sum)
    graphql_cost <- tapply(rows$graphql_cost, rows$pair, sum)
    minimum_core <- max(minimum_core, max(core_cost) + core_reserve)
    minimum_graphql <- max(
      minimum_graphql,
      max(graphql_cost) + graphql_reserve + graphql_request_headroom
    )
  }
  list(minimum_core = minimum_core, minimum_graphql = minimum_graphql)
}

benchmark_quota_wait_settings <- function(
  enabled = Sys.getenv("GH_DASH_BENCHMARK_WAIT_FOR_QUOTA", unset = "false"),
  max_wait_seconds = Sys.getenv("GH_DASH_BENCHMARK_MAX_QUOTA_WAIT_SECONDS"),
  maximum_allowed_seconds = 18000
) {
  enabled <- tolower(trimws(enabled))
  if (length(enabled) != 1L || is.na(enabled) ||
      !enabled %in% c("true", "false", "1", "0")) {
    stop("GH_DASH_BENCHMARK_WAIT_FOR_QUOTA must be true or false.",
         call. = FALSE)
  }
  enabled <- enabled %in% c("true", "1")
  if (!enabled) return(list(enabled = FALSE, max_wait_seconds = 0))
  cap <- suppressWarnings(as.numeric(max_wait_seconds))
  if (length(cap) != 1L || is.na(cap) || !is.finite(cap) ||
      cap < 1 || cap > maximum_allowed_seconds || cap != floor(cap)) {
    stop(paste(
      "Set GH_DASH_BENCHMARK_MAX_QUOTA_WAIT_SECONDS to an integer from 1 to",
      format(maximum_allowed_seconds, scientific = FALSE), "."
    ), call. = FALSE)
  }
  list(enabled = TRUE, max_wait_seconds = cap)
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
  graphql_check_every = 5L,
  initial_quota = NULL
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
  if (is.null(initial_quota)) {
    benchmark_refresh_quota(guard, request, initial = TRUE)
  } else {
    guard$probe_calls <- if (is.null(initial_quota$probe_calls)) 0L else
      initial_quota$probe_calls
    guard$probe_seconds <- if (is.null(initial_quota$probe_seconds)) 0 else
      initial_quota$probe_seconds
    benchmark_apply_quota_snapshot(guard, initial_quota, initial = TRUE)
  }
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
    stop(benchmark_quota_failure("quota_reserve_reached", list(
      quota_core_remaining = guard$core_remaining,
      quota_graphql_remaining = guard$graphql_remaining,
      quota_core_required = guard$core_reserve,
      quota_graphql_required = if (is_graphql) {
        guard$graphql_reserve + guard$graphql_request_headroom
      } else {
        guard$graphql_reserve
      }
    )))
  }
  guard$core_remaining <- guard$core_remaining - 1
  guard$rest_since_check <- guard$rest_since_check + 1L
  if (is_graphql) {
    guard$graphql_remaining <- guard$graphql_remaining - 1
    guard$graphql_since_check <- guard$graphql_since_check + 1L
  }
  invisible(NULL)
}

benchmark_http_status <- function(err) {
  error_classes <- class(err)
  class_status <- regmatches(
    error_classes,
    regexpr("(?<=^http_error_)[0-9]{3}$", error_classes, perl = TRUE)
  )
  class_status <- class_status[nzchar(class_status)]
  if (length(class_status)) return(suppressWarnings(as.integer(class_status[[1L]])))
  for (status in c(401L, 403L, 404L)) {
    if (inherits(err, c("gh_error", "github_error")) &&
        gh.dash:::has_status_code(err, status)) {
      return(status)
    }
  }
  NA_integer_
}

benchmark_snapshot_category <- function(err) {
  quota_category <- benchmark_quota_failure_category(err)
  if (!is.null(quota_category)) return(quota_category)
  snapshot_category <- err$category
  if (inherits(err, "benchmark_snapshot_error") &&
      is.character(snapshot_category) && length(snapshot_category) == 1L &&
      snapshot_category %in% c(
        "quota_reserve_reached", "quota_probe_failure",
        "graphql_cost_unavailable", "quota_guard_failure"
      )) {
    return(snapshot_category)
  }
  message <- conditionMessage(err)
  if (grepl("Unrecognized API credential route", message, fixed = TRUE)) {
    return("unrecognized_token_route")
  }
  status <- benchmark_http_status(err)
  if (!is.na(status) && status %in% c(401L, 403L, 404L)) {
    return(switch(
      as.character(status),
      "401" = "http_401",
      "403" = "http_403",
      "404" = "http_404"
    ))
  }
  if (!is.na(status)) return("other_http_network")
  if (grepl("^(Unable to verify API quota|API quota safety reserve|GraphQL quota)",
            message)) {
    return("quota_guard_failure")
  }
  "other_http_network"
}

benchmark_snapshot_condition <- function(category) {
  category <- if (category %in% c(
    "http_401", "http_403", "http_404", "unrecognized_token_route",
    "quota_reserve_reached", "quota_probe_failure",
    "graphql_cost_unavailable", "quota_guard_failure", "other_http_network"
  )) category else "other_http_network"
  status <- switch(category, http_401 = 401L, http_403 = 403L,
                   http_404 = 404L, NA_integer_)
  classes <- if (!is.na(status)) {
    c(paste0("http_error_", status), "error", "condition")
  } else {
    c("benchmark_snapshot_error", "error", "condition")
  }
  structure(
    list(message = paste("Benchmark snapshot category:", category),
         call = NULL, category = category),
    class = classes
  )
}

benchmark_endpoint_category <- function(endpoint) {
  if (!is.character(endpoint) || length(endpoint) != 1L || is.na(endpoint)) {
    return("other_api")
  }
  if (identical(endpoint, "POST /graphql")) return("graphql")
  if (identical(endpoint, "GET /rate_limit")) return("rate_limit_probe")
  if (identical(
    endpoint,
    "GET /repos/{owner}/{repo}/compare/{base}...{head}"
  )) return("branch_comparison")
  if (grepl(
    "(^|/)repos/[^/]+/[^/]+/releases/assets/[^/?]+(?:\\?[^ ]*)?$",
    endpoint, perl = TRUE
  )) return("release_asset_download")
  if (identical(endpoint, "GET /repos/{owner}/{repo}")) {
    return("repository_metadata")
  }
  if (identical(endpoint, "GET /repos/{owner}/{repo}/releases")) {
    return("releases")
  }
  if (identical(endpoint, "GET /repos/{owner}/{repo}/milestones")) {
    return("milestones")
  }
  if (identical(endpoint, "GET /repos/{owner}/{repo}/pulls")) {
    return("open_pull_requests")
  }
  if (identical(
    endpoint,
    "GET /repos/{owner}/{repo}/pulls/{pull_number}/reviews"
  )) return("pull_request_reviews")
  if (identical(endpoint, "GET /repos/{owner}/{repo}/git/trees/{ref}")) {
    return("repository_tree")
  }
  if (identical(endpoint, "GET /repos/{owner}/{repo}/contents/{path}")) {
    return("repository_contents")
  }
  "other_api"
}

benchmark_expected_404_endpoint <- function(endpoint) {
  benchmark_endpoint_category(endpoint) %in% c(
    "branch_comparison", "release_asset_download"
  )
}

benchmark_record_snapshot_category <- function(metrics, category) {
  allowed <- c(
    "http_401", "http_403", "http_404", "unrecognized_token_route",
    "quota_reserve_reached", "quota_probe_failure",
    "graphql_cost_unavailable", "quota_guard_failure", "other_http_network"
  )
  if (!category %in% allowed) category <- "other_http_network"
  metrics$snapshot_failure_categories <- unique(c(
    metrics$snapshot_failure_categories, category
  ))
  invisible(NULL)
}

benchmark_record_api_failure_category <- function(metrics, category) {
  allowed <- c(
    "http_401", "http_403", "http_404", "unrecognized_token_route",
    "quota_reserve_reached", "quota_probe_failure",
    "graphql_cost_unavailable", "quota_guard_failure",
    "other_http_network", "api_rate_limit", "api_response_error"
  )
  if (!category %in% allowed) category <- "api_response_error"
  metrics$failure_categories <- unique(c(metrics$failure_categories, category))
  invisible(NULL)
}

benchmark_render_failure_category <- function(api_metrics, review_metrics) {
  categories <- unique(c(api_metrics$failure_categories,
                         review_metrics$failure_categories))
  priority <- c(
    "http_401", "http_403", "http_404", "unrecognized_token_route",
    "quota_reserve_reached", "quota_probe_failure",
    "graphql_cost_unavailable", "quota_guard_failure",
    "api_rate_limit", "other_http_network", "api_response_error"
  )
  for (category in priority) {
    if (category %in% categories) return(category)
  }
  api_rate_limits <- if (is.null(api_metrics$rate_limits)) 0L else
    api_metrics$rate_limits
  review_rate_limits <- if (is.null(review_metrics$rate_limits)) 0L else
    review_metrics$rate_limits
  api_errors <- if (is.null(api_metrics$errors)) 0L else api_metrics$errors
  review_errors <- if (is.null(review_metrics$errors)) 0L else
    review_metrics$errors
  if (api_rate_limits > 0L || review_rate_limits > 0L) {
    return("api_rate_limit")
  }
  if (api_errors > 0L || review_errors > 0L) {
    return("api_response_error")
  }
  "report_render_failure"
}

benchmark_capture_report_render <- function(render, output_path) {
  failed <- FALSE
  messages <- tryCatch(
    capture.output(
      withCallingHandlers(
        tryCatch(render(), error = function(err) {
          failed <<- TRUE
          NULL
        }),
        warning = function(warning) invokeRestart("muffleWarning")
      ),
      type = "message"
    ),
    error = function(err) {
      failed <<- TRUE
      character(0)
    }
  )
  list(
    messages = messages,
    failed = failed,
    output_exists = file.exists(output_path)
  )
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
    quota_error <- tryCatch(
      benchmark_quota_before_request(budget, request, endpoint, list(...)),
      error = identity
    )
    if (inherits(quota_error, "error")) {
      metrics$errors <- metrics$errors + 1L
      quota_category <- benchmark_quota_failure_category(quota_error)
      if (!is.null(quota_category)) {
        benchmark_record_quota_failure(
          metrics, quota_category, quota_error$observations
        )
      }
      if (isTRUE(metrics$snapshot_mode)) {
        category <- benchmark_snapshot_category(quota_error)
        benchmark_record_snapshot_category(metrics, category)
        benchmark_record_api_failure_category(metrics, category)
        stop(benchmark_snapshot_condition(category))
      }
      benchmark_record_api_failure_category(
        metrics, benchmark_snapshot_category(quota_error)
      )
      if (!is.null(quota_category)) {
        stop(quota_error)
      }
      stop(conditionMessage(quota_error), call. = FALSE)
    }
    metrics$calls <- metrics$calls + 1L
    result <- tryCatch(request(endpoint, ...), error = function(err) {
      if (grepl("rate.?limit|secondary rate", conditionMessage(err),
                ignore.case = TRUE)) {
        metrics$rate_limits <- if (is.null(metrics$rate_limits)) 1L else
          metrics$rate_limits + 1L
      }
      is_404 <- inherits(err, "http_error_404") ||
        (inherits(err, c("gh_error", "github_error")) && gh.dash:::has_status_code(err, 404))
      endpoint_category <- benchmark_endpoint_category(endpoint)
      if (isTRUE(metrics$snapshot_mode)) {
        metrics$errors <- metrics$errors + 1L
        category <- benchmark_snapshot_category(err)
        benchmark_record_snapshot_category(metrics, category)
        benchmark_record_api_failure_category(metrics, category)
        stop(benchmark_snapshot_condition(category))
      }
      if (is_404 && benchmark_expected_404_endpoint(endpoint)) {
        metrics$not_found <- metrics$not_found + 1L
        stop(err)
      }
      if (is_404) {
        metrics$failure_endpoint_category <- endpoint_category
      }
      metrics$errors <- metrics$errors + 1L
      benchmark_record_api_failure_category(
        metrics, benchmark_snapshot_category(err)
      )
      stop("Benchmark API request failed; incomplete report discarded.", call. = FALSE)
    })
    if (identical(endpoint, "POST /graphql") && length(result$errors)) {
      metrics$errors <- metrics$errors + 1L
      error_text <- paste(unlist(result$errors, use.names = FALSE), collapse = " ")
      if (grepl("rate.?limit|secondary rate", error_text, ignore.case = TRUE)) {
        metrics$rate_limits <- if (is.null(metrics$rate_limits)) 1L else
          metrics$rate_limits + 1L
        benchmark_record_api_failure_category(metrics, "api_rate_limit")
      } else {
        benchmark_record_api_failure_category(metrics, "api_response_error")
      }
      stop("Benchmark GraphQL response contained errors; incomplete report discarded.", call. = FALSE)
    }
    quota_status <- benchmark_quota_after_request(budget, endpoint, result)
    if (identical(quota_status, "cost_unavailable")) {
      tryCatch(
        benchmark_refresh_quota(
          budget, request, preserve_graphql_headroom = TRUE
        ),
        error = function(err) {
          metrics$errors <- metrics$errors + 1L
          category <- benchmark_quota_failure_category(err)
          if (is.null(category)) category <- "quota_guard_failure"
          observations <- if (inherits(err, "benchmark_quota_failure")) {
            err$observations
          } else {
            list()
          }
          benchmark_record_quota_failure(metrics, category, observations)
          stop(benchmark_quota_failure(category, observations))
        }
      )
      return(result)
    }
    if (identical(quota_status, "reserve_reached")) {
      metrics$errors <- metrics$errors + 1L
      benchmark_record_quota_failure(
        metrics, "quota_reserve_reached", list(
          quota_core_remaining = budget$core_remaining,
          quota_graphql_remaining = budget$graphql_remaining,
          quota_core_required = budget$core_reserve,
          quota_graphql_required = budget$graphql_reserve
        )
      )
      stop(benchmark_quota_failure("quota_reserve_reached", list(
        quota_core_remaining = budget$core_remaining,
        quota_graphql_remaining = budget$graphql_remaining,
        quota_core_required = budget$core_reserve,
        quota_graphql_required = budget$graphql_reserve
      )))
    }
    result
  }
}

guarded_pull_snapshot <- function(repos, token, fetch_pulls, request,
                                  days = 365L, route_token = NULL, budget = NULL) {
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- 0L
  metrics$rate_limits <- 0L
  metrics$snapshot_mode <- TRUE
  metrics$snapshot_failure_categories <- character()
  if (is.null(route_token)) route_token <- function(owner) token
  probe_seconds_before <- if (is.null(budget)) 0 else budget$probe_seconds
  probe_calls_before <- if (is.null(budget)) 0L else budget$probe_calls
  testthat::local_mocked_bindings(
    gh = checked_request(request, metrics, budget),
    .package = "gh"
  )
  pulls <- setNames(lapply(repos, function(slug) {
    parts <- gh.dash:::split_repo_slug(slug)
    tryCatch(
      suppressWarnings(fetch_pulls(
        parts$owner, parts$repo, route_token(parts$owner),
        Sys.Date() - as.integer(days)
      )),
      error = function(err) {
        benchmark_record_snapshot_category(
          metrics, benchmark_snapshot_category(err)
        )
        list()
      }
    )
  }), repos)
  categories <- metrics$snapshot_failure_categories
  if (metrics$errors > 0L || metrics$rate_limits > 0L || length(categories)) {
    if (!length(categories)) categories <- "other_http_network"
    stop(paste0(
      "Benchmark snapshot failed: ",
      paste(categories, collapse = ", "),
      "."
    ), call. = FALSE)
  }
  list(pulls = pulls, calls = metrics$calls, errors = metrics$errors,
       not_found = metrics$not_found, rate_limits = metrics$rate_limits,
       quota_probe_calls = if (is.null(budget)) 0L else
         budget$probe_calls - probe_calls_before,
       quota_probe_seconds = if (is.null(budget)) 0 else
         budget$probe_seconds - probe_seconds_before)
}
