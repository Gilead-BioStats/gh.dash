# Run from the gh.dash package root:
# Rscript tools/benchmark-pr-reviews.R <package-list.csv> <registry.csv> [pairs<=5] [results.csv] [--resume]
# Set GITHUB_PAT to the registry/default token. For an owner-specific repo token,
# also set GH_DASH_OWNER, GH_DASH_OWNER_TOKEN, and a non-secret
# GH_DASH_BENCHMARK_CREDENTIAL_SET_ID that remains stable across resumes.
# GH_DASH_BENCHMARK_WORKLOAD_REF must be the immutable commit for the 26-repo list.
# Only aggregate timings and request/cache counters are written to results.csv.

job_started_elapsed <- unname(proc.time()[["elapsed"]])
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L || length(args) > 5L) {
  stop("Usage: Rscript tools/benchmark-pr-reviews.R <package-list.csv> <registry.csv> [pairs<=5] [results.csv] [--resume]",
       call. = FALSE)
}
pkg_file <- normalizePath(args[[1]], mustWork = TRUE)
registry_file <- normalizePath(args[[2]], mustWork = TRUE)
pairs <- if (length(args) >= 3L) suppressWarnings(as.integer(args[[3]])) else 5L
if (length(pairs) != 1L || is.na(pairs) || pairs < 1L || pairs > 5L) {
  stop("The number of alternating pairs must be between one and five.",
       call. = FALSE)
}
results_arg <- if (length(args) >= 4L) args[[4]] else "benchmark-pr-results.csv"
resume <- length(args) == 5L && identical(args[[5]], "--resume")
if (length(args) == 5L && !resume) {
  stop("The only supported fifth argument is --resume.", call. = FALSE)
}
source("tools/benchmark-state.R", local = TRUE)
results_file <- benchmark_prepare_results_path(results_arg)
benchmark_recover_state(results_file)

pkgload::load_all(".", quiet = TRUE)
source("tools/benchmark-request-guard.R", local = TRUE)
options(gh_cache = FALSE)
token <- Sys.getenv("GITHUB_PAT")
owner <- trimws(Sys.getenv("GH_DASH_OWNER"))
owner_token <- Sys.getenv("GH_DASH_OWNER_TOKEN")
credential_set_id <- trimws(Sys.getenv("GH_DASH_BENCHMARK_CREDENTIAL_SET_ID"))
workload_revision <- trimws(Sys.getenv("GH_DASH_BENCHMARK_WORKLOAD_REF"))
if (!nzchar(token)) stop("GITHUB_PAT must be supplied through the environment.", call. = FALSE)
if (xor(nzchar(owner), nzchar(owner_token))) {
  stop("GH_DASH_OWNER and GH_DASH_OWNER_TOKEN must be supplied together.",
       call. = FALSE)
}
if (!nzchar(credential_set_id) ||
    !grepl("^[A-Za-z0-9._-]+$", credential_set_id)) {
  stop("Set GH_DASH_BENCHMARK_CREDENTIAL_SET_ID to a non-secret label.",
       call. = FALSE)
}
if (!grepl("^[[:xdigit:]]{40}$", workload_revision)) {
  stop("Set GH_DASH_BENCHMARK_WORKLOAD_REF to the pinned 40-character input commit SHA.",
       call. = FALSE)
}

repos <- trimws(read.csv(pkg_file, stringsAsFactors = FALSE)$repo)
gh.dash:::validate_repo_vector(repos)
if (length(repos) != 26L) {
  stop("Issue #54 requires the pinned historical 26-repository workload.",
       call. = FALSE)
}
owner_repo_count <- 0L
token_config <- list(default = token)
if (nzchar(owner)) {
  owner_repo_count <- sum(tolower(sub("/.*$", "", repos)) == tolower(owner))
  if (!owner_repo_count) {
    stop("GH_DASH_OWNER does not match a repository in the package list.",
         call. = FALSE)
  }
  token_config$owners <- setNames(owner_token, owner)
}

lookback_days <- suppressWarnings(as.integer(Sys.getenv(
  "GH_DASH_BENCHMARK_LOOKBACK_DAYS", unset = "365"
)))
if (length(lookback_days) != 1L || is.na(lookback_days) || lookback_days < 1L) {
  stop("GH_DASH_BENCHMARK_LOOKBACK_DAYS must be a positive integer.",
       call. = FALSE)
}
quota_wait_settings <- benchmark_quota_wait_settings()
quota_wait_enabled <- quota_wait_settings$enabled
quota_wait_cap <- quota_wait_settings$max_wait_seconds

revision <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE)
if (length(revision) != 1L || !grepl("^[[:xdigit:]]{40}$", revision)) {
  stop("Unable to record the gh.dash source revision.", call. = FALSE)
}
metadata <- list(
  package_list_sha256 = benchmark_file_hash(pkg_file),
  registry_sha256 = benchmark_file_hash(registry_file),
  revision = revision,
  os = unname(Sys.info()[["sysname"]]),
  r_version = R.version.string,
  gh_version = as.character(utils::packageVersion("gh")),
  rmarkdown_version = as.character(utils::packageVersion("rmarkdown")),
  repository_count = length(repos),
  owner = if (nzchar(owner)) tolower(owner) else "",
  owner_repository_count = owner_repo_count,
  lookback_days = lookback_days,
  pairs = pairs,
  credential_set_id = credential_set_id,
  workload_revision = workload_revision
)
metadata_signature <- benchmark_hash(metadata)
state <- benchmark_load_state(results_file, metadata_signature, resume)
if (!is.null(state) && state$completed_pairs >= pairs) {
  stop("The requested number of pairs is already complete.", call. = FALSE)
}

fetch_pulls <- gh.dash:::fetch_pull_requests_since
summarize_prs <- gh.dash::summarize_pr_activity_by_user
summarize_status <- gh.dash::summarize_github_repos
summarize_quality <- gh.dash:::summarize_repo_quality
request <- gh::gh

route_token <- function(owner_name) gh.dash:::repo_token(token_config, owner_name)
credential_tokens <- unique(vapply(repos, function(slug) {
  parts <- gh.dash:::split_repo_slug(slug)
  route_token(parts$owner)
}, character(1)))
quota_wait_state <- new.env(parent = emptyenv())
quota_wait_state$waited_seconds <- 0
quota_wait_state$probe_calls <- 0L
quota_wait_state$probe_seconds <- 0
wait_for_budget <- function(pair_index) {
  required <- benchmark_required_pair_quota(state)
  initial_quota <- NULL
  if (quota_wait_enabled && pair_index > 1L) {
    initial_quota <- benchmark_wait_for_quota(
      credential_tokens, request,
      minimum_core = required$minimum_core,
      minimum_graphql = required$minimum_graphql,
      max_wait_seconds = quota_wait_cap,
      wait_state = quota_wait_state,
      job_started_elapsed = job_started_elapsed
    )
  }
  benchmark_new_quota_guard(
    credential_tokens, request,
    minimum_core = required$minimum_core,
    minimum_graphql = required$minimum_graphql,
    core_reserve = 1000L, graphql_reserve = 250L,
    graphql_request_headroom = 500L,
    rest_check_every = 20L, graphql_check_every = 5L,
    initial_quota = initial_quota
  )
}

metric_value <- function(metrics, name, default = 0L) {
  value <- metrics[[name]]
  if (is.null(value)) default else value
}
metric_env <- function() {
  metrics <- new.env(parent = emptyenv())
  metrics$calls <- metrics$errors <- metrics$not_found <- metrics$rate_limits <- 0L
  metrics$reads <- metrics$hits <- metrics$misses <- metrics$writes <- 0L
  metrics
}
failure_metrics <- function(api_metrics, review_metrics, cache_metrics) {
  list(
    all_gh_calls = metric_value(api_metrics, "calls"),
    all_gh_errors = metric_value(api_metrics, "errors"),
    all_gh_rate_limits = metric_value(api_metrics, "rate_limits"),
    expected_404s = metric_value(api_metrics, "not_found"),
    review_calls = metric_value(review_metrics, "calls"),
    review_errors = metric_value(review_metrics, "errors"),
    review_rate_limits = metric_value(review_metrics, "rate_limits"),
    graphql_cost = if (isTRUE(api_metrics$graphql_cost_unavailable)) {
      NA_real_
    } else {
      metric_value(review_metrics, "graphql_cost")
    },
    cache_reads = metric_value(cache_metrics, "reads"),
    cache_hits = metric_value(cache_metrics, "hits"),
    cache_misses = metric_value(cache_metrics, "misses"),
    cache_writes = metric_value(cache_metrics, "writes"),
    quota_core_remaining = metric_value(api_metrics, "quota_core_remaining", NA_real_),
    quota_graphql_remaining = metric_value(
      api_metrics, "quota_graphql_remaining", NA_real_
    ),
    quota_core_required = metric_value(api_metrics, "quota_core_required", NA_real_),
    quota_graphql_required = metric_value(
      api_metrics, "quota_graphql_required", NA_real_
    ),
    quota_probe_http_status = metric_value(
      api_metrics, "quota_probe_http_status", NA_real_
    ),
    failure_endpoint_category = if (
      is.null(api_metrics$failure_endpoint_category)
    ) "" else api_metrics$failure_endpoint_category
  )
}

budget_state <- wait_for_budget(1L)
snapshot_started <- proc.time()[["elapsed"]]
snapshot <- guarded_pull_snapshot(
  repos, token_config, fetch_pulls, request, lookback_days, route_token,
  budget_state
)
frozen_pulls <- snapshot$pulls
snapshot_signature <- benchmark_hash(frozen_pulls)
snapshot_seconds <- proc.time()[["elapsed"]] - snapshot_started
if (is.null(state)) {
  run_id <- paste(
    format(Sys.time(), "%Y%m%dT%H%M%OS3Z", tz = "UTC"),
    Sys.getpid(), sep = "-"
  )
  state <- benchmark_new_state(metadata_signature, snapshot_signature, run_id)
  benchmark_save_state(state, results_file)
} else if (!identical(state$snapshot_signature, snapshot_signature)) {
  benchmark_assert_snapshot(state, snapshot_signature)
}
cat(sprintf("Snapshot: %d repositories, %d PRs, %d API calls, %.3f seconds\n",
            length(repos), sum(lengths(frozen_pulls)),
            snapshot$calls, snapshot_seconds))
cat(R.version.string, "\n")
cat("gh", metadata$gh_version, "rmarkdown", metadata$rmarkdown_version, "\n")
cat(sprintf("Source revision: %s; workload repositories: %d; lookback: %d days\n",
            revision, length(repos), lookback_days))
cat(sprintf("Owner-specific routing configured for %d repositories.\n",
            owner_repo_count))

cache_dir <- function(pair) {
  file.path(".benchmark-output", state$run_id, paste0("pair-", pair), "review-cache")
}
expected_paths <- function(pair) benchmark_expected_cache_paths(
  frozen_pulls, cache_dir(pair)
)

measure <- function(method, scenario, pair) {
  metrics <- metric_env()
  api_metrics <- metric_env()
  pr_metrics <- metric_env()
  phase_metrics <- new.env(parent = emptyenv())
  phase_metrics$current <- NULL
  phase_metrics$quota_probe_seconds <- setNames(
    rep(0, 4L),
    c("release prefetch", "repository status", "PR activity", "quality")
  )
  budget_probe_start <- budget_state$probe_seconds
  budget_probe_calls_start <- budget_state$probe_calls
  old <- options(
    gh.dash.pr_metrics = pr_metrics,
    gh.dash.benchmark_phase_metrics = phase_metrics
  )
  on.exit(options(old), add = TRUE)
  captured <- new.env(parent = emptyenv())
  cache <- cache_dir(pair)
  expected <- expected_paths(pair)

  original_read_cache <- gh.dash:::read_pr_review_cache
  original_write_cache <- gh.dash:::write_pr_review_cache
  testthat::local_mocked_bindings(
    gh = checked_request(request, api_metrics, budget_state),
    .package = "gh"
  )
  testthat::local_mocked_bindings(
    fetch_pull_requests_since = function(owner, repo, token, since_date) {
      fetch_pulls(owner, repo, token, since_date)
      frozen_pulls[[paste(owner, repo, sep = "/")]]
    },
    summarize_pr_activity_by_user = function(repos, token, days, review_method) {
      started <- proc.time()[["elapsed"]]
      captured$prs <- summarize_prs(
        repos, token = token_config, days = days, use_cache = TRUE,
        cache_dir = cache, review_method = review_method
      )
      captured$pr_seconds <- proc.time()[["elapsed"]] - started
      captured$prs
    },
    summarize_github_repos = function(...) {
      started <- proc.time()[["elapsed"]]
      captured$status <- summarize_status(...)
      captured$status_seconds <- proc.time()[["elapsed"]] - started
      captured$status
    },
    summarize_repo_quality = function(...) {
      started <- proc.time()[["elapsed"]]
      captured$quality <- summarize_quality(...)
      captured$quality_seconds <- proc.time()[["elapsed"]] - started
      captured$quality
    },
    read_pr_review_cache = function(path) {
      metrics$reads <- metrics$reads + 1L
      cached <- original_read_cache(path)
      if (is.null(cached)) {
        metrics$misses <- metrics$misses + 1L
      } else {
        metrics$hits <- metrics$hits + 1L
      }
      cached
    },
    write_pr_review_cache = function(path, reviews) {
      metrics$writes <- metrics$writes + 1L
      original_write_cache(path, reviews)
    },
    .package = "gh.dash"
  )

  output_dir <- file.path(
    ".benchmark-output", state$run_id, paste0("pair-", pair),
    paste0(scenario, "-", method)
  )
  if (dir.exists(output_dir)) unlink(output_dir, recursive = TRUE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) {
    benchmark_abort(
      "benchmark_setup_failure",
      failure_metrics(api_metrics, pr_metrics, metrics)
    )
  }
  render_started <- proc.time()[["elapsed"]]
  render_result <- benchmark_capture_report_render(
    function() rmarkdown::render(
      system.file("report", "package_status_report.Rmd", package = "gh.dash"),
      output_dir = output_dir, output_file = "index.html", quiet = TRUE,
      intermediates_dir = output_dir,
      params = list(token = token_config, packageList = repos,
                    title = "Benchmark", repo = "benchmark",
                    qualification_registry_url = registry_file,
                    pr_activity_days = lookback_days,
                    pr_review_method = method),
      envir = new.env()
    ),
    output_path = file.path(output_dir, "index.html")
  )
  messages <- render_result$messages
  unlink(output_dir, recursive = TRUE)
  if (render_result$failed || !render_result$output_exists) {
    benchmark_abort(
      benchmark_render_failure_category(api_metrics, pr_metrics),
      failure_metrics(api_metrics, pr_metrics, metrics)
    )
  }
  if (api_metrics$errors > 0L || pr_metrics$errors > 0L ||
      api_metrics$rate_limits > 0L || pr_metrics$rate_limits > 0L) {
    benchmark_abort(
      benchmark_render_failure_category(api_metrics, pr_metrics),
      failure_metrics(api_metrics, pr_metrics, metrics)
    )
  }
  phases <- tryCatch(
    benchmark_parse_phase_metrics(messages),
    error = function(err) {
      benchmark_abort(
        "phase_metrics_failure",
        failure_metrics(api_metrics, pr_metrics, metrics)
      )
    }
  )
  quota_probe_seconds <- budget_state$probe_seconds - budget_probe_start
  quota_probe_calls <- budget_state$probe_calls - budget_probe_calls_start
  adjusted_phase <- function(name, elapsed) {
    max(0, elapsed - phase_metrics$quota_probe_seconds[[name]])
  }
  cache_error <- tryCatch({
    benchmark_validate_cache_metrics(
      method, scenario, as.list(metrics), length(expected)
    )
    NULL
  }, error = identity)
  if (!is.null(cache_error)) {
    benchmark_abort(
      "cache_state_failure",
      failure_metrics(api_metrics, pr_metrics, metrics)
    )
  }
  if (identical(method, "rest")) {
    missing_cache <- expected[!file.exists(expected)]
    if (length(missing_cache)) {
      benchmark_abort(
        "cache_state_failure",
        failure_metrics(api_metrics, pr_metrics, metrics)
      )
    }
  }
  list(
    row = data.frame(
      run_id = state$run_id, pair = as.integer(pair),
      cache_condition = scenario, method = method, status = "completed",
      render_seconds = max(0, proc.time()[["elapsed"]] - render_started -
                             quota_probe_seconds),
      release_prefetch_seconds = adjusted_phase(
        "release prefetch", as.numeric(phases[["release prefetch"]])
      ),
      status_seconds = adjusted_phase("repository status", captured$status_seconds),
      pr_seconds = adjusted_phase("PR activity", captured$pr_seconds),
      quality_seconds = adjusted_phase("quality", captured$quality_seconds),
      all_gh_calls = api_metrics$calls,
      all_gh_errors = api_metrics$errors,
      all_gh_rate_limits = api_metrics$rate_limits,
      expected_404s = api_metrics$not_found,
      review_calls = metric_value(pr_metrics, "calls"),
      review_errors = metric_value(pr_metrics, "errors"),
      review_rate_limits = metric_value(pr_metrics, "rate_limits"),
      graphql_cost = metric_value(pr_metrics, "graphql_cost"),
      snapshot_gh_calls = snapshot$calls,
      snapshot_seconds = snapshot_seconds,
      cache_entries_expected = length(expected),
      cache_reads = metrics$reads, cache_hits = metrics$hits,
      cache_misses = metrics$misses, cache_writes = metrics$writes,
      repository_count = length(repos),
      pull_request_count = sum(lengths(frozen_pulls)),
      lookback_days = lookback_days, owner_token_repository_count = owner_repo_count,
      source_revision = revision, os = metadata$os,
      r_version = metadata$r_version, gh_version = metadata$gh_version,
      rmarkdown_version = metadata$rmarkdown_version,
      workload_revision = workload_revision,
      snapshot_quota_probe_calls = snapshot$quota_probe_calls,
      snapshot_quota_probe_seconds = snapshot$quota_probe_seconds,
      quota_probe_calls = quota_probe_calls,
      quota_probe_seconds = quota_probe_seconds,
      equal_prs = NA, equal_status = NA, equal_quality = NA,
      same_cache_state_prs = NA, same_cache_state_status = NA,
      same_cache_state_quality = NA, all_outputs_equal = NA,
      stringsAsFactors = FALSE
    ),
    prs = captured$prs, status = captured$status, quality = captured$quality
  )
}

compare_outputs <- function(left, right) {
  list(
    prs = identical(left$prs, right$prs),
    status = identical(left$status, right$status),
    quality = identical(left$quality, right$quality)
  )
}

safe_measure <- function(method, scenario, pair) {
  tryCatch(
    measure(method, scenario, pair),
    error = function(err) {
      category <- benchmark_condition_failure_category(err)
      safe_metrics <- if (inherits(err, "benchmark_failure")) err$metrics else list()
      state <<- benchmark_mark_failed(
        state, pair, scenario, method, results_file,
        failure_category = category, metrics = safe_metrics
      )
      stop(paste0("Benchmark stopped; failure category: ", category, "."),
           call. = FALSE)
    }
  )
}

run_pair <- function(pair_index) {
  pair_output <- file.path(
    ".benchmark-output", state$run_id, paste0("pair-", pair_index)
  )
  if (dir.exists(pair_output)) unlink(pair_output, recursive = TRUE)
  on.exit(unlink(pair_output, recursive = TRUE), add = TRUE)
  pair_cache <- cache_dir(pair_index)
  dir.create(pair_cache, recursive = TRUE, showWarnings = FALSE)

  cold_order <- if (pair_index %% 2L) c("rest", "graphql") else c("graphql", "rest")
  warm_order <- rev(cold_order)
  cold <- list()
  for (method in cold_order) {
    cold[[method]] <- safe_measure(method, "cold", pair_index)
  }
  cached_paths <- expected_paths(pair_index)
  if (length(cached_paths) &&
      (any(!file.exists(cached_paths)))) {
    state <<- benchmark_mark_failed(
      state, pair_index, "warm", "rest", results_file,
      failure_category = "cache_state_failure"
    )
    stop("Benchmark stopped; failure category: cache_state_failure.",
         call. = FALSE)
  }

  warm <- list()
  for (method in warm_order) {
    warm[[method]] <- safe_measure(method, "warm", pair_index)
  }
  cold_equal <- compare_outputs(cold$rest, cold$graphql)
  warm_equal <- compare_outputs(warm$rest, warm$graphql)
  rest_cache_equal <- compare_outputs(cold$rest, warm$rest)
  graphql_cache_equal <- compare_outputs(cold$graphql, warm$graphql)
  pair_rows <- do.call(rbind, lapply(c("cold", "warm"), function(condition) {
    results <- if (condition == "cold") cold else warm
    equality <- if (condition == "cold") cold_equal else warm_equal
    do.call(rbind, lapply(c("rest", "graphql"), function(method) {
      row <- results[[method]]$row
      row$equal_prs <- equality$prs
      row$equal_status <- equality$status
      row$equal_quality <- equality$quality
      cross_cache <- if (method == "rest") rest_cache_equal else graphql_cache_equal
      row$same_cache_state_prs <- cross_cache$prs
      row$same_cache_state_status <- cross_cache$status
      row$same_cache_state_quality <- cross_cache$quality
      row$all_outputs_equal <- all(
        equality$prs, equality$status, equality$quality,
        cross_cache$prs, cross_cache$status, cross_cache$quality
      )
      row
    }))
  }))
  pair_valid <- all(pair_rows$all_outputs_equal) &&
    !any(pair_rows$all_gh_errors > 0L) &&
    !any(pair_rows$all_gh_rate_limits > 0L) &&
    !any(pair_rows$review_errors > 0L) &&
    !any(pair_rows$review_rate_limits > 0L)
  if (!pair_valid) {
    state <<- benchmark_fail_pair(
      state, pair_rows, pair_index, results_file,
      failure_category = "output_equivalence_failure"
    )
    stop("Benchmark stopped; failure category: output_equivalence_failure.",
         call. = FALSE)
  }
  state <<- benchmark_save_pair(state, pair_rows, pair_index, results_file)
  print(pair_rows[, c("pair", "cache_condition", "method", "render_seconds",
                      "pr_seconds", "all_gh_calls", "review_calls",
                      "cache_hits", "cache_misses", "all_outputs_equal")],
        row.names = FALSE)
}

for (pair_index in seq.int(state$completed_pairs + 1L, pairs)) {
  budget_state <- wait_for_budget(pair_index)
  run_pair(pair_index)
}

state <- benchmark_finish_state(state, results_file)
measurements <- do.call(rbind, state$rows)
cat("Medians by cache condition (seconds):\n")
for (condition in c("cold", "warm")) {
  subset <- measurements[measurements$cache_condition == condition, , drop = FALSE]
  medians <- stats::aggregate(
    cbind(render_seconds, release_prefetch_seconds, status_seconds,
          pr_seconds, quality_seconds) ~ method,
    subset, stats::median
  )
  print(medians, row.names = FALSE)
  if (all(c("rest", "graphql") %in% medians$method)) {
    rest <- medians[medians$method == "rest", , drop = FALSE]
    graphql <- medians[medians$method == "graphql", , drop = FALSE]
    improvement <- (rest$render_seconds - graphql$render_seconds) /
      rest$render_seconds
    cat(sprintf("%s median render improvement: %.1f%% (%.1fs)\n",
                condition, 100 * improvement,
                rest$render_seconds - graphql$render_seconds))
  }
}
if (state$completed_pairs < 5L) {
  cat("Decision: incomplete; five valid alternating pairs are required for acceptance.\n")
} else {
  decision <- list()
  for (condition in c("cold", "warm")) {
    subset <- measurements[measurements$cache_condition == condition, , drop = FALSE]
    medians <- stats::aggregate(
      cbind(render_seconds, release_prefetch_seconds, status_seconds,
            quality_seconds) ~ method,
      subset, stats::median
    )
    rest <- medians[medians$method == "rest", , drop = FALSE]
    graphql <- medians[medians$method == "graphql", , drop = FALSE]
    timing_pass <- rest$render_seconds - graphql$render_seconds >= 30 &&
      (rest$render_seconds - graphql$render_seconds) / rest$render_seconds >= 0.10
    phases <- c("release_prefetch_seconds", "status_seconds", "quality_seconds")
    regressions <- vapply(phases, function(phase) {
      baseline <- rest[[phase]]
      candidate <- graphql[[phase]]
      if (baseline == 0) candidate > 0 else
        (candidate - baseline) / baseline > 0.05
    }, logical(1))
    decision[[condition]] <- timing_pass && !any(regressions)
    cat(sprintf(
      "%s acceptance thresholds: render improvement >=10%% and >=30s: %s; other critical phases regress <=5%%: %s\n",
      condition, timing_pass, !any(regressions)
    ))
  }
  reliability_pass <- all(measurements$all_outputs_equal) &&
    all(measurements$all_gh_errors == 0L) &&
    all(measurements$all_gh_rate_limits == 0L) &&
    all(measurements$review_errors == 0L) &&
    all(measurements$review_rate_limits == 0L)
  acceptance_pass <- all(unlist(decision)) && reliability_pass
  cat(sprintf("Decision: %s\n",
              if (acceptance_pass) "timing and equivalence checks passed" else
                "acceptance criteria not met"))
}
