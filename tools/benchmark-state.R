benchmark_hash <- function(x) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("The digest package is required for benchmark resume validation.", call. = FALSE)
  }
  digest::digest(x, algo = "sha256", serialize = TRUE)
}

benchmark_file_hash <- function(path) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("The digest package is required for benchmark resume validation.", call. = FALSE)
  }
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

benchmark_state_path <- function(results_path) {
  file.path(dirname(results_path), paste0(".", basename(results_path), ".state.rds"))
}

benchmark_prepare_results_path <- function(results_path) {
  parent <- dirname(results_path)
  if (!dir.exists(parent)) {
    dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(parent)) {
    stop("Unable to create the benchmark results directory.", call. = FALSE)
  }
  file.path(normalizePath(parent, mustWork = TRUE), basename(results_path))
}

benchmark_load_state <- function(results_path, metadata_signature, resume) {
  state_path <- benchmark_state_path(results_path)
  if (!isTRUE(resume)) {
    if (file.exists(results_path) || file.exists(state_path)) {
      stop("Benchmark results already exist; choose a new output path or pass --resume.",
           call. = FALSE)
    }
    return(NULL)
  }

  if (!file.exists(state_path)) {
    stop("Cannot resume: benchmark checkpoint is missing.", call. = FALSE)
  }
  state <- readRDS(state_path)
  if (!identical(state$version, 1L) ||
      !identical(state$metadata_signature, metadata_signature)) {
    stop("Cannot resume: benchmark inputs, revision, or run settings changed.",
         call. = FALSE)
  }
  if (!identical(state$status, "running")) {
    stop("Cannot resume a benchmark that is already complete or failed.", call. = FALSE)
  }
  benchmark_write_results(state, results_path)
  state
}

benchmark_assert_snapshot <- function(state, snapshot_signature) {
  if (!identical(state$snapshot_signature, snapshot_signature)) {
    stop("Cannot resume: the PR listing snapshot changed; start a new benchmark output.",
         call. = FALSE)
  }
  invisible(TRUE)
}

benchmark_new_state <- function(metadata_signature, snapshot_signature, run_id) {
  list(
    version = 1L,
    metadata_signature = metadata_signature,
    snapshot_signature = snapshot_signature,
    run_id = run_id,
    status = "running",
    completed_pairs = 0L,
    rows = list()
  )
}

benchmark_save_state <- function(state, results_path) {
  state_path <- benchmark_state_path(results_path)
  backup_path <- paste0(state_path, ".previous")
  dir.create(dirname(state_path), recursive = TRUE, showWarnings = FALSE)
  temp_path <- paste0(state_path, ".new")
  if (file.exists(temp_path)) unlink(temp_path)
  saveRDS(state, temp_path)

  if (file.exists(state_path)) {
    if (file.exists(backup_path)) unlink(backup_path)
    if (!file.rename(state_path, backup_path)) {
      unlink(temp_path)
      stop("Unable to preserve the previous benchmark checkpoint.", call. = FALSE)
    }
  }
  if (!file.rename(temp_path, state_path)) {
    if (file.exists(backup_path)) file.rename(backup_path, state_path)
    unlink(temp_path)
    stop("Unable to save the benchmark checkpoint.", call. = FALSE)
  }
  if (file.exists(backup_path)) unlink(backup_path)
  invisible(state_path)
}

benchmark_recover_state <- function(results_path) {
  state_path <- benchmark_state_path(results_path)
  backup_path <- paste0(state_path, ".previous")
  if (!file.exists(state_path) && file.exists(backup_path)) {
    if (!file.rename(backup_path, state_path)) {
      stop("Unable to recover the previous benchmark checkpoint.", call. = FALSE)
    }
  }
  invisible(NULL)
}

benchmark_write_results <- function(state, results_path) {
  dir.create(dirname(results_path), recursive = TRUE, showWarnings = FALSE)
  rows <- state$rows
  if (!length(rows)) {
    return(invisible(NULL))
  }
  columns <- unique(unlist(lapply(rows, names), use.names = FALSE))
  rows <- lapply(rows, function(row) {
    missing <- setdiff(columns, names(row))
    for (name in missing) row[[name]] <- NA
    row[columns]
  })
  results <- do.call(rbind, rows)
  allowed_columns <- c(
    "run_id", "pair", "cache_condition", "method", "status", "failure_category",
    "failure_endpoint_category",
    "render_seconds", "release_prefetch_seconds", "status_seconds", "pr_seconds",
    "quality_seconds", "all_gh_calls", "all_gh_errors", "all_gh_rate_limits",
    "expected_404s", "review_calls", "review_errors", "review_rate_limits",
    "graphql_cost", "snapshot_gh_calls", "snapshot_seconds",
    "snapshot_quota_probe_calls", "snapshot_quota_probe_seconds",
    "quota_probe_calls", "quota_probe_seconds",
    "quota_core_remaining", "quota_graphql_remaining",
    "quota_core_required", "quota_graphql_required",
    "quota_probe_http_status",
    "cache_entries_expected", "cache_reads", "cache_hits",
    "cache_misses", "cache_writes", "repository_count", "pull_request_count",
    "lookback_days", "owner_token_repository_count", "source_revision", "os",
    "r_version", "gh_version", "rmarkdown_version", "workload_revision",
    "equal_prs", "equal_status",
    "equal_quality", "same_cache_state_prs", "same_cache_state_status",
    "same_cache_state_quality", "all_outputs_equal"
  )
  if (length(setdiff(names(results), allowed_columns)) ||
      any(vapply(results, is.list, logical(1)))) {
    stop("Refusing to write non-aggregate benchmark fields.", call. = FALSE)
  }
  temp_path <- paste0(results_path, ".new")
  if (file.exists(temp_path)) unlink(temp_path)
  utils::write.csv(results, temp_path, row.names = FALSE)
  copied <- file.copy(temp_path, results_path, overwrite = TRUE)
  unlink(temp_path)
  if (!copied) stop("Unable to update benchmark results.", call. = FALSE)
  invisible(results_path)
}

benchmark_save_pair <- function(state, rows, pair, results_path) {
  if (!identical(as.integer(pair), state$completed_pairs + 1L)) {
    stop("Benchmark pairs must be checkpointed once and in order.", call. = FALSE)
  }
  if (!is.data.frame(rows) || !nrow(rows)) {
    stop("A completed pair must contain aggregate result rows.", call. = FALSE)
  }
  if (!all(c("method", "cache_condition", "status") %in% names(rows)) ||
      any(!rows$method %in% c("rest", "graphql")) ||
      any(!rows$cache_condition %in% c("cold", "warm")) ||
      any(rows$status != "completed")) {
    stop("A completed pair contains invalid result rows.", call. = FALSE)
  }
  state$rows[[length(state$rows) + 1L]] <- rows
  state$completed_pairs <- as.integer(pair)
  benchmark_save_state(state, results_path)
  benchmark_write_results(state, results_path)
  state
}

benchmark_fail_pair <- function(
  state,
  rows,
  pair,
  results_path,
  failure_category = "output_equivalence_failure"
) {
  if (!is.data.frame(rows) || !nrow(rows) ||
      !identical(as.integer(pair), state$completed_pairs + 1L)) {
    stop("A failed pair must be checkpointed once and in order.", call. = FALSE)
  }
  rows$status <- "failed"
  rows$failure_category <- benchmark_normalize_failure_category(failure_category)
  state$rows[[length(state$rows) + 1L]] <- rows
  state$completed_pairs <- as.integer(pair)
  state$status <- "failed"
  benchmark_save_state(state, results_path)
  benchmark_write_results(state, results_path)
  state
}

benchmark_finish_state <- function(state, results_path) {
  state$status <- "completed"
  benchmark_save_state(state, results_path)
  benchmark_write_results(state, results_path)
  state
}

benchmark_failure_category_values <- function() {
  c(
    "benchmark_setup_failure", "report_render_failure",
    "http_401", "http_403", "http_404", "other_http_network",
    "unrecognized_token_route", "quota_guard_failure",
    "quota_reserve_reached", "quota_probe_failure",
    "graphql_cost_unavailable", "api_rate_limit", "api_response_error",
    "cache_state_failure", "phase_metrics_failure",
    "output_equivalence_failure"
  )
}

benchmark_normalize_failure_category <- function(category) {
  if (is.character(category) && length(category) == 1L &&
      !is.na(category) &&
      category %in% benchmark_failure_category_values()) {
    category
  } else {
    "benchmark_setup_failure"
  }
}

benchmark_state_endpoint_category_values <- function() {
  c(
    "graphql", "rate_limit_probe", "branch_comparison",
    "release_asset_download", "repository_metadata", "releases",
    "milestones", "open_pull_requests", "pull_request_reviews",
    "repository_tree", "repository_contents", "other_api"
  )
}

benchmark_normalize_endpoint_category <- function(category) {
  if (is.character(category) && length(category) == 1L &&
      !is.na(category) &&
      category %in% benchmark_state_endpoint_category_values()) {
    category
  } else {
    ""
  }
}

benchmark_abort <- function(category, metrics = list()) {
  category <- benchmark_normalize_failure_category(category)
  if (!is.list(metrics)) metrics <- list()
  stop(structure(
    list(
      message = paste0("Benchmark failure category: ", category, "."),
      call = NULL,
      category = category,
      metrics = metrics
    ),
    class = c("benchmark_failure", "error", "condition")
  ))
}

benchmark_condition_failure_category <- function(
  err,
  fallback = "benchmark_setup_failure"
) {
  if (inherits(err, "benchmark_failure")) {
    return(benchmark_normalize_failure_category(err$category))
  }
  benchmark_normalize_failure_category(fallback)
}

benchmark_mark_failed <- function(
  state,
  pair,
  scenario,
  method,
  results_path,
  failure_category = "benchmark_setup_failure",
  metrics = list()
) {
  metric_names <- c(
    "all_gh_calls", "all_gh_errors", "all_gh_rate_limits", "expected_404s",
    "review_calls", "review_errors", "review_rate_limits", "graphql_cost",
    "cache_reads", "cache_hits", "cache_misses", "cache_writes",
    "quota_core_remaining", "quota_graphql_remaining",
    "quota_core_required", "quota_graphql_required",
    "quota_probe_http_status"
  )
  safe_metrics <- setNames(as.list(rep(NA_real_, length(metric_names))),
                           metric_names)
  if (is.list(metrics)) {
    for (name in intersect(names(metrics), metric_names)) {
      value <- metrics[[name]]
      if ((is.integer(value) || is.numeric(value)) && length(value) == 1L &&
          !is.na(value) && is.finite(value) && value >= 0) {
        safe_metrics[[name]] <- as.numeric(value)
      }
    }
  }
  failure <- data.frame(
    run_id = state$run_id,
    pair = as.integer(pair),
    cache_condition = scenario,
    method = method,
    status = "failed",
    failure_category = benchmark_normalize_failure_category(failure_category),
    failure_endpoint_category = benchmark_normalize_endpoint_category(
      if (is.list(metrics)) metrics$failure_endpoint_category else NULL
    ),
    as.data.frame(safe_metrics, stringsAsFactors = FALSE),
    stringsAsFactors = FALSE
  )
  state$rows[[length(state$rows) + 1L]] <- failure
  state$status <- "failed"
  benchmark_save_state(state, results_path)
  benchmark_write_results(state, results_path)
  state
}

benchmark_expected_cache_paths <- function(frozen_pulls, cache_dir) {
  paths <- unlist(lapply(names(frozen_pulls), function(slug) {
    parts <- gh.dash:::split_repo_slug(slug)
    pulls <- frozen_pulls[[slug]]
    unlist(lapply(pulls, function(pr) {
      number <- suppressWarnings(as.integer(pr$number))
      updated_at <- if (is.null(pr$updated_at)) "" else as.character(pr$updated_at)
      if (length(number) != 1L || is.na(number) ||
          length(updated_at) != 1L || is.na(updated_at) || !nzchar(updated_at)) {
        return(character(0))
      }
      gh.dash:::build_pr_review_cache_path(
        parts$owner, parts$repo, number, updated_at, cache_dir
      )
    }), use.names = FALSE)
  }), use.names = FALSE)
  unique(paths)
}

benchmark_validate_cache_metrics <- function(method, scenario, metrics, expected) {
  actual <- unlist(metrics[c("reads", "hits", "misses", "writes")], use.names = TRUE)
  if (identical(method, "graphql")) {
    valid <- all(actual == 0L)
  } else if (identical(scenario, "cold")) {
    valid <- identical(as.integer(actual[["reads"]]), as.integer(expected)) &&
      identical(as.integer(actual[["hits"]]), 0L) &&
      identical(as.integer(actual[["misses"]]), as.integer(expected)) &&
      identical(as.integer(actual[["writes"]]), as.integer(expected))
  } else {
    valid <- identical(as.integer(actual[["reads"]]), as.integer(expected)) &&
      identical(as.integer(actual[["hits"]]), as.integer(expected)) &&
      identical(as.integer(actual[["misses"]]), 0L) &&
      identical(as.integer(actual[["writes"]]), 0L)
  }
  if (!valid) {
    stop("Review cache state did not match the requested benchmark condition.",
         call. = FALSE)
  }
  invisible(TRUE)
}

benchmark_parse_phase_metrics <- function(lines) {
  expected <- c("release prefetch", "repository status", "PR activity", "quality")
  phase_lines <- grep("^Report phase ", lines, value = TRUE)
  matches <- regexec(
    "^Report phase (.+): ([0-9]+(?:\\.[0-9]+)?) seconds$",
    phase_lines, perl = TRUE
  )
  parsed <- regmatches(phase_lines, matches)
  if (!length(parsed) || any(lengths(parsed) != 3L)) {
    stop("Report phase timings were not captured; benchmark run is invalid.",
         call. = FALSE)
  }
  phase_names <- vapply(parsed, `[[`, character(1), 2L)
  phase_times <- as.numeric(vapply(parsed, `[[`, character(1), 3L))
  if (!setequal(phase_names, expected) || anyDuplicated(phase_names)) {
    stop("Required report phase timings are missing or duplicated.", call. = FALSE)
  }
  setNames(as.list(phase_times), phase_names)
}
