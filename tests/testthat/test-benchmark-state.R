state_file <- testthat::test_path("..", "..", "tools", "benchmark-state.R")

test_that("benchmark checkpoints resume only with matching metadata and snapshot", {
  source(state_file, local = TRUE)
  local({
    state_dir <- file.path(testthat::test_path("..", ".."),
                           paste0(".benchmark-state-test-", Sys.getpid()))
    unlink(state_dir, recursive = TRUE)
    dir.create(state_dir, recursive = TRUE)
    on.exit(unlink(state_dir, recursive = TRUE), add = TRUE)

    results <- file.path(state_dir, "aggregate.csv")
    state <- benchmark_new_state("settings-fingerprint", "snapshot-fingerprint", "run")
    rows <- data.frame(
      run_id = "run", pair = 1L, cache_condition = "cold", method = "rest",
      status = "completed", render_seconds = 12.5,
      stringsAsFactors = FALSE
    )
    state <- benchmark_save_pair(state, rows, 1L, results)

    unlink(results)
    resumed <- benchmark_load_state(results, "settings-fingerprint", TRUE)
    expect_equal(resumed$completed_pairs, 1L)
    expect_true(file.exists(results))
    expect_silent(benchmark_assert_snapshot(resumed, "snapshot-fingerprint"))
    expect_error(benchmark_assert_snapshot(resumed, "changed-snapshot"), "snapshot changed")
    expect_error(benchmark_load_state(results, "changed-settings", TRUE), "inputs")
    expect_error(benchmark_save_pair(resumed, rows, 1L, results), "in order")
    expect_false(any(grepl("snapshot-fingerprint", readLines(results), fixed = TRUE)))
  })
})

test_that("failed benchmark checkpoints cannot be resumed", {
  source(state_file, local = TRUE)
  local({
    state_dir <- file.path(testthat::test_path("..", ".."),
                           paste0(".benchmark-state-test-", Sys.getpid()))
    unlink(state_dir, recursive = TRUE)
    dir.create(state_dir, recursive = TRUE)
    on.exit(unlink(state_dir, recursive = TRUE), add = TRUE)

    results <- file.path(state_dir, "aggregate.csv")
    state <- benchmark_new_state("settings", "snapshot", "run")
    state <- benchmark_mark_failed(
      state, 1L, "cold", "rest", results,
      failure_category = "report_render_failure",
      metrics = list(
        all_gh_calls = 7L, quota_core_remaining = 912L,
        quota_probe_http_status = 403L,
        failure_endpoint_category = "repository_tree",
        secret_payload = "must not persist"
      )
    )
    failure <- utils::read.csv(results, stringsAsFactors = FALSE)
    expect_identical(failure$failure_category, "report_render_failure")
    expect_equal(failure$all_gh_calls, 7)
    expect_equal(failure$quota_core_remaining, 912)
    expect_equal(failure$quota_probe_http_status, 403)
    expect_identical(failure$failure_endpoint_category, "repository_tree")
    expect_false("secret_payload" %in% names(failure))
    expect_error(benchmark_load_state(results, "settings", TRUE),
                 "complete or failed")
    expect_identical(state$status, "failed")

    unsafe_results <- file.path(state_dir, "unsafe.csv")
    unsafe_state <- benchmark_new_state("settings", "snapshot", "run-2")
    benchmark_mark_failed(
      unsafe_state, 1L, "cold", "rest", unsafe_results,
      failure_category = "http_404",
      metrics = list(
        failure_endpoint_category =
          "https://api.github.com/repos/private/repo/contents/secret"
      )
    )
    unsafe_row <- utils::read.csv(unsafe_results, stringsAsFactors = FALSE)
    expect_true(is.na(unsafe_row$failure_endpoint_category))
    expect_false(any(grepl(
      "private|secret", readLines(unsafe_results), perl = TRUE
    )))
  })
})

test_that("benchmark CSV rejects non-aggregate fields", {
  source(state_file, local = TRUE)
  local({
    state_dir <- file.path(testthat::test_path("..", ".."),
                           paste0(".benchmark-state-test-", Sys.getpid()))
    unlink(state_dir, recursive = TRUE)
    dir.create(state_dir, recursive = TRUE)
    on.exit(unlink(state_dir, recursive = TRUE), add = TRUE)

    results <- file.path(state_dir, "aggregate.csv")
    state <- benchmark_new_state("settings", "snapshot", "run")
    rows <- data.frame(
      run_id = "run", pair = 1L, cache_condition = "cold", method = "rest",
      status = "completed", private_report_payload = "must-not-be-written",
      stringsAsFactors = FALSE
    )
    state$rows[[1L]] <- rows
    expect_error(benchmark_write_results(state, results), "non-aggregate")
    expect_false(file.exists(results))
  })
})

test_that("cold and warm cache checks require the expected read/write behavior", {
  source(state_file, local = TRUE)
  expect_silent(benchmark_validate_cache_metrics(
    "rest", "cold", list(reads = 3L, hits = 0L, misses = 3L, writes = 3L), 3L
  ))
  expect_silent(benchmark_validate_cache_metrics(
    "rest", "warm", list(reads = 3L, hits = 3L, misses = 0L, writes = 0L), 3L
  ))
  expect_silent(benchmark_validate_cache_metrics(
    "graphql", "warm", list(reads = 0L, hits = 0L, misses = 0L, writes = 0L), 3L
  ))
  expect_error(benchmark_validate_cache_metrics(
    "rest", "warm", list(reads = 3L, hits = 2L, misses = 1L, writes = 1L), 3L
  ), "cache state")
})

test_that("benchmark cache expectations omit PRs without cache keys", {
  source(state_file, local = TRUE)
  pulls <- list("org/repo" = list(
    list(number = 1L, updated_at = "2026-01-01T00:00:00Z"),
    list(number = 2L, updated_at = "")
  ))
  paths <- benchmark_expected_cache_paths(pulls, ".benchmark-test-cache")
  expect_length(paths, 1L)
  expect_match(paths[[1L]], "pr-1-")
})

test_that("benchmark results paths create missing parent directories", {
  source(state_file, local = TRUE)
  scratch <- file.path(getwd(), ".bench-scratch", "results-path-test")
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  path <- benchmark_prepare_results_path(
    file.path(scratch, "nested", "benchmark.csv")
  )
  expect_true(dir.exists(dirname(path)))
  expect_identical(basename(path), "benchmark.csv")
})

test_that("benchmark phase parser requires every report phase", {
  source(state_file, local = TRUE)
  phases <- c(
    "Report phase release prefetch: 1.000 seconds",
    "Report phase repository status: 2.000 seconds",
    "Report phase PR activity: 3.000 seconds",
    "Report phase quality: 4.000 seconds"
  )
  parsed <- benchmark_parse_phase_metrics(phases)
  expect_equal(unname(unlist(parsed)), c(1, 2, 3, 4))
  expect_error(benchmark_parse_phase_metrics(phases[-1L]), "missing")
})
