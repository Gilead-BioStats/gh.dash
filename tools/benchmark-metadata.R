# Run from the repository root with: Rscript tools/benchmark-metadata.R
pkgload::load_all(".", quiet = TRUE)

benchmark <- function(shared) {
  calls <- 0L
  testthat::local_mocked_bindings(
    fetch_repo_metadata = function(...) {
      calls <<- calls + 1L
      Sys.sleep(0.01)
      list(private = FALSE, default_branch = "main")
    },
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_branch_comparison = function(...) NULL,
    fetch_issue_counts = function(...) list(
      issues_snapshot = list(open = 0L, closed = 0L),
      issues_90day = list(opened = 0L, closed = 0L)
    ),
    fetch_repo_git_tree = function(...) list(tree = list()),
    .package = "gh.dash"
  )
  repos <- paste0("org/repo", seq_len(26L))
  releases <- setNames(rep(list(list()), length(repos)), repos)
  cache <- if (shared) new.env(parent = emptyenv()) else NULL
  elapsed <- system.time({
    status <- summarize_github_repos(repos, token = "fixture",
                                     releases_cache = releases, metadata_cache = cache)
    quality <- gh.dash:::summarize_repo_quality(repos, token = "fixture",
                                                releases_cache = releases, metadata_cache = cache)
  })[["elapsed"]]
  list(elapsed = elapsed, calls = calls, status = status, quality = quality)
}

baseline_times <- candidate_times <- numeric(5L)
for (i in seq_len(5L)) {
  if (i %% 2L) {
    baseline <- benchmark(FALSE)
    candidate <- benchmark(TRUE)
  } else {
    candidate <- benchmark(TRUE)
    baseline <- benchmark(FALSE)
  }
  stopifnot(identical(baseline$status, candidate$status),
            identical(baseline$quality, candidate$quality),
            baseline$calls == 52L, candidate$calls == 26L)
  baseline_times[[i]] <- baseline$elapsed
  candidate_times[[i]] <- candidate$elapsed
}
cat("Synthetic metadata latency: 10 ms/request; 26 repositories; 5 alternating pairs\n")
cat("Baseline (seconds):", paste(baseline_times, collapse = ", "), "\n")
cat("Candidate (seconds):", paste(candidate_times, collapse = ", "), "\n")
cat(sprintf("Median: %.3f vs %.3f seconds; requests: 52 vs 26; outputs identical\n",
            median(baseline_times), median(candidate_times)))
