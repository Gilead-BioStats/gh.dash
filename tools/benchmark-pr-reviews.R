# Rscript tools/benchmark-pr-reviews.R <package-list.csv> <registry.csv> [pairs]
# Run from this package's root. Only aggregate measurements are written.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 2L)
pkg_file <- normalizePath(args[[1]], mustWork = TRUE)
registry_file <- normalizePath(args[[2]], mustWork = TRUE)
pairs <- if (length(args) >= 3L) as.integer(args[[3]]) else 5L
stopifnot(length(pairs) == 1L, !is.na(pairs), pairs >= 1L, pairs <= 5L)
pkgload::load_all(".", quiet = TRUE)
options(gh_cache = FALSE)
token <- Sys.getenv("GITHUB_PAT")
stopifnot(nzchar(token))
repos <- trimws(read.csv(pkg_file, stringsAsFactors = FALSE)$repo)
gh.dash:::validate_repo_vector(repos)
fetch_pulls <- gh.dash:::fetch_pull_requests_since
summarize_prs <- gh.dash::summarize_pr_activity_by_user
summarize_status <- gh.dash::summarize_github_repos
summarize_quality <- gh.dash:::summarize_repo_quality

snapshot_started <- proc.time()[["elapsed"]]
frozen_pulls <- setNames(lapply(repos, function(slug) {
  parts <- gh.dash:::split_repo_slug(slug)
  fetch_pulls(parts$owner, parts$repo, token, Sys.Date() - 365L)
}), repos)
cat(sprintf("Snapshot: %d repositories, %d PRs, %.3f seconds\n",
            length(repos), sum(lengths(frozen_pulls)),
            proc.time()[["elapsed"]] - snapshot_started))
cat(R.version.string, "\n")
cat("gh", as.character(utils::packageVersion("gh")),
    "rmarkdown", as.character(utils::packageVersion("rmarkdown")), "\n")

measure <- function(method) {
  metrics <- new.env(parent = emptyenv())
  old <- options(gh.dash.pr_metrics = metrics)
  on.exit(options(old))
  captured <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    fetch_pull_requests_since = function(owner, repo, token, since_date) {
      # Pay the real listing cost in both arms, but compare the same PR snapshot.
      fetch_pulls(owner, repo, token, since_date)
      frozen_pulls[[paste(owner, repo, sep = "/")]]
    },
    summarize_pr_activity_by_user = function(repos, token, days, review_method) {
      started <- proc.time()[["elapsed"]]
      captured$prs <- summarize_prs(repos, token, days,
                                    use_cache = FALSE, review_method = review_method)
      captured$pr_seconds <- proc.time()[["elapsed"]] - started
      captured$prs
    },
    summarize_github_repos = function(...) {
      captured$status <- summarize_status(...)
      captured$status
    },
    summarize_repo_quality = function(...) {
      captured$quality <- summarize_quality(...)
      captured$quality
    },
    .package = "gh.dash"
  )
  output_dir <- tempfile("gh-dash-benchmark-")
  dir.create(output_dir)
  on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
  started <- proc.time()[["elapsed"]]
  rmarkdown::render(
    system.file("report", "package_status_report.Rmd", package = "gh.dash"),
    output_dir = output_dir, output_file = "index.html", quiet = TRUE,
    params = list(token = token, packageList = repos, title = "Benchmark",
                  repo = "benchmark", qualification_registry_url = registry_file,
                  pr_review_method = method),
    envir = new.env()
  )
  elapsed <- proc.time()[["elapsed"]] - started
  list(
    row = data.frame(method = method, render_seconds = elapsed,
                     pr_seconds = captured$pr_seconds,
                     gh_calls = metrics$calls %||% 0L,
                     gh_seconds = metrics$seconds %||% 0,
                     errors = metrics$errors %||% 0L,
                     rate_limits = metrics$rate_limits %||% 0L,
                     graphql_cost = metrics$graphql_cost %||% 0L),
    prs = captured$prs, status = captured$status, quality = captured$quality
  )
}

rows <- list()
for (i in seq_len(pairs)) {
  methods <- if (i %% 2L) c("rest", "graphql") else c("graphql", "rest")
  results <- setNames(lapply(methods, measure), methods)
  equal_prs <- identical(results$rest$prs, results$graphql$prs)
  equal_status <- identical(results$rest$status, results$graphql$status)
  equal_quality <- identical(results$rest$quality, results$graphql$quality)
  pair <- do.call(rbind, lapply(results, `[[`, "row"))
  pair$pair <- i
  pair$equal_prs <- equal_prs
  pair$equal_status <- equal_status
  pair$equal_quality <- equal_quality
  rows[[i]] <- pair
  measurements <- do.call(rbind, rows)
  utils::write.csv(measurements, "benchmark-pr-results.csv", row.names = FALSE)
  print(pair, row.names = FALSE)
  summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
  if (nzchar(summary_file)) {
    cat(sprintf("\nPair %d: REST %.1fs, GraphQL %.1fs; PR/status/quality equal: %s/%s/%s\n",
                i, results$rest$row$render_seconds, results$graphql$row$render_seconds,
                equal_prs, equal_status, equal_quality), file = summary_file, append = TRUE)
  }
  if (!equal_prs || any(pair$errors > 0L) || any(pair$rate_limits > 0L)) {
    stop("Benchmark failed equivalence or observed API reliability checks.", call. = FALSE)
  }
}
cat("Medians (seconds):\n")
print(stats::aggregate(cbind(render_seconds, pr_seconds) ~ method, measurements, stats::median))
