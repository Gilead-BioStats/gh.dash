test_that("benchmark HTML render path works offline with synthetic report data", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  guard_file <- testthat::test_path("..", "..", "tools", "benchmark-request-guard.R")
  source(guard_file, local = TRUE)

  output_dir <- file.path(
    getwd(), paste0(".benchmark-render-integration-", Sys.getpid())
  )
  dir.create(output_dir, recursive = TRUE)
  on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
  report <- system.file("report", "package_status_report.Rmd", package = "gh.dash")
  expect_true(file.exists(report))

  status <- data.frame(
    repo = "fixture-org/repo", latest_release = "No release",
    upcoming_milestones = "None", issue_summary = "0 open",
    open_prs = "0", dev_branch_status = "Unavailable",
    ytd_releases = "0", stringsAsFactors = FALSE
  )
  pr_activity <- data.frame(
    user = character(), prs_opened = integer(), prs_opened_active = integer(),
    prs_reviewed = integer(), prs_pending_review = integer(),
    total_activity = integer(), stringsAsFactors = FALSE
  )
  pr_activity$pending_review_repos <- I(list())
  pr_activity$opened_active_repos <- I(list())
  quality <- data.frame(
    repo = "fixture-org/repo", coverage = "Unavailable", test_count = 0L,
    qcthat_status = "Unavailable", stringsAsFactors = FALSE
  )
  params <- list(
    token = list(default = "fixture-token"),
    packageList = "fixture-org/repo",
    title = "Synthetic benchmark",
    repo = "benchmark",
    qualification_registry_url = "synthetic-registry.csv",
    pr_activity_days = 365L,
    pr_review_method = "rest"
  )

  testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      benchmark_capture_report_render(
        function() rmarkdown::render(
          report,
          output_dir = output_dir,
          output_file = "index.html",
          quiet = TRUE,
          intermediates_dir = output_dir,
          params = params,
          envir = new.env()
        ),
        file.path(output_dir, "index.html")
      ),
      .package = "gh.dash",
      fetch_qualification_registry = function(url, token) data.frame(),
      fetch_releases = function(...) list(),
      summarize_github_repos = function(...) status,
      summarize_pr_activity_by_user = function(...) pr_activity,
      summarize_repo_quality = function(...) quality
    ),
    .package = "gh",
    gh = function(...) stop("Offline fixture must not issue API requests.")
  ) -> rendered

  expect_false(rendered$failed)
  expect_true(rendered$output_exists)
  expect_true(any(grepl("Report phase PR activity", rendered$messages,
                        fixed = TRUE)))
  html <- readLines(file.path(output_dir, "index.html"), warn = FALSE)
  expect_false(any(grepl("fixture-token", html, fixed = TRUE)))
})
