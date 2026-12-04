test_that("owner tokens are selected case-insensitively with a default", {
  tokens <- list(default = "default-token", owners = c("Gilead-RBQM" = "rbqm-token"))
  expect_equal(gh.dash:::repo_token(tokens, "gilead-rbqm"), "rbqm-token")
  expect_equal(gh.dash:::repo_token(tokens, "other"), "default-token")
  expect_equal(gh.dash:::repo_token("single-token", "Gilead-RBQM"), "single-token")
  expect_null(gh.dash:::repo_token(list(default = NULL, owners = NULL), "other"))
})

test_that("all report pipelines use the token for each repository owner", {
  repos <- c("Gilead-RBQM/one", "other/two")
  tokens <- list(default = "default-token", owners = c("Gilead-RBQM" = "rbqm-token"))
  calls <- list()
  record <- function(owner, token) {
    calls[[length(calls) + 1L]] <<- c(owner = owner, token = token)
  }
  mock_owner <- function(owner, repo, token, ...) {
    record(owner, token)
    NULL
  }
  with_mocked_bindings(
    {
      summarize_github_repos(repos, token = tokens)
      summarize_pr_activity_by_user(repos, token = tokens, use_cache = FALSE)
      gh.dash:::summarize_repo_quality(repos, token = tokens)
    },
    .package = "gh.dash",
    fetch_repo_metadata = mock_owner,
    fetch_releases = mock_owner,
    fetch_open_milestones = mock_owner,
    fetch_open_prs = mock_owner,
    fetch_branch_comparison = function(owner, repo, base, head, token) mock_owner(owner, repo, token),
    fetch_issue_counts = function(owner, repo, token) {
      record(owner, token)
      list(issues_snapshot = list(open = NA_integer_, closed = NA_integer_),
           issues_90day = list(opened = NA_integer_, closed = NA_integer_))
    },
    fetch_pull_requests_since = function(owner, repo, token, since_date) {
      record(owner, token)
      list()
    },
    fetch_repo_git_tree = function(owner, repo, ref, token) mock_owner(owner, repo, token)
  )
  expect_true(length(calls) >= 16L)
  for (call in calls) {
    expected <- if (call[["owner"]] == "Gilead-RBQM") "rbqm-token" else "default-token"
    expect_equal(unname(call[["token"]]), expected)
  }
})

test_that("rendering routes release prefetch and all report sections by owner", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  calls <- list()
  record <- function(owner, token) {
    calls[[length(calls) + 1L]] <<- c(owner = owner, token = token)
    NULL
  }
  output_dir <- tempfile()
  dir.create(output_dir)
  on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
  with_mocked_bindings(
    rmarkdown::render(
      input = system.file("report", "package_status_report.Rmd", package = "gh.dash"),
      output_dir = output_dir,
      quiet = TRUE,
      params = list(
        token = "default-token",
        ownerTokens = c("Gilead-RBQM" = "rbqm-token"),
        packageList = c("Gilead-RBQM/one", "other/two")
      )
    ),
    .package = "gh.dash",
    fetch_repo_metadata = function(owner, repo, token) record(owner, token),
    fetch_releases = function(owner, repo, token) record(owner, token),
    fetch_open_milestones = function(owner, repo, token) record(owner, token),
    fetch_open_prs = function(owner, repo, token) record(owner, token),
    fetch_branch_comparison = function(owner, repo, base, head, token) record(owner, token),
    fetch_issue_counts = function(owner, repo, token) {
      record(owner, token)
      list(issues_snapshot = list(open = NA_integer_, closed = NA_integer_),
           issues_90day = list(opened = NA_integer_, closed = NA_integer_))
    },
    fetch_pull_requests_since = function(owner, repo, token, since_date) {
      record(owner, token)
      list()
    },
    fetch_repo_git_tree = function(owner, repo, ref, token) record(owner, token)
  )
  expect_true(file.exists(file.path(output_dir, "package_status_report.html")))
  html <- readLines(file.path(output_dir, "package_status_report.html"), warn = FALSE)
  expect_false(any(grepl("rbqm-token|default-token", html)))
  expect_true(length(calls) >= 16L)
  for (call in calls) {
    expected <- if (call[["owner"]] == "Gilead-RBQM") "rbqm-token" else "default-token"
    expect_equal(unname(call[["token"]]), expected)
  }
})
