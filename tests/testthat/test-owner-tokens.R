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

test_that("review, test file and cached release asset requests use owner tokens", {
  repos <- c("Gilead-RBQM/one", "other/two")
  tokens <- list(default = "default-token", owners = c("Gilead-RBQM" = "rbqm-token"))
  calls <- character()
  record <- function(type, owner, token) {
    calls <<- c(calls, paste(type, owner, sep = ":"))
    expected <- if (owner == "Gilead-RBQM") "rbqm-token" else "default-token"
    expect_identical(token, expected)
  }
  timestamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  releases <- setNames(lapply(repos, function(repo) {
    list(list(
      tag_name = "v1.0.0", draft = FALSE, prerelease = FALSE,
      html_url = paste0("https://github.com/", repo, "/releases/tag/v1.0.0"),
      assets = list(list(name = "coverage-summary.json", url = repo))
    ))
  }), repos)

  with_mocked_bindings(
    {
      summarize_pr_activity_by_user(repos, token = tokens, use_cache = FALSE)
      quality <- gh.dash:::summarize_repo_quality(repos, token = tokens, releases_cache = releases)
      expect_equal(quality$test_count, c(1L, 1L))
      expect_true(all(grepl("88.0%", quality$coverage, fixed = TRUE)))
    },
    .package = "gh.dash",
    fetch_pull_requests_since = function(owner, repo, token, since_date) {
      list(list(number = 1L, user = list(login = "author"), created_at = timestamp,
                updated_at = timestamp, state = "open", requested_reviewers = list()))
    },
    fetch_pull_request_reviews = function(owner, repo, pull_number, token) {
      record("review", owner, token)
      list(list(user = list(login = "reviewer"), submitted_at = timestamp, state = "APPROVED"))
    },
    fetch_repo_metadata = function(...) list(private = FALSE, default_branch = "main"),
    fetch_repo_git_tree = function(...) list(tree = list(list(path = "tests/testthat/test-one.R"))),
    fetch_repo_file_content = function(owner, repo, path, ref, token) {
      record("file", owner, token)
      list(content = base64enc::base64encode(charToRaw("test_that('a', {})")))
    },
    fetch_releases = function(...) stop("cached releases must be used"),
    fetch_release_asset_content = function(url, token) {
      record("asset", strsplit(url, "/", fixed = TRUE)[[1]][[1]], token)
      '{"coverage_percent": 88.0}'
    }
  )

  expect_setequal(calls, c(
    "review:Gilead-RBQM", "review:other",
    "file:Gilead-RBQM", "file:other",
    "asset:Gilead-RBQM", "asset:other"
  ))
  expect_length(calls, 6L)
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
  render_env <- new.env(parent = globalenv())
  render_env[["%||%"]] <- function(...) stop("template must not depend on %||%")
  with_mocked_bindings(
    rmarkdown::render(
      input = system.file("report", "package_status_report.Rmd", package = "gh.dash"),
      output_dir = output_dir,
      quiet = TRUE,
      envir = render_env,
      params = list(
        token = list(default = "default-token", owners = c("gilead-rbqm" = "old-token")),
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
  expect_false(any(grepl("rbqm-token|default-token|old-token", html)))
  expect_true(length(calls) >= 16L)
  for (call in calls) {
    expected <- if (call[["owner"]] == "Gilead-RBQM") "rbqm-token" else "default-token"
    expect_equal(unname(call[["token"]]), expected)
  }
})

test_that("hosted reports link to the calling repository's Actions and Pages", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  output_dir <- tempfile()
  dir.create(output_dir)
  on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)

  render_for_repo <- function(repo) {
    path <- rmarkdown::render(
      input = system.file("report", "package_status_report.Rmd", package = "gh.dash"),
      output_dir = output_dir,
      quiet = TRUE,
      envir = new.env(parent = globalenv()),
      params = list(repo = repo, packageList = character(0))
    )
    paste(readLines(path, warn = FALSE), collapse = "\n")
  }
  for (repo in c(
    "Gilead-BioStats/gh.dash", "other/dashboard", "a/dashboard",
    paste0(strrep("a", 39), "/dashboard")
  )) {
    html <- render_for_repo(repo)
    actions <- paste0("https://github.com/", repo, "/actions")
    expect_match(html, paste0('href="', actions, '"'), fixed = TRUE)
    expect_match(
      html,
      paste0('href="', actions, '/workflows/pages/pages-build-deployment"'),
      fixed = TRUE
    )
    expect_match(html, "Repository Actions", fixed = TRUE)
    expect_match(html, "GitHub Pages build and deployment runs", fixed = TRUE)
  }
  for (repo in c(
    "other/dashboard?next=evil", "other/.", "other/..",
    "-other/dashboard", "other-/dashboard", "other--team/dashboard",
    paste0(strrep("a", 40), "/dashboard")
  )) {
    invalid <- render_for_repo(repo)
    expect_false(grepl("Repository Actions", invalid, fixed = TRUE))
    expect_false(grepl("GitHub Pages build and deployment runs", invalid, fixed = TRUE))
  }
  local <- render_for_repo("gh.dash")
  expect_false(grepl("Repository Actions", local, fixed = TRUE))
})

test_that("render_dash accepts owner tokens and uses the default for the registry", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  calls <- list()
  record <- function(owner, token) {
    calls[[length(calls) + 1L]] <<- list(owner = owner, token = token)
    NULL
  }
  output_dir <- tempfile()
  dir.create(output_dir)
  on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
  with_mocked_bindings(
    render_dash(
      packages = c("Gilead-RBQM/one", "other/two"),
      output_dir = output_dir,
      token = list(default = "default-token", owners = c("Gilead-RBQM" = "rbqm-token")),
      qualification_registry_url = "registry.csv",
      tabs = "repo-status"
    ),
    .package = "gh.dash",
    fetch_qualification_registry = function(url, token) record("registry", token),
    fetch_repo_metadata = function(owner, repo, token) record(owner, token),
    fetch_releases = function(owner, repo, token) record(owner, token),
    fetch_open_milestones = function(owner, repo, token) record(owner, token),
    fetch_open_prs = function(owner, repo, token) record(owner, token),
    fetch_branch_comparison = function(owner, repo, base, head, token) record(owner, token),
    fetch_issue_counts = function(owner, repo, token) {
      record(owner, token)
      list(issues_snapshot = list(open = NA_integer_, closed = NA_integer_),
           issues_90day = list(opened = NA_integer_, closed = NA_integer_))
    }
  )
  expect_true(file.exists(file.path(output_dir, "index.html")))
  expect_true(any(vapply(calls, function(call) call$owner == "registry", logical(1))))
  expect_true(any(vapply(calls, function(call) call$owner == "Gilead-RBQM", logical(1))))
  expect_true(any(vapply(calls, function(call) call$owner == "other", logical(1))))
  for (call in calls) {
    expected <- if (call$owner == "Gilead-RBQM") "rbqm-token" else "default-token"
    expect_identical(call$token, expected)
  }
})
