# -- render_dash tabs parameter ------------------------------------------------

test_that("PR activity search links OR multiple repositories", {
  pending_url <- gh.dash:::build_pr_activity_search_url(
    "alice", "2026-01-01", "review-requested",
    c("org/one", "org/two", "org/one")
  )
  active_url <- gh.dash:::build_pr_activity_search_url(
    "alice", "2026-01-01", "author",
    c("org/one", "org/two")
  )

  expect_match(
    pending_url,
    "review-requested:alice\\+updated:>=2026-01-01\\+\\(repo:org/one\\+OR\\+repo:org/two\\)$"
  )
  expect_match(
    active_url,
    "author:alice\\+created:>=2026-01-01\\+\\(repo:org/one\\+OR\\+repo:org/two\\)$"
  )
  expect_no_match(pending_url, "\\+repo:org/one\\+repo:org/two")
})

test_that("PR activity search links handle empty, single, and oversized repo filters", {
  base_url <- "https://github.com/pulls?q=is:open+is:pr+author:alice+created:>=2026-01-01"

  expect_identical(
    gh.dash:::build_pr_activity_search_url("alice", "2026-01-01", "author"),
    base_url
  )
  expect_identical(
    gh.dash:::build_pr_activity_search_url(
      "alice", "2026-01-01", "author", "org/one"
    ),
    paste0(base_url, "+repo:org/one")
  )
  expect_identical(
    gh.dash:::build_pr_activity_search_url(
      "alice", "2026-01-01", "author", c("org/one", "org/two"), max_length = 1L
    ),
    base_url
  )
})

test_that("render_dash errors on invalid tab names", {
  skip_if_not_installed("rmarkdown")
  expect_error(
    render_dash(packages = "org/repo", tabs = c("repo-status", "bad-tab")),
    "Invalid tab"
  )
})

test_that("render_dash errors when all tab names are invalid", {
  skip_if_not_installed("rmarkdown")
  expect_error(
    render_dash(packages = "org/repo", tabs = "unknown"),
    "Invalid tab"
  )
})

test_that("render_dash errors on empty tabs vector", {
  skip_if_not_installed("rmarkdown")
  expect_error(
    render_dash(packages = "org/repo", tabs = character(0)),
    "non-empty"
  )
})

test_that("render_dash deduplicates tabs silently", {
  skip_if_not_installed("rmarkdown")
  captured_params <- NULL
  local_mocked_bindings(
    render = function(...) {
      captured_params <<- list(...)$params
      invisible(NULL)
    },
    .package = "rmarkdown"
  )
  render_dash(packages = "org/repo", tabs = c("repo-status", "repo-status", "pr-activity"))
  expect_equal(captured_params$tabs, c("repo-status", "pr-activity"))
})

test_that("render_dash passes tabs as character vector to rmarkdown params", {
  skip_if_not_installed("rmarkdown")
  captured_params <- NULL
  local_mocked_bindings(
    render = function(...) {
      captured_params <<- list(...)$params
      invisible(NULL)
    },
    .package = "rmarkdown"
  )
  render_dash(packages = "org/repo", tabs = c("repo-status", "pr-activity", "quality"))
  expect_equal(captured_params$tabs, c("repo-status", "pr-activity", "quality"))
  expect_type(captured_params$tabs, "character")
})

test_that("render_dash default tabs includes all three tabs", {
  skip_if_not_installed("rmarkdown")
  captured_params <- NULL
  local_mocked_bindings(
    render = function(...) {
      captured_params <<- list(...)$params
      invisible(NULL)
    },
    .package = "rmarkdown"
  )
  render_dash(packages = "org/repo")
  expect_equal(captured_params$tabs, c("repo-status", "pr-activity", "quality"))
})

# -- summarize_github_repos ----------------------------------------------------

test_that("summarize_github_repos validates repository format", {
  expect_error(summarize_github_repos(42), "character vector")
  expect_error(summarize_github_repos(character(0)), "at least one")
  expect_error(summarize_github_repos(c("")), "cannot contain empty strings")
  expect_error(
    summarize_github_repos(c("invalid")),
    "owner/repo"
  )
})

# -- YTD release helpers -------------------------------------------------------

test_that("parse_release_date returns Date for valid ISO 8601 input", {
  expect_equal(gh.dash:::parse_release_date("2026-03-15T10:00:00Z"), as.Date("2026-03-15"))
})

test_that("parse_release_date returns NA for NULL or empty input", {
  expect_true(is.na(gh.dash:::parse_release_date(NULL)))
  expect_true(is.na(gh.dash:::parse_release_date("")))
})

test_that("count_ytd_releases counts only current-year non-draft non-prerelease", {
  current_year <- format(Sys.Date(), "%Y")
  releases <- list(
    list(published_at = paste0(current_year, "-01-05T00:00:00Z"), draft = FALSE, prerelease = FALSE),
    list(published_at = paste0(current_year, "-02-01T00:00:00Z"), draft = FALSE, prerelease = FALSE),
    list(published_at = paste0(current_year, "-01-10T00:00:00Z"), draft = TRUE, prerelease = FALSE),
    list(published_at = paste0(current_year, "-01-20T00:00:00Z"), draft = FALSE, prerelease = TRUE),
    list(published_at = "2020-06-01T00:00:00Z", draft = FALSE, prerelease = FALSE),
    list(published_at = NULL, draft = FALSE, prerelease = FALSE)
  )
  expect_equal(gh.dash:::count_ytd_releases(releases), 2L)
})

test_that("count_ytd_releases returns 0 for NULL or empty list", {
  expect_equal(gh.dash:::count_ytd_releases(NULL), 0L)
  expect_equal(gh.dash:::count_ytd_releases(list()), 0L)
})

test_that("format_ytd_releases always returns a hyperlink", {
  result <- gh.dash:::format_ytd_releases("org", "repo", NULL)
  expect_match(result, "<a href=\"https://github.com/org/repo/releases\" title=\"0 releases in past 90 days\" data-sort-value=\"\">0</a>")
  expect_match(
    gh.dash:::format_ytd_releases("org", "repo", list()),
    'data-sort-value="0"'
  )
})

test_that("repository status summaries expose the requested sortable values", {
  releases <- gh.dash:::format_release_summary(
    "org", "repo",
    list(
      tag_name = "v1.0.0",
      published_at = "2025-03-04T10:00:00Z",
      html_url = "https://github.com/org/repo/releases/tag/v1.0.0",
      draft = FALSE,
      prerelease = FALSE
    ),
    NULL
  )
  milestones <- gh.dash:::format_milestone_summary(
    "org",
    "repo",
    list(
      list(due_on = "2025-03-01T00:00:00Z", open_issues = 1, closed_issues = 3),
      list(due_on = "2025-02-01T00:00:00Z", open_issues = 3, closed_issues = 1),
      list(due_on = NULL, open_issues = 0, closed_issues = 10)
    )
  )
  issues <- gh.dash:::format_issue_summary(
    "org", "repo",
    list(open = 7L, closed = 11L),
    list(opened = 0L, closed = 0L)
  )
  dev_status <- gh.dash:::format_branch_comparison(
    "org", "repo", list(ahead_by = 8L, behind_by = 3L)
  )
  release_count <- gh.dash:::format_ytd_releases("org", "repo", list())

  expect_match(gh.dash:::format_repo_link("Org", "Repo"), 'data-sort-value="org/repo"')
  expect_match(releases, 'data-sort-value="2025-03-04"')
  expect_match(milestones, 'data-sort-value="0.25"')
  expect_match(issues, 'data-sort-value="7"')
  expect_match(gh.dash:::format_pr_summary("org", "repo", 4L), 'data-sort-value="4"')
  expect_match(dev_status, 'data-sort-value="5"')
  expect_match(release_count, 'data-sort-value="0"')
})

test_that("missing repository status values are sortable as missing, not zero", {
  no_date_release <- gh.dash:::format_release_summary(
    "org", "repo",
    list(tag_name = "v1.0.0", published_at = NULL, draft = FALSE, prerelease = FALSE),
    NULL
  )
  no_milestone_date <- gh.dash:::format_milestone_summary(
    "org", "repo",
    list(list(due_on = NULL, open_issues = 0, closed_issues = 2))
  )
  unavailable_issues <- gh.dash:::format_issue_summary(
    "org", "repo",
    list(open = NA_integer_, closed = 0L),
    list(opened = NA_integer_, closed = NA_integer_)
  )
  unavailable_milestone <- gh.dash:::milestone_completion_sort_value(list(
    list(due_on = "2025-02-01T00:00:00Z", open_issues = NA_integer_, closed_issues = 3L)
  ))

  expect_match(no_date_release, 'data-sort-value=""')
  expect_match(no_milestone_date, 'data-sort-value=""')
  expect_match(unavailable_issues, 'data-sort-value=""')
  partial_issues <- gh.dash:::format_issue_summary(
    "org", "repo",
    list(open = 7L, closed = NA_integer_),
    list(opened = 0L, closed = 0L)
  )
  expect_match(partial_issues, 'data-sort-value=""')
  expect_match(partial_issues, "Unavailable", fixed = TRUE)
  expect_match(gh.dash:::format_pr_summary("org", "repo", NULL), 'data-sort-value=""')
  expect_match(gh.dash:::format_branch_comparison("org", "repo", NULL), 'data-sort-value=""')
  expect_equal(unavailable_milestone, "")
  expect_equal(gh.dash:::milestone_completion_sort_value(list()), "")
})

test_that("open milestones are requested in earliest due-date order", {
  query <- NULL
  local_mocked_bindings(
    safe_gh = function(.f, .endpoint, ..., .token) {
      query <<- list(...)
      list()
    },
    .package = "gh.dash"
  )

  gh.dash:::fetch_open_milestones("org", "repo", "token")

  expect_equal(query$state, "open")
  expect_equal(query$sort, "due_on")
  expect_equal(query$direction, "asc")
  expect_equal(query$per_page, 100L)
})

test_that("report sorting handles real clicks without changing milestone cells or totals", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "Node.js is needed to exercise the report's interactive sorter")

  report_path <- system.file("report", "package_status_report.Rmd", package = "gh.dash")
  report_lines <- readLines(report_path, warn = FALSE)
  start <- grep("^column_settings_js <- c\\($", report_lines)[[1L]]
  end <- start + which(trimws(report_lines[(start + 1L):length(report_lines)]) == ")")[[1L]]
  sorter <- eval(parse(text = paste(report_lines[start:end], collapse = "\n")))
  output <- suppressWarnings(system2(
    node,
    test_path("sort-status-table-interaction.js"),
    stdout = TRUE,
    stderr = TRUE,
    input = sorter
  ))

  expect_null(attr(output, "status"))
  expect_true(any(grepl("all seven columns", output, fixed = TRUE)))
})

test_that("sortable headers keep focusable tooltip icons outside buttons", {
  report_path <- system.file("report", "package_status_report.Rmd", package = "gh.dash")
  report_lines <- readLines(report_path, warn = FALSE)
  chunk_start <- grep("^```\\{r status_table", report_lines)[[1L]]
  chunk_lines <- report_lines[(chunk_start + 1L):length(report_lines)]
  chunk_end <- which(chunk_lines == "```")[[1L]] - 1L
  render_env <- new.env(parent = globalenv())
  expressions <- parse(text = paste(chunk_lines[seq_len(chunk_end)], collapse = "\n"))
  for (expr in expressions[-length(expressions)]) eval(expr, render_env)
  status <- data.frame(
    repo = gh.dash:::format_repo_link("org", "repo"),
    latest_release = gh.dash:::format_release_summary("org", "repo", NULL, NULL),
    upcoming_milestones = gh.dash:::format_milestone_summary("org", "repo", list()),
    issue_summary = gh.dash:::format_issue_summary(
      "org", "repo",
      list(open = 0L, closed = 0L),
      list(opened = 0L, closed = 0L)
    ),
    open_prs = gh.dash:::format_pr_summary("org", "repo", 0L),
    dev_branch_status = gh.dash:::format_branch_comparison("org", "repo", NULL),
    ytd_releases = gh.dash:::format_ytd_releases("org", "repo", list()),
    stringsAsFactors = FALSE
  )
  html <- as.character(render_env$render_status_table(status))
  buttons <- regmatches(
    html,
    gregexpr(
      "(?s)<button[^>]*class=\"status-table__sort-button\"[^>]*>.*?</button>",
      html,
      perl = TRUE
    )
  )[[1L]]

  expect_length(buttons, 7L)
  expect_false(any(grepl("info-icon", buttons, fixed = TRUE)))
  expect_match(html, "</button>\\s*<span class=\"info-icon\"")
})

test_that("activity and quality tables expose accessible headers and numeric sort keys", {
  report_path <- system.file("report", "package_status_report.Rmd", package = "gh.dash")
  report_lines <- readLines(report_path, warn = FALSE)
  chunk_start <- grep("^```\\{r status_table", report_lines)[[1L]]
  chunk_lines <- report_lines[(chunk_start + 1L):length(report_lines)]
  chunk_end <- which(chunk_lines == "```")[[1L]] - 1L
  expressions <- parse(text = paste(chunk_lines[seq_len(chunk_end)], collapse = "\n"))
  render_env <- new.env(parent = globalenv())
  for (expr in expressions[-length(expressions)]) eval(expr, render_env)

  cell_keys <- function(html) {
    body <- regmatches(html, regexpr("(?s)<tbody>.*?</tbody>", html, perl = TRUE))
    cells <- regmatches(body, gregexpr('<td[^>]*data-sort-value="[^"]*"[^>]*>', body, perl = TRUE))[[1L]]
    sub('.*data-sort-value="([^"]*)".*', "\\1", cells)
  }
  headers <- function(html) {
    regmatches(html, gregexpr('data-sort-type="[^"]*"', html))[[1L]]
  }

  activity <- data.frame(
    user = c("user2", "user10", "missing", "zero", "precise", 'name&"'),
    prs_opened = c(10, 1, NA, 0, 100, 1001),
    prs_opened_active = c(1L, 0L, 0L, 0L, 0L, 0L),
    prs_reviewed = c(2, 0, 1, 0, 301, 1000),
    prs_pending_review = c(0, 12, NA, 0, 2, 0),
    stringsAsFactors = FALSE
  )
  activity$pending_review_repos <- I(rep(list(character()), nrow(activity)))
  activity$opened_active_repos <- I(rep(list(character()), nrow(activity)))
  activity_html <- as.character(render_env$render_pr_activity_table(activity, 30))
  expect_equal(headers(activity_html), paste0('data-sort-type="', c("text", rep("number", 4)), '"'))
  expect_equal(cell_keys(activity_html), c(
    "user2", "10", "2", "0", "5",
    "user10", "1", "0", "12", "Infinity",
    "missing", "", "1", "", "",
    "zero", "0", "0", "0", "0",
    "precise", "100", "301", "2", sprintf("%.17g", 100 / 301),
    "name&amp;&quot;", "1001", "1000", "0", sprintf("%.17g", 1001 / 1000)
  ))
  expect_match(activity_html, "<tfoot>")
  expect_match(activity_html, "review-requested:user10", fixed = TRUE)

  quality <- data.frame(
    repo = vapply(c("repo2", "repo10", "repo3", "repo4", "repo5", "repo6"), function(repo) {
      gh.dash:::format_repo_link("org", repo)
    }, character(1)),
    coverage = c(
      "0.0%", '<a href="https://example.com/12%25">89.7%</a>', "Unavailable", "invalid 12.0%",
      gh.dash:::format_coverage_summary(89.74, NULL),
      gh.dash:::format_coverage_summary(89.71, NULL)
    ),
    test_count = c(0L, 12L, NA_integer_, 2L, 1L, 1L),
    qcthat_status = c("No", "Yes", "Unavailable", NA_character_, "No", "No"),
    stringsAsFactors = FALSE
  )
  quality_html <- as.character(render_env$render_quality_table(quality))
  expect_equal(headers(quality_html), paste0('data-sort-type="', c("text", "number", "number", "text"), '"'))
  expect_equal(cell_keys(quality_html), c(
    "org/repo2", "0", "0", "No",
    "org/repo10", "89.7", "12", "Yes",
    "org/repo3", "", "", "",
    "org/repo4", "", "2", "",
    "org/repo5", "89.7", "1", "No",
    "org/repo6", "89.7", "1", "No"
  ))
  expect_match(quality_html, 'href="https://example.com/12%25"', fixed = TRUE)
})

test_that("derive_latest_release skips drafts and prereleases", {
  releases <- list(
    list(tag_name = "v2.0.0-rc1", draft = FALSE, prerelease = TRUE),
    list(tag_name = "v1.1.0-draft", draft = TRUE, prerelease = FALSE),
    list(tag_name = "v1.0.0", draft = FALSE, prerelease = FALSE)
  )
  latest <- gh.dash:::derive_latest_release(releases)
  expect_equal(latest$tag_name, "v1.0.0")
})

test_that("derive_latest_release returns NULL when all are drafts or prereleases", {
  releases <- list(
    list(tag_name = "v2.0.0-rc1", draft = FALSE, prerelease = TRUE),
    list(tag_name = "v1.1.0-draft", draft = TRUE, prerelease = FALSE)
  )
  expect_null(gh.dash:::derive_latest_release(releases))
  expect_null(gh.dash:::derive_latest_release(NULL))
  expect_null(gh.dash:::derive_latest_release(list()))
})

test_that("summarize_github_repos assembles release and milestone summaries", {
  mock_releases <- list(
    list(
      tag_name = "v1.0.0",
      published_at = "2025-01-01T12:00:00Z",
      html_url = "https://github.com/org/repo/releases/tag/v1.0.0",
      draft = FALSE,
      prerelease = FALSE
    )
  )
  mock_milestones <- list(
    list(
      title = "Milestone A",
      open_issues = 3,
      closed_issues = 2,
      html_url = "https://github.com/org/repo/milestone/1"
    ),
    list(title = "Backlog", open_issues = 0, closed_issues = 0)
  )
  mock_comparison <- list(ahead_by = 2, behind_by = 1)

  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(owner, repo, token) {
      expect_equal(owner, "org")
      expect_equal(repo, "repo")
      mock_releases
    },
    fetch_open_milestones = function(owner, repo, token) {
      expect_equal(owner, "org")
      expect_equal(repo, "repo")
      mock_milestones
    },
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(owner, repo, base, head, token) {
      expect_equal(
        list(owner = owner, repo = repo, base = base, head = head),
        list(owner = "org", repo = "repo", base = "main", head = "dev")
      )
      mock_comparison
    }
  )

  expect_s3_class(result, "data.frame")
  expect_equal(result$repo, "<a href=\"https://github.com/org/repo\" data-sort-value=\"org/repo\">org/repo</a>")
  expect_match(result$latest_release, "<a href=\"https://github.com/org/repo/releases/tag/v1.0.0\"")
  expect_match(result$latest_release, "data-sort-value=\"2025-01-01\"")
  expect_match(result$latest_release, "Released 2025-01-01")
  expect_match(result$latest_release, "span")
  expect_equal(
    result$dev_branch_status,
    "<a href=\"https://github.com/org/repo/compare/main...dev\" data-sort-value=\"1\">+2, -1</a>"
  )
  expect_match(result$upcoming_milestones, "<a href=\"https://github.com/org/repo/milestone/1\">")
  expect_match(result$upcoming_milestones, "3 open of 5")
  expect_match(result$ytd_releases, "<a href=\"https://github.com/org/repo/releases\" title=\"0 releases in past 90 days\"")
})

test_that("a failed cached release request stays missing for sorting", {
  result <- with_mocked_bindings(
    summarize_github_repos(
      "org/repo",
      releases_cache = stats::setNames(list(NULL), "org/repo")
    ),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(...) stop("cached release result should be used"),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) list(
      issues_snapshot = list(open = 0L, closed = 0L),
      issues_90day = list(opened = 0L, closed = 0L)
    ),
    fetch_branch_comparison = function(...) NULL
  )

  expect_match(result$latest_release, 'data-sort-value=""')
  expect_match(result$ytd_releases, 'data-sort-value=""')
})

test_that("summarize_github_repos includes open PR count", {
  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(owner, repo, token) {
      expect_equal(owner, "org")
      expect_equal(repo, "repo")
      list(private = FALSE)
    },
    fetch_releases = function(...) list(),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(owner, repo, token) {
      expect_equal(owner, "org")
      expect_equal(repo, "repo")
      3L
    },
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_equal(result$open_prs, "<a href=\"https://github.com/org/repo/pulls\" data-sort-value=\"3\">3</a>")
})

test_that("summarize_github_repos shows Unavailable when fetch_open_prs returns NULL", {
  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(...) list(),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) NULL,
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_equal(result$open_prs, "<a href=\"https://github.com/org/repo/pulls\" data-sort-value=\"\">Unavailable</a>")
})

test_that("summarize_github_repos appends qualification badge when registry matches", {
  mock_release <- list(
    tag_name = "v1.0.0",
    published_at = "2025-01-01T12:00:00Z",
    html_url = "https://github.com/org/repo/releases/tag/v1.0.0",
    draft = FALSE,
    prerelease = FALSE
  )

  registry <- data.frame(
    org = "org",
    repo = "repo",
    version = "v1.0.0",
    release.url = "https://github.com/org/repo/releases/tag/v1.0.0",
    release.date = "2025-01-01",
    qualification.url = "https://github.com/Gilead-BioStats/r-qualification/blob/main/org/qualification_v1_0_0.md",
    qualification.date = "2025-01-15",
    stringsAsFactors = FALSE
  )

  result <- with_mocked_bindings(
    summarize_github_repos("org/repo", qualification_registry = registry),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(...) list(mock_release),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_match(result$latest_release, "128737")
  expect_match(result$latest_release, "qualification_v1_0_0")
})

test_that("summarize_github_repos shows grey badge when older version qualified", {
  mock_release <- list(
    tag_name = "v1.1.0",
    published_at = "2025-02-01T12:00:00Z",
    html_url = "https://github.com/org/repo/releases/tag/v1.1.0",
    draft = FALSE,
    prerelease = FALSE
  )

  registry <- data.frame(
    org = "org",
    repo = "repo",
    version = "v1.0.0",
    release.url = "https://github.com/org/repo/releases/tag/v1.0.0",
    release.date = "2025-01-01",
    qualification.url = "https://github.com/Gilead-BioStats/r-qualification/blob/main/org/qualification_v1_0_0.md",
    qualification.date = "2025-01-15",
    stringsAsFactors = FALSE
  )

  result <- with_mocked_bindings(
    summarize_github_repos("org/repo", qualification_registry = registry),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(...) list(mock_release),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_match(result$latest_release, "badge--slate")
  expect_match(result$latest_release, "128737")
  expect_match(result$latest_release, "qualification_v1_0_0")
})

test_that("summarize_github_repos supports multiple repositories", {
  all_releases <- list(
    list(
      list(
        tag_name = "v1.1.0",
        published_at = "2025-02-15T00:00:00Z",
        html_url = "https://github.com/org/repo/releases/tag/v1.1.0",
        draft = FALSE,
        prerelease = FALSE
      )
    ),
    list()
  )
  milestones <- list(
    list(list(
      title = "Milestone B",
      open_issues = 1,
      closed_issues = 4,
      html_url = "https://github.com/org/repo/milestone/2"
    )),
    list()
  )
  comparisons <- list(
    list(ahead_by = 0, behind_by = 0),
    list(ahead_by = 0, behind_by = 3)
  )

  index <- 0
  result <- with_mocked_bindings(
    summarize_github_repos(c("org/repo", "org2/repo2")),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(owner, repo, token) {
      index <<- index + 1
      all_releases[[index]]
    },
    fetch_open_milestones = function(owner, repo, token) {
      milestones[[index]]
    },
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(owner, repo, base, head, token) {
      comparisons[[index]]
    }
  )

  expect_equal(nrow(result), 2)
  expect_equal(result$repo[[1]], "<a href=\"https://github.com/org/repo\" data-sort-value=\"org/repo\">org/repo</a>")
  expect_equal(result$repo[[2]], "<a href=\"https://github.com/org2/repo2\" data-sort-value=\"org2/repo2\">org2/repo2</a>")
  expect_match(result$latest_release[[1]], "<a href=\"https://github.com/org/repo/releases/tag/v1.1.0\"")
  expect_match(result$latest_release[[1]], "2025-02-15")
  expect_match(result$latest_release[[2]], "<a href=\"https://github.com/org2/repo2/releases\"")
  expect_match(result$latest_release[[2]], "No release")
  expect_equal(
    result$dev_branch_status[[1]],
    "<a href=\"https://github.com/org/repo/compare/main...dev\" data-sort-value=\"0\">In sync</a>"
  )
  expect_equal(
    result$dev_branch_status[[2]],
    "<a href=\"https://github.com/org2/repo2/compare/main...dev\" data-sort-value=\"-3\">-3</a>"
  )
  expect_match(result$upcoming_milestones[[1]], "<a href=\"https://github.com/org/repo/milestone/2\">")
  expect_match(result$upcoming_milestones[[1]], "1 open of 5")
  expect_match(result$upcoming_milestones[[2]], "<a href=\"https://github.com/org2/repo2/milestones\">")
  expect_match(result$upcoming_milestones[[2]], "None")
  expect_match(result$ytd_releases[[1]], "<a href=\"https://github.com/org/repo/releases\" title=\"0 releases in past 90 days\"")
  expect_match(result$ytd_releases[[2]], "<a href=\"https://github.com/org2/repo2/releases\" title=\"0 releases in past 90 days\"")
  expect_match(result$ytd_releases[[2]], ">0</a>")
})

test_that("summarize_github_repos reuses API payloads for duplicate repos", {
  calls <- new.env(parent = emptyenv())
  calls$metadata <- 0L
  calls$releases <- 0L
  calls$milestones <- 0L
  calls$prs <- 0L
  calls$issue_counts <- 0L
  calls$comparison <- 0L

  result <- with_mocked_bindings(
    summarize_github_repos(c("org/repo", "org/repo")),
    fetch_repo_metadata = function(...) {
      calls$metadata <- calls$metadata + 1L
      list(private = FALSE)
    },
    fetch_releases = function(...) {
      calls$releases <- calls$releases + 1L
      list(list(
        tag_name = "v1.0.0",
        published_at = "2025-01-01T12:00:00Z",
        html_url = "https://github.com/org/repo/releases/tag/v1.0.0",
        draft = FALSE,
        prerelease = FALSE
      ))
    },
    fetch_open_milestones = function(...) {
      calls$milestones <- calls$milestones + 1L
      list()
    },
    fetch_open_prs = function(...) {
      calls$prs <- calls$prs + 1L
      0L
    },
    fetch_issue_counts = function(...) {
      calls$issue_counts <- calls$issue_counts + 1L
      list(
        issues_snapshot = list(open = 0L, closed = 0L),
        issues_90day    = list(opened = 0L, closed = 0L)
      )
    },
    fetch_branch_comparison = function(...) {
      calls$comparison <- calls$comparison + 1L
      list(ahead_by = 0, behind_by = 0)
    }
  )

  expect_equal(calls$metadata, 1L)
  expect_equal(calls$releases, 1L)
  expect_equal(calls$milestones, 1L)
  expect_equal(calls$prs, 1L)
  expect_equal(calls$issue_counts, 1L)
  expect_equal(calls$comparison, 1L)
  expect_equal(nrow(result), 2L)
  expect_equal(result$repo[[1]], result$repo[[2]])
  expect_equal(result$latest_release[[1]], result$latest_release[[2]])
})

test_that("summarize_pr_activity_by_user validates lookback days", {
  expect_error(summarize_pr_activity_by_user("org/repo", days = 0, use_cache = FALSE), "positive integer")
  expect_error(summarize_pr_activity_by_user("org/repo", days = NA, use_cache = FALSE), "single non-missing")
})

test_that("summarize_pr_activity_by_user aggregates opened and reviewed PRs by user", {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pulls <- list(
    list(
      number = 10,
      state = "open",
      created_at = ts(10),
      updated_at = ts(8),
      user = list(login = "alice"),
      requested_reviewers = list(list(login = "carol"))
    ),
    list(
      number = 11,
      state = "closed",
      created_at = ts(9),
      updated_at = ts(8),
      user = list(login = "bob"),
      requested_reviewers = list(list(login = "alice"))
    )
  )

  result <- with_mocked_bindings(
    summarize_pr_activity_by_user("org/repo", days = 365, use_cache = FALSE),
    fetch_pull_requests_since = function(owner, repo, token, since_date) {
      expect_equal(owner, "org")
      expect_equal(repo, "repo")
      pulls
    },
    fetch_pull_request_reviews = function(owner, repo, pull_number, token) {
      if (pull_number == 10) {
        return(list(
          list(submitted_at = ts(7), state = "APPROVED", user = list(login = "bob")),
          list(submitted_at = ts(7), state = "COMMENTED", user = list(login = "bob"))
        ))
      }

      list(
        list(submitted_at = ts(6), state = "CHANGES_REQUESTED", user = list(login = "alice")),
        list(submitted_at = ts(6), state = "APPROVED", user = list(login = "carol"))
      )
    }
  )

  expect_s3_class(result, "data.frame")
  expect_equal(sort(result$user), c("alice", "bob", "carol"))

  alice <- result[result$user == "alice", , drop = FALSE]
  bob <- result[result$user == "bob", , drop = FALSE]
  carol <- result[result$user == "carol", , drop = FALSE]

  expect_equal(alice$prs_opened, 1L)
  expect_equal(alice$prs_opened_active, 1L)
  expect_equal(alice$opened_active_repos[[1]], "org/repo")
  expect_equal(alice$prs_reviewed, 1L)
  expect_equal(alice$total_activity, 2L)
  expect_equal(alice$prs_pending_review, 0L)

  expect_equal(bob$prs_opened, 1L)
  expect_equal(bob$prs_opened_active, 0L)
  expect_equal(length(bob$opened_active_repos[[1]]), 0L)
  expect_equal(bob$prs_reviewed, 1L)
  expect_equal(bob$total_activity, 2L)
  expect_equal(bob$prs_pending_review, 0L)

  expect_equal(carol$prs_opened, 0L)
  expect_equal(carol$prs_opened_active, 0L)
  expect_equal(carol$prs_reviewed, 1L)
  expect_equal(carol$total_activity, 1L)
  expect_equal(carol$prs_pending_review, 1L)
  expect_equal(carol$pending_review_repos[[1]], "org/repo")
})

test_that("summarize_pr_activity_by_user returns empty data frame when no activity", {
  result <- with_mocked_bindings(
    summarize_pr_activity_by_user("org/repo", days = 365, use_cache = FALSE),
    fetch_pull_requests_since = function(...) list()
  )

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0)
  expect_equal(names(result), c("user", "prs_opened", "prs_opened_active", "prs_reviewed", "prs_pending_review", "total_activity", "pending_review_repos", "opened_active_repos"))
})

test_that("summarize_pr_activity_by_user counts pending reviews and deduplicates repos per user", {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  pr20_created <- ts(7)
  pr20_updated <- ts(6)
  pr21_created <- ts(5)
  pr21_updated <- ts(4)
  pr22_created <- ts(3)
  pr22_updated <- ts(2)

  pulls <- list(
    list(
      number = 20,
      state = "open",
      created_at = pr20_created,
      updated_at = pr20_updated,
      user = list(login = "alice"),
      requested_reviewers = list(list(login = "bob"), list(login = "carol"))
    ),
    list(
      number = 21,
      state = "open",
      created_at = pr21_created,
      updated_at = pr21_updated,
      user = list(login = "alice"),
      requested_reviewers = list(list(login = "bob"))
    ),
    list(
      number = 22,
      state = "closed",
      created_at = pr22_created,
      updated_at = pr22_updated,
      user = list(login = "alice"),
      requested_reviewers = list(list(login = "carol"))
    )
  )

  result <- with_mocked_bindings(
    summarize_pr_activity_by_user("org/repo", days = 365, use_cache = FALSE),
    fetch_pull_requests_since = function(owner, repo, token, since_date) pulls,
    fetch_pull_request_reviews = function(...) list()
  )

  bob <- result[result$user == "bob", , drop = FALSE]
  carol <- result[result$user == "carol", , drop = FALSE]

  # bob is requested on PR #20 and #21 (both open) — count = 2, one unique repo
  expect_equal(bob$prs_pending_review, 2L)
  expect_equal(bob$pending_review_repos[[1]], "org/repo")
  expect_equal(length(bob$pending_review_repos[[1]]), 1L)

  # carol is requested on PR #20 (open) and PR #22 (closed — ignored) — count = 1
  expect_equal(carol$prs_pending_review, 1L)
  expect_equal(carol$pending_review_repos[[1]], "org/repo")

  # alice opened all 3 PRs; only #20 and #21 are open => active = 2
  alice <- result[result$user == "alice", , drop = FALSE]
  expect_equal(alice$prs_opened, 3L)
  expect_equal(alice$prs_opened_active, 2L)
  expect_equal(alice$opened_active_repos[[1]], "org/repo")
})

test_that("summarize_pr_activity_by_user reuses cached review payloads", {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pulls <- list(
    list(
      number = 42,
      created_at = ts(10),
      updated_at = ts(8),
      user = list(login = "alice")
    )
  )

  review_calls <- 0L
  cache_dir <- file.path(tempdir(), paste0("ghdash-cache-", as.integer(Sys.time())))

  first <- with_mocked_bindings(
    summarize_pr_activity_by_user(
      "org/repo",
      days = 365,
      use_cache = TRUE,
      cache_dir = cache_dir
    ),
    fetch_pull_requests_since = function(...) pulls,
    fetch_pull_request_reviews = function(...) {
      review_calls <<- review_calls + 1L
      list(list(
        submitted_at = ts(7),
        state = "APPROVED",
        user = list(login = "bob")
      ))
    }
  )

  second <- with_mocked_bindings(
    summarize_pr_activity_by_user(
      "org/repo",
      days = 365,
      use_cache = TRUE,
      cache_dir = cache_dir
    ),
    fetch_pull_requests_since = function(...) pulls,
    fetch_pull_request_reviews = function(...) {
      review_calls <<- review_calls + 1L
      list(list(
        submitted_at = ts(7),
        state = "APPROVED",
        user = list(login = "bob")
      ))
    }
  )

  expect_equal(review_calls, 1L)
  expect_equal(first, second)
})

test_that("summarize_pr_activity_by_user reuses API payloads for duplicate repos", {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pulls <- list(
    list(
      number = 42,
      created_at = ts(10),
      updated_at = ts(8),
      user = list(login = "alice")
    )
  )

  pull_calls <- 0L
  review_calls <- 0L

  result <- with_mocked_bindings(
    summarize_pr_activity_by_user(c("org/repo", "org/repo"), days = 365, use_cache = FALSE),
    fetch_pull_requests_since = function(...) {
      pull_calls <<- pull_calls + 1L
      pulls
    },
    fetch_pull_request_reviews = function(...) {
      review_calls <<- review_calls + 1L
      list(list(
        submitted_at = ts(7),
        state = "APPROVED",
        user = list(login = "bob")
      ))
    }
  )

  expect_equal(pull_calls, 1L)
  expect_equal(review_calls, 1L)

  alice <- result[result$user == "alice", , drop = FALSE]
  bob <- result[result$user == "bob", , drop = FALSE]

  expect_equal(alice$prs_opened, 2L)
  expect_equal(alice$total_activity, 2L)
  expect_equal(bob$prs_reviewed, 2L)
  expect_equal(bob$total_activity, 2L)
})

test_that("summarize_pr_activity_by_user handles PRs with no reviews and no requested reviewers", {
  # Exercises the initialized-but-empty reviewed_counts / pending_counts path
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pulls <- list(
    list(
      number = 5,
      state = "open",
      created_at = ts(10),
      updated_at = ts(8),
      user = list(login = "alice"),
      requested_reviewers = list()
    )
  )

  result <- with_mocked_bindings(
    summarize_pr_activity_by_user("org/repo", days = 365, use_cache = FALSE),
    fetch_pull_requests_since = function(...) pulls,
    fetch_pull_request_reviews = function(...) list()
  )

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 1L)
  alice <- result[result$user == "alice", , drop = FALSE]
  expect_equal(alice$prs_opened, 1L)
  expect_equal(alice$prs_reviewed, 0L)
  expect_equal(alice$prs_pending_review, 0L)
  expect_equal(alice$total_activity, 1L)
})

test_that("summarize_pr_activity_by_user excludes PENDING review state", {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pulls <- list(
    list(
      number = 7,
      state = "open",
      created_at = ts(10),
      updated_at = ts(8),
      user = list(login = "alice"),
      requested_reviewers = list()
    )
  )

  result <- with_mocked_bindings(
    summarize_pr_activity_by_user("org/repo", days = 365, use_cache = FALSE),
    fetch_pull_requests_since = function(...) pulls,
    fetch_pull_request_reviews = function(...) {
      list(
        list(submitted_at = ts(7), state = "PENDING", user = list(login = "bob"))
      )
    }
  )

  # "bob" has only a PENDING review — must not appear in reviewed_counts
  expect_false("bob" %in% result$user)
  alice <- result[result$user == "alice", , drop = FALSE]
  expect_equal(alice$prs_reviewed, 0L)
})

test_that("summarize_pr_activity_by_user excludes reviews outside the lookback window", {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pulls <- list(
    list(
      number = 8,
      state = "open",
      created_at = ts(5),
      updated_at = ts(3),
      user = list(login = "alice"),
      requested_reviewers = list()
    )
  )

  result <- with_mocked_bindings(
    # Use 30-day window; review was submitted 60 days ago
    summarize_pr_activity_by_user("org/repo", days = 30, use_cache = FALSE),
    fetch_pull_requests_since = function(...) pulls,
    fetch_pull_request_reviews = function(...) {
      list(
        list(
          submitted_at = ts(60),
          state = "APPROVED",
          user = list(login = "bob")
        )
      )
    }
  )

  # "bob"'s review is outside the window — must not be counted
  expect_false("bob" %in% result$user)
})

test_that("summarize_pr_activity_by_user skips review fetch for PR with non-numeric number", {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  ts <- function(days_ago) format(now - days_ago * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pulls <- list(
    list(
      number = "not-a-number",
      state = "open",
      created_at = ts(10),
      updated_at = ts(8),
      user = list(login = "alice"),
      requested_reviewers = list()
    )
  )

  review_calls <- 0L

  result <- with_mocked_bindings(
    summarize_pr_activity_by_user("org/repo", days = 365, use_cache = FALSE),
    fetch_pull_requests_since = function(...) pulls,
    fetch_pull_request_reviews = function(...) {
      review_calls <<- review_calls + 1L
      list()
    }
  )

  # Review fetch must be skipped entirely for bad PR numbers
  expect_equal(review_calls, 0L)
  alice <- result[result$user == "alice", , drop = FALSE]
  expect_equal(alice$prs_opened, 1L)
  expect_equal(alice$prs_reviewed, 0L)
})

test_that("summarize_github_repos renders lock icon for private repos", {
  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(...) list(private = TRUE),
    fetch_releases = function(...) list(),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_match(result$repo, "\U0001F512")
  expect_match(result$repo, "Private repository")
  expect_match(result$repo, "org/repo")
})

test_that("summarize_github_repos defaults is_private to FALSE when metadata is NULL", {
  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(...) NULL,
    fetch_releases = function(...) list(),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) list(issues_snapshot = list(open = 0L, closed = 0L), issues_90day = list(opened = 0L, closed = 0L)),
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  # No lock icon — should render as a plain public link
  expect_false(grepl("\U0001F512", result$repo))
  expect_match(result$repo, "org/repo")
})

# -- safe_gh rate-limit sentinel ----------------------------------------------

test_that("safe_gh returns gh_rate_limited sentinel for rate-limit 403 when flag is TRUE", {
  rate_limit_err <- structure(
    class = c("http_error_403", "error", "condition"),
    list(message = "API rate limit exceeded for search")
  )

  result <- suppressWarnings(
    gh.dash:::safe_gh(
      function(...) stop(rate_limit_err),
      .return_rate_limit_sentinel = TRUE
    )
  )

  expect_s3_class(result, "gh_rate_limited")
})

test_that("safe_gh returns NULL for rate-limit 403 when flag is FALSE (default)", {
  rate_limit_err <- structure(
    class = c("http_error_403", "error", "condition"),
    list(message = "API rate limit exceeded for search")
  )

  result <- suppressWarnings(
    gh.dash:::safe_gh(function(...) stop(rate_limit_err))
  )

  expect_null(result)
})

test_that("safe_gh emits rate-limit warning for rate-limit 403", {
  rate_limit_err <- structure(
    class = c("http_error_403", "error", "condition"),
    list(message = "API rate limit exceeded for search")
  )

  expect_warning(
    gh.dash:::safe_gh(function(...) stop(rate_limit_err)),
    "rate limit"
  )
})

test_that("safe_gh returns NULL with permission warning for non-rate-limit 403", {
  perm_err <- structure(
    class = c("http_error_403", "error", "condition"),
    list(message = "Forbidden")
  )

  result <- suppressWarnings(gh.dash:::safe_gh(function(...) stop(perm_err)))

  expect_null(result)
  expect_warning(
    gh.dash:::safe_gh(function(...) stop(perm_err)),
    "permission denied"
  )
})

test_that("safe_gh does not include rate-limit text in permission-denied warning", {
  perm_err <- structure(
    class = c("http_error_403", "error", "condition"),
    list(message = "Forbidden")
  )

  warn_msg <- tryCatch(
    gh.dash:::safe_gh(function(...) stop(perm_err)),
    warning = function(w) conditionMessage(w)
  )

  expect_match(warn_msg, "permission denied", ignore.case = TRUE)
  expect_false(grepl("rate limit", warn_msg, ignore.case = TRUE))
})

# -- fetch_issue_counts --------------------------------------------------------

test_that("fetch_issue_counts returns correct counts on successful GraphQL response", {
  mock_response <- list(
    data = list(
      open_total   = list(issueCount = 10L),
      closed_total = list(issueCount = 42L),
      o90          = list(issueCount = 3L),
      c90          = list(issueCount = 7L)
    )
  )

  result <- with_mocked_bindings(
    gh.dash:::fetch_issue_counts("org", "repo", token = NULL),
    safe_gh = function(...) mock_response
  )

  expect_equal(result$issues_snapshot$open, 10L)
  expect_equal(result$issues_snapshot$closed, 42L)
  expect_null(result$issues_snapshot$reason)
  expect_equal(result$issues_90day$opened, 3L)
  expect_equal(result$issues_90day$closed, 7L)
  expect_null(result$issues_90day$reason)
})

test_that("fetch_issue_counts maps missing issueCount fields to NA_integer_", {
  mock_response <- list(
    data = list(
      open_total   = list(issueCount = 5L),
      closed_total = list(), # issueCount absent
      o90          = list(issueCount = 1L),
      c90          = list() # issueCount absent
    )
  )

  result <- with_mocked_bindings(
    gh.dash:::fetch_issue_counts("org", "repo", token = NULL),
    safe_gh = function(...) mock_response
  )

  expect_equal(result$issues_snapshot$open, 5L)
  expect_true(is.na(result$issues_snapshot$closed))
  expect_equal(result$issues_90day$opened, 1L)
  expect_true(is.na(result$issues_90day$closed))
})

test_that("fetch_issue_counts returns rate_limited reason when sentinel is returned", {
  result <- with_mocked_bindings(
    gh.dash:::fetch_issue_counts("org", "repo", token = NULL),
    safe_gh = function(...) structure(list(), class = "gh_rate_limited")
  )

  expect_true(is.na(result$issues_snapshot$open))
  expect_true(is.na(result$issues_snapshot$closed))
  expect_equal(result$issues_snapshot$reason, "rate_limited")
  expect_true(is.na(result$issues_90day$opened))
  expect_true(is.na(result$issues_90day$closed))
  expect_equal(result$issues_90day$reason, "rate_limited")
})

test_that("fetch_issue_counts returns unavailable reason when safe_gh returns NULL", {
  result <- with_mocked_bindings(
    gh.dash:::fetch_issue_counts("org", "repo", token = NULL),
    safe_gh = function(...) NULL
  )

  expect_true(is.na(result$issues_snapshot$open))
  expect_true(is.na(result$issues_snapshot$closed))
  expect_equal(result$issues_snapshot$reason, "unavailable")
  expect_true(is.na(result$issues_90day$opened))
  expect_true(is.na(result$issues_90day$closed))
  expect_equal(result$issues_90day$reason, "unavailable")
})

test_that("fetch_issue_counts passes owner/repo/token through to safe_gh via GraphQL", {
  captured <- list()

  with_mocked_bindings(
    gh.dash:::fetch_issue_counts("myorg", "myrepo", token = "tok123"),
    safe_gh = function(fun, ...) {
      captured <<- list(...)
      list(data = list(
        open_total   = list(issueCount = 0L),
        closed_total = list(issueCount = 0L),
        o90          = list(issueCount = 0L),
        c90          = list(issueCount = 0L)
      ))
    }
  )

  expect_equal(captured[[1]], "POST /graphql")
  expect_match(captured$query, "repo:myorg/myrepo")
  expect_equal(captured$.token, "tok123")
  expect_true(isTRUE(captured$.return_rate_limit_sentinel))
})

# -- format_issue_summary ------------------------------------------------------

test_that("format_issue_summary returns link to issues page", {
  result <- gh.dash:::format_issue_summary("org", "repo", list(open = 5L, closed = 12L), list(opened = 3L, closed = 7L))
  expect_match(result, 'href="https://github.com/org/repo/issues"')
})

test_that("format_issue_summary tooltip shows 90-day opened and closed counts", {
  result <- gh.dash:::format_issue_summary("org", "repo", list(open = 5L, closed = 12L), list(opened = 3L, closed = 7L))
  expect_match(result, "3 opened / 7 closed in past 90 days")
})

test_that("format_issue_summary shows total open count / total closed count as link text", {
  result <- gh.dash:::format_issue_summary("org", "repo", list(open = 5L, closed = 12L), list(opened = 3L, closed = 7L))
  expect_match(result, ">5 / 12<")
})

test_that("format_issue_summary shows 0 / 0 when all counts are zero", {
  result <- gh.dash:::format_issue_summary("org", "repo", list(open = 0L, closed = 0L), list(opened = 0L, closed = 0L))
  expect_match(result, ">0 / 0<")
})

test_that("format_issue_summary shows Unavailable with generic message when reason is absent", {
  result <- gh.dash:::format_issue_summary(
    "org", "repo",
    list(open = NA_integer_, closed = NA_integer_),
    list(opened = NA_integer_, closed = NA_integer_)
  )
  expect_match(result, ">Unavailable<")
  expect_match(result, "Issue data unavailable")
  expect_no_match(result, "rate limit")
})

test_that("format_issue_summary shows rate-limit message when reason is rate_limited", {
  result <- gh.dash:::format_issue_summary(
    "org", "repo",
    list(open = NA_integer_, closed = NA_integer_, reason = "rate_limited"),
    list(opened = NA_integer_, closed = NA_integer_, reason = "rate_limited")
  )
  expect_match(result, ">Unavailable<")
  expect_match(result, "rate limit reached")
})

test_that("summarize_github_repos includes issue_summary column", {
  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(...) list(),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) {
      list(
        issues_snapshot = list(open = 4L, closed = 17L),
        issues_90day    = list(opened = 2L, closed = 5L)
      )
    },
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_true("issue_summary" %in% names(result))
  expect_match(result$issue_summary, 'href="https://github.com/org/repo/issues"')
  expect_match(result$issue_summary, ">4 / 17<")
  expect_match(result$issue_summary, "2 opened / 5 closed in past 90 days")
})

test_that("format_issue_summary shows Unavailable with generic message when reason is unavailable", {
  result <- gh.dash:::format_issue_summary(
    "org", "repo",
    list(open = NA_integer_, closed = NA_integer_, reason = "unavailable"),
    list(opened = NA_integer_, closed = NA_integer_, reason = "unavailable")
  )
  expect_match(result, ">Unavailable<")
  expect_match(result, "Issue data unavailable")
  expect_no_match(result, "rate limit")
})

test_that("summarize_github_repos issue_summary shows Unavailable when fetch_issue_counts fails", {
  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(...) list(),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) {
      list(
        issues_snapshot = list(open = NA_integer_, closed = NA_integer_, reason = "unavailable"),
        issues_90day    = list(opened = NA_integer_, closed = NA_integer_, reason = "unavailable")
      )
    },
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_match(result$issue_summary, ">Unavailable<")
  expect_match(result$issue_summary, "Issue data unavailable")
  expect_no_match(result$issue_summary, "rate limit")
})

test_that("summarize_github_repos issue_summary shows rate-limit message when fetch_issue_counts is rate-limited", {
  result <- with_mocked_bindings(
    summarize_github_repos("org/repo"),
    fetch_repo_metadata = function(...) list(private = FALSE),
    fetch_releases = function(...) list(),
    fetch_open_milestones = function(...) list(),
    fetch_open_prs = function(...) 0L,
    fetch_issue_counts = function(...) {
      list(
        issues_snapshot = list(open = NA_integer_, closed = NA_integer_, reason = "rate_limited"),
        issues_90day    = list(opened = NA_integer_, closed = NA_integer_, reason = "rate_limited")
      )
    },
    fetch_branch_comparison = function(...) list(ahead_by = 0, behind_by = 0)
  )

  expect_match(result$issue_summary, ">Unavailable<")
  expect_match(result$issue_summary, "rate limit reached")
})
