#' Render a local gh.dash HTML report
#'
#' Renders the package status report locally using the gh.dash report template.
#'
#' @param packages Character vector of repository slugs (e.g. "org/repo").
#' @param output_dir Directory where the report should be written.
#' @param output_file Output filename for the rendered report.
#' @param title Title for the report.
#' @param token GitHub personal access token (optional). For different
#'   credentials by owner, pass a list with `default` and `owners` (a named
#'   character vector of tokens keyed by owner). The default token is also used
#'   for the qualification registry.
#' @param qualification_registry_url URL or file path to the qualification registry CSV (optional).
#' @param pr_activity_days Number of days to include in PR activity summaries (default: 365).
#' @param clean Whether to clean intermediate files after rendering.
#' @param tabs Character vector specifying which tabs to include and their order.
#'   Valid values are `"repo-status"`, `"pr-activity"`, and `"quality"`. The first
#'   tab in the vector becomes the initially-active tab. Defaults to all three
#'   tabs. If `"quality"` is included, the Quality API calls are performed;
#'   otherwise they are skipped.
#' @param pr_review_method PR review retrieval method: `"rest"` (default) or
#'   experimental `"graphql"` batching, which bypasses the disk review cache.
#'
#' @return The path to the rendered HTML report (invisibly).
#' @export
render_dash <- function(
  packages,
  output_dir = "report",
  output_file = "index.html",
  title = "Package",
  token = NULL,
  qualification_registry_url = NULL,
  pr_activity_days = 365,
  clean = TRUE,
  tabs = c("repo-status", "pr-activity", "quality"),
  pr_review_method = c("rest", "graphql")
) {
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    stop("Package 'rmarkdown' is required to render the report.", call. = FALSE)
  }

  if (missing(packages) || is.null(packages)) {
    packages <- character(0)
  }

  packages <- as.character(packages)
  packages <- trimws(packages)
  packages <- packages[nzchar(packages)]
  pr_activity_days <- validate_lookback_days(pr_activity_days)
  pr_review_method <- match.arg(pr_review_method)

  valid_tabs <- c("repo-status", "pr-activity", "quality")
  tabs <- as.character(tabs)
  tabs <- unique(tabs)
  if (length(tabs) == 0L) {
    stop("'tabs' must be a non-empty character vector.", call. = FALSE)
  }
  invalid_tabs <- setdiff(tabs, valid_tabs)
  if (length(invalid_tabs) > 0L) {
    stop(sprintf(
      "Invalid tab(s): %s. Valid values are: %s.",
      paste(invalid_tabs, collapse = ", "),
      paste(valid_tabs, collapse = ", ")
    ), call. = FALSE)
  }

  report_path <- system.file("report", "package_status_report.Rmd", package = "gh.dash")
  if (!nzchar(report_path)) {
    stop("Could not locate gh.dash report template.", call. = FALSE)
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  rmarkdown::render(
    input = report_path,
    output_dir = output_dir,
    output_file = output_file,
    params = list(
      token = token,
      title = title,
      packageList = packages,
      qualification_registry_url = qualification_registry_url,
      pr_activity_days = pr_activity_days,
      tabs = tabs,
      pr_review_method = pr_review_method
    ),
    clean = clean
  )

  output_path <- normalizePath(file.path(output_dir, output_file), mustWork = FALSE)
  invisible(output_path)
}