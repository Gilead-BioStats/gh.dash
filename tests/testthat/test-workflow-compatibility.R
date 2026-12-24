test_that("workflow parameters support old and current report templates", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  workflow <- testthat::test_path("..", "..", ".github", "workflows", "render-report-reusable.yaml")
  skip_if_not(file.exists(workflow))
  lines <- readLines(workflow, warn = FALSE)
  first <- grep("^[[:space:]]*template_params <-", lines)
  last <- grep("^[[:space:]]*rmarkdown::render\\(", lines)
  expect_length(first, 1L)
  expect_length(last, 1L)
  configure <- parse(text = lines[first:(last - 1L)])

  template <- tempfile(fileext = ".Rmd")
  on.exit(unlink(c(template, sub("\\.Rmd$", ".html", template))), add = TRUE)
  make_template <- function(extra = character()) {
    writeLines(c("---", "output: html_document", "params:", "  token: NULL",
                 extra, "---", "Report"), template)
  }
  configure_params <- function(method = "rest", owner = "") {
    old_method <- Sys.getenv("GH_DASH_PR_REVIEW_METHOD", unset = NA_character_)
    on.exit(if (is.na(old_method)) Sys.unsetenv("GH_DASH_PR_REVIEW_METHOD") else
      Sys.setenv(GH_DASH_PR_REVIEW_METHOD = old_method), add = TRUE)
    Sys.setenv(GH_DASH_PR_REVIEW_METHOD = method)
    env <- new.env(parent = globalenv())
    env$report_template <- template
    env$report_params <- list(token = "token")
    env$owner <- owner
    env$owner_token <- "owner-token"
    eval(configure, env)
    env$report_params
  }

  make_template()
  expect_identical(configure_params(), list(token = "token"))
  expect_true(file.exists(rmarkdown::render(
    template, params = configure_params(), quiet = TRUE
  )))
  expect_error(configure_params("graphql"), "does not support pr-review-method")
  expect_error(configure_params(owner = "example"), "does not support owner-specific tokens")

  make_template(c("  pr_review_method: rest", "  ownerTokens: NULL"))
  expect_identical(
    configure_params("graphql", "example"),
    list(token = "token", pr_review_method = "graphql",
         ownerTokens = c(example = "owner-token"))
  )
  expect_true(file.exists(rmarkdown::render(
    template, params = configure_params("graphql", "example"), quiet = TRUE
  )))
})

test_that("workflow selects the requested package ref for every caller", {
  skip_if_not_installed("yaml")
  workflow <- testthat::test_path("..", "..", ".github", "workflows", "render-report-reusable.yaml")
  skip_if_not(file.exists(workflow))
  steps <- yaml::read_yaml(workflow)$jobs$render$steps
  condition <- function(name) {
    step <- Filter(function(x) identical(x$name, name), steps)
    expect_length(step, 1L)
    step[[1]][["if"]]
  }
  local_condition <- condition("Install gh.dash from local checkout")
  github_condition <- condition("Install gh.dash from GitHub")
  evaluate <- function(expression, repository, ref) {
    expression <- sub("^\\$\\{\\{\\s*", "", expression)
    expression <- sub("\\s*\\}\\}$", "", expression)
    expression <- gsub("github.repository", dQuote(repository, q = FALSE), expression, fixed = TRUE)
    expression <- gsub("inputs.package-ref", dQuote(ref, q = FALSE), expression, fixed = TRUE)
    expression <- gsub("&&", "&", expression, fixed = TRUE)
    expression <- gsub("||", "|", expression, fixed = TRUE)
    eval(parse(text = expression), envir = baseenv())
  }
  for (repository in c("Gilead-BioStats/gh.dash", "other/dashboard")) {
    for (ref in c("", "v1.1.0")) {
      local <- repository == "Gilead-BioStats/gh.dash" && ref == ""
      expect_identical(evaluate(local_condition, repository, ref), local)
      expect_identical(evaluate(github_condition, repository, ref), !local)
    }
  }
})
