review_page <- function(reviews = list(), more = FALSE, cursor = NULL) {
  list(reviews = list(nodes = reviews,
                      pageInfo = list(hasNextPage = more, endCursor = cursor)))
}

test_that("GraphQL reviews batch PRs and paginate each connection independently", {
  calls <- list()
  local_mocked_bindings(
    pr_activity_request = function(...) {
      args <- list(...)
      calls[[length(calls) + 1L]] <<- args
      if (length(calls) == 1L) {
        return(list(data = list(
          p1 = review_page(list(list(author = list(login = "alice"),
                                     submittedAt = "2026-01-01T12:00:00Z", state = "APPROVED")),
                           more = TRUE, cursor = "next"),
          p2 = review_page()
        )))
      }
      if (length(calls) == 2L) {
        return(list(data = list(
          p1 = review_page(list(list(author = NULL, submittedAt = NULL, state = "PENDING"))),
          p2 = review_page()
        )))
      }
      list(data = list(p1 = review_page()))
    },
    .package = "gh.dash"
  )
  result <- gh.dash:::fetch_pull_request_reviews_batch(
    list(list(node_id = "one"), list(node_id = "two"), list(node_id = "three")),
    token = "fixture", batch_size = 2L
  )
  expect_length(calls, 2L)
  expect_identical(calls[[1]]$.token, "fixture")
  expect_identical(calls[[2]]$variables$id1, "one")
  expect_identical(calls[[2]]$variables$cursor1, "next")
  expect_identical(calls[[2]]$variables$id2, "three")
  expect_null(calls[[2]]$variables$cursor2)
  expect_length(result[[1]], 2L)
  expect_identical(result[[1]][[1]]$user$login, "alice")
  expect_identical(result[[1]][[2]]$user$login, "")
  expect_identical(result[[2]], list())
})

test_that("GraphQL request bodies contain IDs and cursors in variables", {
  requests <- list()
  local_mocked_bindings(
    gh_make_request = function(req) {
      requests[[length(requests) + 1L]] <<- req
      NULL
    },
    gh_process_response = function(raw, req) {
      if (length(requests) == 1L) {
        return(list(data = list(
          p1 = review_page(more = TRUE, cursor = "next"),
          p2 = review_page()
        )))
      }
      list(data = list(p1 = review_page()))
    },
    .package = "gh"
  )

  gh.dash:::fetch_pull_request_reviews_batch(
    list(list(node_id = "one"), list(node_id = "two")), token = "fixture"
  )
  expect_identical(requests[[1]]$body$variables, list(id1 = "one", id2 = "two"))
  expect_identical(requests[[2]]$body$variables, list(id1 = "one", cursor1 = "next"))
  expect_false("id1" %in% names(requests[[1]]$body))
})

test_that("GraphQL rejects partial, unavailable and stalled responses without caching", {
  responses <- list(
    list(data = list(p1 = review_page()), errors = list(list(message = "denied"))),
    list(data = list(p1 = NULL)),
    list(data = list(p1 = list(reviews = list(pageInfo = list(hasNextPage = FALSE))))),
    list(data = list(p1 = review_page(more = TRUE))),
    list(data = list(p1 = review_page(more = TRUE, cursor = "same")))
  )
  for (response in responses) {
    local_mocked_bindings(
      pr_activity_request = function(...) response,
      .package = "gh.dash"
    )
    expect_error(
      gh.dash:::fetch_pull_request_reviews_batch(list(list(node_id = "one")), "fixture"),
      "partial|incomplete|pagination"
    )
  }
})

test_that("REST and GraphQL retain the same PR activity semantics", {
  stamp <- format(Sys.Date(), "%Y-%m-%dT12:00:00Z")
  old <- format(Sys.Date() - 400L, "%Y-%m-%dT12:00:00Z")
  pulls <- list(
    list(number = 1L, node_id = "one", user = list(login = "author"),
         created_at = stamp, updated_at = stamp, state = "open",
         requested_reviewers = list(list(login = "pending"))),
    list(number = 2L, node_id = "two", user = list(login = "old-author"),
         created_at = old, updated_at = stamp, state = "closed")
  )
  raw_reviews <- list(
    list(
      list(author = list(login = "reviewer"), submittedAt = stamp, state = "APPROVED"),
      list(author = list(login = "reviewer"), submittedAt = stamp, state = "COMMENTED"),
      list(author = list(login = "pending"), submittedAt = stamp, state = "PENDING"),
      list(author = list(login = "stale"), submittedAt = old, state = "APPROVED"),
      list(author = list(login = "review-bot", `__typename` = "Bot"),
           submittedAt = stamp, state = "COMMENTED"),
      list(author = NULL, submittedAt = stamp, state = "DISMISSED")
    ),
    list(list(author = list(login = "reviewer"), submittedAt = stamp, state = "CHANGES_REQUESTED"))
  )
  local_mocked_bindings(
    fetch_pull_requests_since = function(...) pulls,
    fetch_pull_request_reviews = function(owner, repo, pull_number, token) {
      lapply(raw_reviews[[pull_number]], function(x) {
        author <- x$author
        if (identical(author$`__typename`, "Bot")) author$login <- paste0(author$login, "[bot]")
        list(user = author, submitted_at = x$submittedAt, state = x$state)
      })
    },
    pr_activity_request = function(...) {
      list(data = list(p1 = review_page(raw_reviews[[1]]),
                       p2 = review_page(raw_reviews[[2]])))
    },
    read_pr_review_cache = function(...) stop("GraphQL must not read the disk cache"),
    write_pr_review_cache = function(...) stop("GraphQL must not write the disk cache"),
    .package = "gh.dash"
  )
  rest <- summarize_pr_activity_by_user("org/repo", use_cache = FALSE)
  graphql <- summarize_pr_activity_by_user("org/repo", review_method = "graphql")
  expect_identical(graphql, rest)
  expect_equal(graphql$prs_reviewed[graphql$user == "reviewer"], 2L)
  expect_false(any(c("stale", "old-author") %in% graphql$user))
  expect_equal(graphql$prs_pending_review[graphql$user == "pending"], 1L)
  expect_equal(graphql$prs_reviewed[graphql$user == "review-bot[bot]"], 1L)
})

test_that("GraphQL propagates request errors and validates node IDs", {
  local_mocked_bindings(
    pr_activity_request = function(...) stop("rate limit exceeded"),
    .package = "gh.dash"
  )
  expect_error(gh.dash:::fetch_pull_request_reviews_batch(list(list(node_id = "one")), "fixture"),
               "rate limit")
  expect_error(gh.dash:::fetch_pull_request_reviews_batch(list(list()), "fixture"), "node IDs")
})

test_that("PR metrics count requests and errors without changing responses", {
  metrics <- new.env(parent = emptyenv())
  old <- options(gh.dash.pr_metrics = metrics)
  on.exit(options(old))
  local_mocked_bindings(
    gh = function(...) list(data = list(rateLimit = list(cost = 2L))),
    .package = "gh"
  )
  expect_equal(gh.dash:::pr_activity_request("POST /graphql")$data$rateLimit$cost, 2L)
  expect_equal(metrics$calls, 1L)
  expect_equal(metrics$graphql_cost, 2L)
  local_mocked_bindings(gh = function(...) stop("rate limit"), .package = "gh")
  expect_error(gh.dash:::pr_activity_request("POST /graphql"), "rate limit")
  expect_equal(metrics$calls, 2L)
  expect_equal(metrics$errors, 1L)
  expect_equal(metrics$rate_limits, 1L)
})

test_that("PR metrics count GraphQL error payloads once per failed response", {
  metrics <- new.env(parent = emptyenv())
  old <- options(gh.dash.pr_metrics = metrics)
  on.exit(options(old))
  response <- list(data = list(), errors = list(
    list(message = "denied"), list(type = "RATE_LIMITED")
  ))
  local_mocked_bindings(gh = function(...) response, .package = "gh")
  expect_identical(gh.dash:::pr_activity_request("POST /graphql"), response)
  expect_equal(metrics$calls, 1L)
  expect_equal(metrics$errors, 1L)
  expect_equal(metrics$rate_limits, 1L)

  response$errors <- list(list(message = "permission denied"))
  expect_identical(gh.dash:::pr_activity_request("POST /graphql"), response)
  expect_equal(metrics$errors, 2L)
  expect_equal(metrics$rate_limits, 1L)
  expect_error(gh.dash:::fetch_pull_request_reviews_batch(list(list(node_id = "one")), "fixture"),
               "partial results")
  expect_equal(metrics$errors, 3L)
})

test_that("render_dash passes the requested review method and rejects invalid methods", {
  skip_if_not_installed("rmarkdown")
  captured <- NULL
  local_mocked_bindings(
    render = function(..., params) {
      captured <<- params
      invisible(NULL)
    },
    .package = "rmarkdown"
  )
  render_dash("org/repo", output_dir = tempdir(), pr_review_method = "graphql")
  expect_identical(captured$pr_review_method, "graphql")
  expect_error(render_dash("org/repo", pr_review_method = "invalid"), "arg")
})
