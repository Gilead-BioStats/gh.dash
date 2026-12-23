pr_activity_request <- function(...) {
  metrics <- getOption("gh.dash.pr_metrics")
  started <- proc.time()[["elapsed"]]
  if (is.environment(metrics)) {
    metrics$calls <- (metrics$calls %||% 0L) + 1L
    on.exit({
      metrics$seconds <- (metrics$seconds %||% 0) +
        proc.time()[["elapsed"]] - started
    })
  }
  result <- tryCatch(gh::gh(...), error = function(err) {
    if (is.environment(metrics)) {
      metrics$errors <- (metrics$errors %||% 0L) + 1L
      if (grepl("rate limit", conditionMessage(err), ignore.case = TRUE)) {
        metrics$rate_limits <- (metrics$rate_limits %||% 0L) + 1L
      }
    }
    stop(err)
  })
  args <- list(...)
  if (is.environment(metrics) && length(args) &&
      identical(args[[1]], "POST /graphql") && length(result$errors)) {
    metrics$errors <- (metrics$errors %||% 0L) + 1L
    error_text <- paste(unlist(result$errors, use.names = FALSE), collapse = " ")
    if (grepl("rate.?limit", error_text, ignore.case = TRUE)) {
      metrics$rate_limits <- (metrics$rate_limits %||% 0L) + 1L
    }
  }
  if (is.environment(metrics) && !is.null(result$data$rateLimit$cost)) {
    metrics$graphql_cost <- (metrics$graphql_cost %||% 0L) + result$data$rateLimit$cost
  }
  result
}

fetch_pull_request_reviews_batch <- function(pulls, token, batch_size = 20L) {
  if (!length(pulls)) return(list())
  ids <- vapply(pulls, function(pr) pr$node_id %||% "", character(1))
  if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) {
    stop("GraphQL review batching requires unique PR node IDs.", call. = FALSE)
  }
  collected <- rep(list(list()), length(ids))
  cursors <- rep(list(NULL), length(ids))
  pending <- seq_along(ids)

  while (length(pending)) {
    batch <- utils::head(pending, batch_size)
    variables <- list()
    fields <- declarations <- character(length(batch))
    for (j in seq_along(batch)) {
      i <- batch[[j]]
      declarations[[j]] <- sprintf("$id%d: ID!, $cursor%d: String", j, j)
      variables[[paste0("id", j)]] <- ids[[i]]
      if (!is.null(cursors[[i]])) variables[[paste0("cursor", j)]] <- cursors[[i]]
      fields[[j]] <- sprintf(
        'p%d: node(id: $id%d) { ... on PullRequest {
          reviews(first: 100, after: $cursor%d) {
            nodes { author { login __typename } submittedAt state }
            pageInfo { hasNextPage endCursor }
          }
        } }', j, j, j
      )
    }
    query <- sprintf("query(%s) { %s rateLimit { cost } }",
                     paste(declarations, collapse = ", "), paste(fields, collapse = "\n"))
    result <- pr_activity_request("POST /graphql", query = query,
                                  variables = variables, .token = token)
    if (length(result$errors) || is.null(result$data)) {
      stop("GraphQL review batch failed; partial results were discarded.", call. = FALSE)
    }

    completed <- integer(0)
    for (j in seq_along(batch)) {
      i <- batch[[j]]
      reviews <- result$data[[paste0("p", j)]]$reviews
      if (is.null(reviews) || !is.list(reviews$nodes) ||
          is.null(reviews$pageInfo$hasNextPage) ||
          !is.logical(reviews$pageInfo$hasNextPage) ||
          length(reviews$pageInfo$hasNextPage) != 1L ||
          is.na(reviews$pageInfo$hasNextPage) || any(vapply(reviews$nodes, function(review) {
            !is.list(review) ||
              !all(c("author", "submittedAt", "state") %in% names(review))
          }, logical(1)))) {
        stop("GraphQL review batch returned unavailable or incomplete data.", call. = FALSE)
      }
      collected[[i]] <- c(collected[[i]], lapply(reviews$nodes, function(review) {
        login <- review$author$login %||% ""
        if (identical(review$author$`__typename`, "Bot") &&
            nzchar(login) && !endsWith(login, "[bot]")) {
          login <- paste0(login, "[bot]")
        }
        list(user = list(login = login),
             submitted_at = review$submittedAt, state = review$state)
      }))
      if (isTRUE(reviews$pageInfo$hasNextPage)) {
        cursor <- reviews$pageInfo$endCursor
        if (is.null(cursor) || !is.character(cursor) || length(cursor) != 1L ||
            is.na(cursor) || !nzchar(cursor) || identical(cursor, cursors[[i]])) {
          stop("GraphQL review pagination did not advance.", call. = FALSE)
        }
        cursors[[i]] <- cursor
      } else {
        completed <- c(completed, i)
      }
    }
    pending <- setdiff(pending, completed)
  }
  collected
}
