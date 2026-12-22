# SPDX-License-Identifier: MIT
# Organization: MathOpenTools
# Copyright (c) 2026 Enrique Pérez Herrero

# Without an account, the OEIS shows only the first 100 results.
.MAX_RESULTS <- 100L
.SORT_ORDERS <- c(
  "relevance", "references", "number", "modified", "created"
)

#' Search the OEIS
#'
#' Searches the OEIS by text, keyword, author or terms. The results come
#' complete from a single request: reading their fields needs no other one,
#' except for the b-file and the graph.
#'
#' The OEIS asks robots not to use its search, so avoid calling this function
#' in long loops.
#'
#' @param query A string in the OEIS search syntax, such as
#'   `"keyword:core fibonacci"`, or a vector of consecutive integer terms
#'   (numeric or `gmp::bigz`), such as `c(1, 2, 5, 14, 42)`.
#' @param limit Maximum number of results, from 1 to 100. The OEIS shows no
#'   more without an account.
#' @param sort Order of the results: `"relevance"`, `"references"`,
#'   `"number"`, `"modified"` or `"created"`.
#' @param timeout Numeric timeout in seconds for each request
#'
#' @return A list of `Sequence` objects of class `"oeis_search"`, empty if
#'   nothing matches. `as.data.frame()` turns it into a data frame with the
#'   columns `id`, `name` and `data` (the terms, as comma-separated text). It
#'   is an error if the OEIS finds too many results to show any.
#'
#' @examplesIf oeis_available()
#' catalan <- oeis_search(c(1, 2, 5, 14, 42), limit = 3)
#' catalan
#' catalan[[1]]$name
#' as.data.frame(catalan)
#'
#' @export
oeis_search <- function(query, limit = 10, sort = "relevance", timeout = 10) {
  text <- .format_query(query)
  if (!.is_whole_number(limit) || limit < 1 || limit > .MAX_RESULTS) {
    stop("`limit` must be an integer from 1 to ", .MAX_RESULTS)
  }
  if (!is.character(sort) || length(sort) != 1 || !sort %in% .SORT_ORDERS) {
    stop("`sort` must be one of: ", toString(.SORT_ORDERS))
  }

  url <- paste0(
    OEIS_URL, "/search?q=",
    utils::URLencode(enc2utf8(text), reserved = TRUE)
  )
  json_url <- paste0(
    url, "&n=", as.integer(limit), "&sort=", sort, "&fmt=json"
  )
  records <- .parse_oeis_json(.oeis_get_text(json_url, timeout = timeout))

  # The JSON is null both for no results and for too many; only the text
  # format tells them apart.
  if (length(records) == 0) {
    answer <- .oeis_get_text(paste0(url, "&fmt=text"), timeout = timeout)
    if (grepl("Too many results", answer, fixed = TRUE)) {
      stop("Too many results; narrow the search: ", text, call. = FALSE)
    }
  }

  records <- utils::head(records, as.integer(limit))
  results <- lapply(records, function(record) {
    .new_sequence(sprintf("A%06d", as.integer(record$number)), record)
  })
  structure(as.list(results), class = "oeis_search")
}

# One finite number without decimals.
#' @noRd
.is_whole_number <- function(x) {
  is.numeric(x) && length(x) == 1 && is.finite(x) && x == trunc(x)
}

# Query as text, with integer terms joined by commas.
#' @noRd
.format_query <- function(query) {
  if (is.character(query) && length(query) == 1 && !is.na(query)) {
    text <- trimws(query)
  } else if (gmp::is.bigz(query) || is.numeric(query)) {
    if (anyNA(query) || (is.numeric(query) && any(query != trunc(query)))) {
      stop("The terms of `query` must be integers")
    }
    text <- paste(as.character(gmp::as.bigz(query)), collapse = ",")
  } else {
    stop("`query` must be a string or a vector of integers")
  }
  if (!nzchar(text)) {
    stop("`query` is empty")
  }
  text
}

#' @export
`[.oeis_search` <- function(x, i) {
  structure(unclass(x)[i], class = "oeis_search")
}

#' @export
print.oeis_search <- function(x, ...) {
  cat("OEIS search:", length(x), "results\n")
  for (seq in unclass(x)) {
    cat(strtrim(paste0(seq$id, "  ", seq$name), getOption("width")), "\n",
      sep = ""
    )
  }
  invisible(x)
}

#' @export
as.data.frame.oeis_search <- function(x, ...) {
  field <- function(name) {
    vapply(unclass(x), function(seq) seq[[name]], character(1))
  }
  data.frame(
    id = field("id"),
    name = field("name"),
    data = field("data_raw"),
    stringsAsFactors = FALSE
  )
}
