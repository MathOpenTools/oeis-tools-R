# SPDX-License-Identifier: MIT
# Organization: MathOpenTools
# Copyright (c) 2026 Enrique Pérez Herrero
`%||%` <- function(x, y) if (is.null(x)) y else x

.MONTH_ABBR <- c(
  "jan", "feb", "mar", "apr", "may", "jun",
  "jul", "aug", "sep", "oct", "nov", "dec"
)

#' OEIS Sequence Class
#'
#' Fetches an OEIS entry over the internet. Its b-file (`bfile`) is
#' downloaded the first time it is used.
#'
#' @param oeis_id Character string (e.g., "A000045")
#'
#' @return An object of class "Sequence", with these fields:
#'
#' - `id`, `m_id`, `n_id`: A-number, and the old M and N numbers or `NULL`.
#' - `name`, `author`, `keyword`, `offset`, `revision`.
#' - `data`: terms of the entry, as a `gmp::bigz` vector; `data_raw`, the
#'   same as text.
#' - `comment`, `reference`, `references`, `formula`, `example`, `maple`,
#'   `mathematica`, `program`, `xref`, `ext` (extensions, such as credits for
#'   new terms or corrections): text, with one item per line.
#' - `link`: links in Markdown.
#' - `time`, `created`: dates of the last change and of creation, or `NULL`.
#' - `bfile`: the [BFile()] of the sequence.
#' - `json`: the record as the OEIS returns it.
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' fib$name
#'
#' @export
Sequence <- function(oeis_id) {
  if (!check_id(oeis_id)) {
    stop("Invalid OEIS ID: ", oeis_id)
  }

  url <- oeis_url(oeis_id, fmt = "json")
  text <- .oeis_get_text(url)
  json_data <- .parse_oeis_json(text)
  if (length(json_data) == 0) {
    stop("No OEIS entry found for ", oeis_id, call. = FALSE)
  }
  .new_sequence(oeis_id, json_data[[1]])
}

# Parse the JSON of the OEIS search API: a list of records, or NULL.
#' @noRd
.parse_oeis_json <- function(text) {
  jsonlite::fromJSON(text, simplifyDataFrame = FALSE, simplifyVector = TRUE)
}

# Build a Sequence from an OEIS JSON record, without a request.
#' @noRd
.new_sequence <- function(oeis_id, seq_data) {
  seq <- new.env(parent = emptyenv())
  seq$id <- oeis_id
  seq$json <- seq_data

  seq$data_raw <- seq_data$data %||% ""
  seq$data <- .parse_data_values(seq$data_raw)
  seq$name <- seq_data$name %||% ""
  seq$comment <- .join_field(seq_data$comment)
  seq$reference <- .join_field(seq_data$reference)
  seq$formula <- .join_field(seq_data$formula)
  seq$example <- .join_field(seq_data$example)
  seq$maple <- .join_field(seq_data$maple)
  seq$mathematica <- .join_field(seq_data$mathematica)
  seq$program <- .join_field(seq_data$program)
  seq$xref <- .join_field(seq_data$xref)
  seq$ext <- .join_field(seq_data$ext)
  seq$keyword <- .parse_keywords(seq_data$keyword)
  seq$offset <- .parse_offset(seq_data$offset)
  seq$author <- .parse_authors(seq_data$author)
  seq$references <- .join_field(seq_data$references)
  seq$revision <- seq_data$revision %||% ""

  id_field <- seq_data$id %||% ""
  id_parts <- if (nzchar(id_field)) {
    strsplit(
      id_field,
      "\\s+"
    )[[1]]
  } else {
    character(0)
  }
  # Either number can be missing
  m_id <- id_parts[startsWith(id_parts, "M")]
  n_id <- id_parts[startsWith(id_parts, "N")]
  seq$m_id <- if (length(m_id) > 0) m_id[1] else NULL
  seq$n_id <- if (length(n_id) > 0) n_id[1] else NULL

  seq$time <- .parse_oeis_datetime(seq_data$time)
  seq$created <- .parse_oeis_datetime(seq_data$created)

  seq$link <- .format_links(seq_data$link)

  # A promise: the b-file is downloaded the first time it is used.
  delayedAssign("bfile", BFile(oeis_id), assign.env = seq)

  class(seq) <- "Sequence"
  seq
}

#' Get B-file Information
#'
#' @param seq A Sequence object
#'
#' @return List with b-file metadata: available, filename, url, length,
#'   first, last, min, max
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' get_bfile_info(fib)
#'
#' @export
get_bfile_info <- function(seq) {
  UseMethod("get_bfile_info")
}

#' @export
get_bfile_info.Sequence <- function(seq) {
  bfile <- seq$bfile
  data <- get_bfile_data(bfile)

  if (is.null(data) || length(data) == 0) {
    return(list(
      available = FALSE,
      filename = get_filename(bfile),
      url = get_url(bfile),
      length = 0,
      first = NULL,
      last = NULL,
      min = NULL,
      max = NULL
    ))
  }

  list(
    available = TRUE,
    filename = get_filename(bfile),
    url = get_url(bfile),
    length = length(data),
    first = data[1],
    last = data[length(data)],
    min = min(data),
    max = max(data)
  )
}

#' Extract cross-reference IDs
#'
#' @param seq A Sequence object
#'
#' @return Character vector of unique OEIS IDs, in first-seen order
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' head(get_xref_ids(fib))
#'
#' @export
get_xref_ids <- function(seq) {
  UseMethod("get_xref_ids")
}

#' @export
get_xref_ids.Sequence <- function(seq) {
  extract_oeis_ids(seq$xref)
}

#' Get the IDs with the nearest A-numbers
#'
#' The IDs are computed from the A-number, without a request.
#'
#' @param seq A Sequence object
#' @param n Number of IDs before the sequence, and of IDs after it
#'
#' @return Character vector of OEIS IDs in increasing order, without the
#'   sequence itself. None is lower than A000001; the last ones may not exist
#'   yet.
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' get_adjacent_ids(fib)
#'
#' @export
get_adjacent_ids <- function(seq, n = 3) {
  UseMethod("get_adjacent_ids")
}

#' @export
get_adjacent_ids.Sequence <- function(seq, n = 3) {
  if (!.is_whole_number(n) || n < 0) {
    stop("`n` must be a non-negative integer")
  }
  number <- as.integer(substring(seq$id, 2))
  near <- setdiff(max(1, number - n):(number + n), number)
  sprintf("A%06d", as.integer(near))
}

#' Get the IDs that the OEIS lists as "Sequence in context"
#'
#' They are the nearest sequences in lexicographic order of their terms,
#' usually three before and three after. Each call downloads the web page of
#' the sequence, as the JSON API lacks them.
#'
#' @param seq A Sequence object
#' @param timeout Numeric timeout in seconds for the request
#'
#' @return Character vector of OEIS IDs in the order of the page, without the
#'   sequence itself. It is an error if the page cannot be downloaded or does
#'   not have the expected line.
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' get_context_ids(fib)
#'
#' @export
get_context_ids <- function(seq, timeout = 10) {
  UseMethod("get_context_ids")
}

#' @export
get_context_ids.Sequence <- function(seq, timeout = 10) {
  page <- .oeis_get_text(oeis_url(seq$id), timeout = timeout)
  line <- regmatches(
    page, regexpr("Sequence in context:.*?</div>", page, perl = TRUE)
  )
  # The titles of the links can have other IDs: read only the links
  links <- unlist(regmatches(line, gregexpr('href="/A[0-9]{6,}"', line)))
  if (length(links) == 0) {
    stop("The page of ", seq$id, " has no 'Sequence in context' line")
  }
  gsub('href="/|"', "", links)
}

#' Turn a sequence into a data frame
#'
#' The main fields of the sequence, in one row. To make a table of several
#' sequences, such as the results of [oeis_search()], bind their rows:
#' `do.call(rbind, lapply(results, as.data.frame))`.
#'
#' @param x A Sequence object
#' @param ... Not used
#'
#' @return A data frame with one row and the columns `id`, `name`, `data`,
#'   `offset`, `keyword`, `author`, `ext`, `m_id`, `n_id`, `references`,
#'   `revision`, `created` and `time`. The dates are `POSIXct` and the other
#'   columns are text; `data`, `offset`, `keyword` and `author` have their
#'   values separated by commas. The numbers and dates that the entry lacks
#'   are `NA`.
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' as.data.frame(fib)[c("id", "keyword", "created")]
#'
#' @export
as.data.frame.Sequence <- function(x, ...) {
  no_date <- as.POSIXct(NA_character_, tz = "UTC")
  data.frame(
    id = x$id,
    name = x$name,
    data = x$data_raw,
    offset = paste(x$offset, collapse = ","),
    keyword = paste(x$keyword, collapse = ","),
    author = paste(x$author, collapse = ", "),
    ext = x$ext,
    m_id = x$m_id %||% NA_character_,
    n_id = x$n_id %||% NA_character_,
    references = as.character(x$references),
    revision = as.character(x$revision),
    created = x$created %||% no_date,
    time = x$time %||% no_date,
    stringsAsFactors = FALSE
  )
}

#' Download the OEIS graph image as PNG bytes
#'
#' @param seq A Sequence object
#' @param timeout Numeric timeout in seconds
#' @param use_cache Logical; reuse a previously downloaded PNG when TRUE
#'   (default)
#'
#' @return Raw vector of PNG bytes
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' png_bytes <- get_graph_png(fib)
#' length(png_bytes)
#'
#' @export
get_graph_png <- function(seq, timeout = 10, use_cache = TRUE) {
  UseMethod("get_graph_png")
}

#' @export
get_graph_png.Sequence <- function(seq, timeout = 10, use_cache = TRUE) {
  if (isTRUE(use_cache) && !is.null(seq$.graph_png)) {
    return(seq$.graph_png)
  }

  url <- oeis_url(seq$id, fmt = "graph")
  png_bytes <- .oeis_get_raw(url, timeout = timeout)
  seq$.graph_png <- png_bytes
  png_bytes
}

#' Retrieve the OEIS graph image for display
#'
#' Uses `IRdisplay::display_png()` when running inside a Jupyter/IRkernel
#' session;
#' otherwise returns the raw PNG bytes.
#'
#' @param seq A Sequence object
#' @param width Optional display width in pixels
#' @param height Optional display height in pixels
#' @param timeout Numeric timeout in seconds
#' @param use_cache Logical; reuse a previously downloaded PNG when TRUE
#'
#' @return Raw vector of PNG bytes (invisibly, when displayed via IRdisplay)
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' img <- get_graph_image(fib)
#'
#' @export
get_graph_image <- function(
  seq, width = NULL, height = NULL, timeout = 10,
  use_cache = TRUE
) {
  UseMethod("get_graph_image")
}

#' @export
get_graph_image.Sequence <- function(
  seq, width = NULL, height = NULL,
  timeout = 10, use_cache = TRUE
) {
  png_bytes <- get_graph_png(seq, timeout = timeout, use_cache = use_cache)

  in_jupyter <- isTRUE(getOption("jupyter.in_kernel"))
  if (in_jupyter && requireNamespace("IRdisplay", quietly = TRUE)) {
    IRdisplay::display_png(data = png_bytes, width = width, height = height)
    return(invisible(png_bytes))
  }

  png_bytes
}

#' Return the parsed sequence data terms
#'
#' @param seq A Sequence object
#'
#' @return A `gmp::bigz` vector of terms
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' get_data_values(fib)[1:10]
#'
#' @export
get_data_values <- function(seq) {
  UseMethod("get_data_values")
}

#' @export
get_data_values.Sequence <- function(seq) {
  .parse_data_values(seq$data)
}

#' Return the OEIS keyword description for a given tag
#'
#' Instance-method wrapper around [oeis_keyword_description()].
#'
#' @param seq A Sequence object
#' @param keyword_tag Character string
#'
#' @return Character string with description, or NULL
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' get_keyword_description(fib, fib$keyword[1])
#'
#' @export
get_keyword_description <- function(seq, keyword_tag) {
  UseMethod("get_keyword_description")
}

#' @export
get_keyword_description.Sequence <- function(seq, keyword_tag) {
  oeis_keyword_description(keyword_tag)
}

#' Build a BibTeX @misc entry citing this OEIS sequence
#'
#' @param seq A Sequence object
#'
#' @return Character string with a BibTeX `@misc` entry
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' cat(get_bibtex(fib))
#'
#' @export
get_bibtex <- function(seq) {
  UseMethod("get_bibtex")
}

#' @export
get_bibtex.Sequence <- function(seq) {
  authors <- if (length(seq$author) > 0) {
    # Braces keep BibTeX from reading "Honaker, Jr." as "Last, First"
    comma <- grepl(",", seq$author, fixed = TRUE)
    paste(ifelse(comma, paste0("{", seq$author, "}"), seq$author),
      collapse = " and "
    )
  } else {
    "OEIS Foundation Inc."
  }

  created <- seq$created
  year <- if (!is.null(created)) format(created, "%Y", tz = "UTC") else ""
  date_str <- if (!is.null(created)) {
    format(created, "%Y-%m-%d",
      tz = "UTC"
    )
  } else {
    ""
  }
  title <- if (nzchar(seq$name %||% "")) {
    paste0(
      seq$id, ": ",
      seq$name
    )
  } else {
    seq$id
  }

  fields <- list(
    author = paste0("{", authors, "}"),
    title = paste0("{", title, "}"),
    howpublished = "{The {O}n-{L}ine {E}ncyclopedia of {I}nteger {S}equences}",
    year = paste0("{", year, "}")
  )

  if (!is.null(created)) {
    month_index <- as.integer(format(created, "%m", tz = "UTC"))
    fields$month <- .MONTH_ABBR[month_index]
    day <- as.integer(format(created, "%d", tz = "UTC"))
    fields$day <- sprintf("{%02d}", day)
  }

  fields$date <- paste0("{", date_str, "}")
  fields$url <- paste0("{", oeis_url(seq$id), "}")

  width <- max(nchar(names(fields)))
  body <- paste(
    sprintf(
      "  %s = %s", formatC(names(fields), width = -width),
      unlist(fields)
    ),
    collapse = ",\n"
  )

  paste0("@misc{", seq$id, ",\n", body, "\n}")
}

#' Plot Sequence Data
#'
#' Prefers the sequence's embedded b-file (richer, longer) and falls back to
#' the terms parsed from the OEIS JSON entry.
#'
#' @param x A Sequence object
#' @param ... Additional arguments passed to [plot_data()]
#'
#' @return The value returned by [plot_data()]: a ggplot object when
#'   `return_plot = TRUE`, otherwise invisible NULL
#'
#' @examplesIf oeis_available()
#' fib <- Sequence("A000045")
#' plot(fib, n = 50)
#'
#' @export
plot.Sequence <- function(x, ...) {
  bfile <- x$bfile
  bfile_values <- if (!is.null(bfile)) get_bfile_data(bfile) else NULL

  target <- if (!is.null(bfile_values) && length(bfile_values) > 0) {
    bfile
  } else if (!is.null(x$data) && length(x$data) > 0) {
    structure(list(oeis_id = x$id, indices = NULL, data = x$data),
      class = "BFile"
    )
  } else {
    stop("No data available to plot")
  }

  plot_data(target, ...)
}

.split_field_tokens <- function(raw) {
  if (is.null(raw)) {
    return(NULL)
  }
  if (length(raw) > 1) {
    return(as.character(raw))
  }
  if (is.character(raw) && length(raw) == 1) {
    return(strsplit(raw, ",")[[1]])
  }
  NULL
}

.join_field <- function(x) {
  paste(x, collapse = "\n")
}

.parse_data_values <- function(data_raw) {
  if (is.null(data_raw)) {
    return(gmp::as.bigz(integer(0)))
  }
  if (gmp::is.bigz(data_raw)) {
    return(data_raw)
  }

  if (is.list(data_raw) || (is.atomic(data_raw) && length(data_raw) > 1)) {
    tokens <- vapply(seq_along(data_raw), function(i) {
      value <- data_raw[[i]]
      if (is.null(value) || length(value) == 0) {
        return(NA_character_)
      }
      as.character(value)[1]
    }, character(1))
  } else if (is.character(data_raw) && length(data_raw) == 1) {
    tokens <- regmatches(data_raw, gregexpr("[-+]?[0-9]+", data_raw))[[1]]
  } else {
    return(gmp::as.bigz(integer(0)))
  }

  valid <- character(0)
  for (token in tokens) {
    if (is.na(token)) next
    parsed <- suppressWarnings(gmp::as.bigz(token))
    if (!is.na(parsed)) valid <- c(valid, token)
  }

  if (length(valid) == 0) {
    return(gmp::as.bigz(integer(0)))
  }
  gmp::as.bigz(valid)
}

.parse_keywords <- function(keyword_raw) {
  tokens <- .split_field_tokens(keyword_raw)
  if (is.null(tokens)) {
    return(character(0))
  }

  keywords <- character(0)
  for (token in tokens) {
    value <- trimws(token)
    if (nzchar(value)) keywords <- c(keywords, value)
  }
  keywords
}

.parse_offset <- function(offset_raw) {
  tokens <- .split_field_tokens(offset_raw)
  if (is.null(tokens)) {
    return(integer(0))
  }

  offsets <- integer(0)
  for (token in tokens) {
    value <- trimws(token)
    if (!nzchar(value)) next
    parsed <- suppressWarnings(as.integer(value))
    if (!is.na(parsed)) offsets <- c(offsets, parsed)
  }
  offsets
}

.is_date_token <- function(value) {
  month <- "[A-Za-z]{3,9}\\.?"
  patterns <- c(
    "\\d{4}",
    paste0(month, " (\\d{1,2} )?\\d{4}"),
    paste0(month, " \\d{1,2}"),
    paste0("\\d{1,2} ", month, " \\d{4}"),
    "\\d{4}-\\d{2}-\\d{2}"
  )
  grepl(paste0("^(", paste(patterns, collapse = "|"), ")\\.?$"), value)
}

# The author field is free text: names, registered ones between underscores,
# joined by commas or "and", then dates and often a credit ("_N. J. A. Sloane_,
# Apr 14 2010, based on a communication from _Don Knuth_"). The names are read
# up to the first text that is neither a name nor a date. If it starts with
# such a text, all the registered names are returned.
.parse_authors <- function(author_raw) {
  if (!is.character(author_raw)) {
    return(character(0))
  }

  text <- paste(author_raw, collapse = ", ")
  names <- .leading_names(text)
  if (length(names) == 0) {
    registered <- regmatches(text, gregexpr("_[^_]+_", text))[[1]]
    names <- gsub("_", "", registered, fixed = TRUE)
  }
  unique(names)
}

.leading_names <- function(text) {
  names <- character(0)
  for (token in regmatches(text, gregexpr("_[^_]+_|[^_,]+", text))[[1]]) {
    if (startsWith(token, "_")) {
      names <- c(names, trimws(gsub("_", "", token, fixed = TRUE)))
      next
    }
    parts <- strsplit(token, "(^|\\s)(and|&)(?=\\s|$)", perl = TRUE)[[1]]
    for (part in parts) {
      name <- trimws(sub("\\(.*$", "", part))
      if (grepl("[[:alnum:]]", name) && !.is_date_token(name)) {
        if (!.is_plain_name(name)) {
          return(names)
        }
        names <- c(names, name)
      }
      if (grepl("(", part, fixed = TRUE)) {
        return(names)
      }
    }
  }
  names
}

# Words in capitals, with particles ("de")
.is_plain_name <- function(value) {
  particles <- c("de", "la", "van", "von", "der", "den", "da", "di", "du")
  words <- strsplit(value, "\\s+")[[1]]
  all(grepl("^[[:upper:]]", words) | words %in% particles)
}

.format_links <- function(links) {
  if (is.null(links) || length(links) == 0) {
    return("")
  }

  formatted <- vapply(links, function(link) {
    m <- regmatches(link, regexec('<a href="([^"]*)">(.*?)</a>', link,
      perl = TRUE
    ))[[1]]
    if (length(m) == 3) {
      url <- m[2]
      text <- m[3]
      if (startsWith(url, "/")) url <- paste0(OEIS_URL, url)
      paste0("[", text, "](", url, ")")
    } else {
      gsub('href="/', paste0('href="', OEIS_URL, "/"), link, fixed = TRUE)
    }
  }, character(1))

  paste(formatted, collapse = "\n")
}

.parse_oeis_datetime <- function(x) {
  if (is.null(x) || !nzchar(x)) {
    return(NULL)
  }

  normalized <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", x)
  normalized <- sub("Z$", "+0000", normalized)

  for (fmt in c("%Y-%m-%dT%H:%M:%S%z", "%Y-%m-%d %H:%M:%S")) {
    parsed <- as.POSIXct(normalized, format = fmt, tz = "UTC")
    if (!is.na(parsed)) {
      return(parsed)
    }
  }
  NULL
}

#' @export
print.Sequence <- function(x, ...) {
  cat("OEIS Sequence:", x$id, "\n")
  cat("Name:", x$name, "\n")
  invisible(x)
}
