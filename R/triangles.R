# SPDX-License-Identifier: MIT
# Organization: MathOpenTools
# Copyright (c) 2026 Hunter Hogan
# Copyright (c) 2026 Enrique Pérez Herrero

# Ported from the module `triangles` of the Python package oeis-tools.

# Terms of the last b-files used, by OEIS ID; the oldest one goes first.
.MAX_CACHED <- 64L
.triangle_cache <- new.env(parent = emptyenv())
.triangle_cache$terms <- list()

#' Describe how a b-file is arranged in rows
#'
#' @param offset Index of the first term in the b-file.
#' @param row_length Function that gives the number of cells in a complete
#'   row from its number. The triangle ends before the first row of length 0.
#' @param row_start First row number.
#' @param column_start First column number.
#'
#' @return A list of class `"TriangleLayout"` with the four arguments.
#'
#' @seealso [get_triangle()], which reads a triangle with its layout, and
#'   [TRIANGLE_LAYOUTS], the registered ones.
#'
#' @examples
#' pascal <- TriangleLayout(
#'   offset = 0, row_length = function(n) n + 1,
#'   row_start = 0, column_start = 0
#' )
#' pascal$row_length(4)
#'
#' @export
TriangleLayout <- function(offset, row_length, row_start, column_start) {
  numbers <- list(
    offset = offset, row_start = row_start, column_start = column_start
  )
  for (name in names(numbers)) {
    if (!.is_whole_number(numbers[[name]])) {
      stop("`", name, "` must be an integer")
    }
  }
  if (!is.function(row_length)) {
    stop("`row_length` must be a function")
  }
  structure(
    list(
      offset = offset, row_length = row_length,
      row_start = row_start, column_start = column_start
    ),
    class = "TriangleLayout"
  )
}

#' Registered triangles
#'
#' Layouts of the triangles that [get_triangle()] and the other lookups can
#' read from their OEIS ID alone.
#'
#' @format A list of [TriangleLayout()] objects, named by OEIS ID.
#'
#' @examples
#' names(TRIANGLE_LAYOUTS)
#'
#' @export
TRIANGLE_LAYOUTS <- local({
  n_cells <- function(n) n
  n_plus_1 <- function(n) n + 1
  n_minus_1 <- function(n) n - 1
  half_down <- function(n) n %/% 2
  half_up <- function(n) (n + 1) %/% 2

  list(
    A001263 = TriangleLayout(1, n_cells, 1, 1),
    A008828 = TriangleLayout(1, n_cells, 1, 1),
    A053121 = TriangleLayout(0, n_plus_1, 0, 0),
    A060972 = TriangleLayout(1, n_cells, 1, 1),
    A078099 = TriangleLayout(1, n_cells, 1, 1),
    A259689 = TriangleLayout(2, half_down, 2, 2),
    A259698 = TriangleLayout(2, n_minus_1, 2, 1),
    A259701 = TriangleLayout(2, n_minus_1, 2, 1),
    A259703 = TriangleLayout(2, n_minus_1, 2, 1),
    A259974 = TriangleLayout(1, half_up, 1, 1),
    A287548 = TriangleLayout(1, n_cells, 1, 1),
    A331499 = TriangleLayout(1, n_cells, 1, 1),
    A339179 = TriangleLayout(2, half_down, 2, 2),
    A380367 = TriangleLayout(0, n_plus_1, 0, 0),
    A380369 = TriangleLayout(0, n_plus_1, 0, 0),
    A400429 = TriangleLayout(2, half_down, 2, 1)
  )
})

#' Group terms into numbered rows
#'
#' @param terms Vector of consecutive terms in row order (numeric or
#'   `gmp::bigz`).
#' @param row_length Function that gives the number of cells in a complete
#'   row from its number.
#' @param row_start First row number.
#'
#' @return A list of vectors, one per row, named by row number. It ends before
#'   the first row of length 0, and its last row can be partial.
#'
#' @examples
#' make_triangle(1:8, row_length = function(n) n, row_start = 1)
#'
#' @export
make_triangle <- function(terms, row_length, row_start) {
  lengths <- .row_lengths(length(terms), row_length, row_start)
  ends <- pmin(cumsum(lengths), length(terms))
  starts <- cumsum(lengths) - lengths + 1
  rows <- lapply(seq_along(lengths), function(i) terms[starts[i]:ends[i]])
  names(rows) <- .row_numbers(lengths, row_start)
  rows
}

#' Select a diagonal from the rows of a triangle
#'
#' @param triangle List of complete rows, or of their first cells, named by
#'   row number, such as the result of [make_triangle()].
#' @param diagonal_index Distance from the end of a complete row, starting
#'   at 1.
#' @param row_length Function that gives the number of cells in a complete
#'   row from its number.
#'
#' @return A list with two vectors of the same length: `n`, the row numbers,
#'   and `value`, the cell of each row as `gmp::bigz`. Rows without that cell
#'   are left out.
#'
#' @examples
#' rows <- make_triangle(1:8, row_length = function(n) n, row_start = 1)
#' make_lookup_diagonal(rows, 1, row_length = function(n) n)
#'
#' @export
make_lookup_diagonal <- function(triangle, diagonal_index, row_length) {
  if (!.is_whole_number(diagonal_index)) {
    stop("`diagonal_index` must be an integer")
  }
  n <- as.numeric(names(triangle))
  position <- vapply(n, function(row) as.numeric(row_length(row)), 0) -
    diagonal_index + 1
  known <- which(position >= 1 & position <= lengths(triangle))
  cells <- lapply(known, function(i) {
    gmp::as.bigz(triangle[[i]][position[i]])
  })
  value <- if (length(cells) > 0) do.call(c, cells) else .no_terms()$data
  list(n = n[known], value = value)
}

#' Get the layout of a registered triangle
#'
#' @param oeis_id OEIS ID of a triangle in [TRIANGLE_LAYOUTS], ignoring case
#'   and outer spaces.
#'
#' @return A [TriangleLayout()] object. It is an error if the ID is invalid
#'   or the triangle is not registered.
#'
#' @examples
#' get_triangle_layout("A001263")$row_length(5)
#'
#' @export
get_triangle_layout <- function(oeis_id) {
  id <- .normalize_id(oeis_id)
  layout <- TRIANGLE_LAYOUTS[[id]]
  if (is.null(layout)) {
    stop(
      id, " is not a registered triangle; ",
      "pass its TriangleLayout as the `layout` argument"
    )
  }
  layout
}

#' Get the b-file terms used by the triangle lookups
#'
#' The first lookup downloads the b-file. Later ones reuse its terms, in the
#' same R session, until `clear_triangle_cache()` is called. The terms of the
#' last 64 sequences are kept.
#'
#' @param oeis_id OEIS ID, ignoring case and outer spaces.
#'
#' @return `get_triangle_terms()` returns a list with two vectors of the same
#'   length: `indices`, in increasing order, and `data`, the terms as
#'   `gmp::bigz`. If the b-file cannot be read, there is a warning, both are
#'   empty and the next lookup tries again.
#'
#'   `clear_triangle_cache()` returns `NULL`, invisibly.
#'
#' @examplesIf oeis_available()
#' terms <- get_triangle_terms("A001263")
#' head(terms$data)
#' clear_triangle_cache()
#'
#' @export
get_triangle_terms <- function(oeis_id) {
  id <- .normalize_id(oeis_id)
  terms <- .triangle_cache$terms[[id]]
  if (is.null(terms)) {
    bfile <- BFile(id)
    if (length(bfile$data) == 0) {
      return(.no_terms())
    }
    # If an index is repeated, its last term is used
    last <- which(!duplicated(bfile$indices, fromLast = TRUE))
    last <- last[order(bfile$indices[last])]
    terms <- list(indices = bfile$indices[last], data = bfile$data[last])
  }
  .triangle_cache$terms[[id]] <- NULL
  .triangle_cache$terms[[id]] <- terms
  .triangle_cache$terms <- utils::tail(.triangle_cache$terms, .MAX_CACHED)
  terms
}

#' @rdname get_triangle_terms
#' @export
clear_triangle_cache <- function() {
  .triangle_cache$terms <- list()
  invisible(NULL)
}

#' Read a triangle by row, diagonal or cell
#'
#' Arrange the terms of a b-file in the rows of its triangle. The triangles in
#' [TRIANGLE_LAYOUTS] need only their OEIS ID; any other one can be read by
#' passing its [TriangleLayout()].
#'
#' The terms are downloaded once per session: see [get_triangle_terms()].
#'
#' @param oeis_id OEIS ID of the triangle, ignoring case and outer spaces.
#' @param layout A [TriangleLayout()] object. By default, the registered one.
#' @param diagonal_index Distance from the end of a complete row, starting
#'   at 1.
#'
#' @return All the terms are `gmp::bigz`, and the results are empty if the
#'   b-file cannot be read.
#'
#'   * `get_triangle()`: a list of rows named by row number, up to the first
#'     index missing in the b-file. The last row can be partial.
#'   * `get_triangle_diagonal()`: a list with two vectors of the same length,
#'     `n` (row) and `value`, taken from those rows.
#'   * `get_triangle_cells()`: a list with three vectors of the same length,
#'     `n` (row), `k` (column) and `value`, with every term of the b-file.
#'     Missing indices do not move the other cells.
#'
#'   It is an error if the ID is invalid, if the triangle is not registered
#'   and has no `layout`, or if the b-file starts at another offset.
#'
#' @examplesIf oeis_available()
#' # Narayana numbers
#' get_triangle("A001263")[["5"]]
#' head(get_triangle_diagonal("A001263", 2)$value)
#' cells <- get_triangle_cells("A001263")
#' cells$value[cells$n == 5 & cells$k == 3]
#'
#' # A triangle that is not registered
#' pascal <- TriangleLayout(
#'   offset = 0, row_length = function(n) n + 1,
#'   row_start = 0, column_start = 0
#' )
#' get_triangle("A007318", pascal)[["4"]]
#'
#' @export
get_triangle <- function(oeis_id, layout = NULL) {
  layout <- .resolve_layout(oeis_id, layout)
  terms <- .get_layout_terms(oeis_id, layout)
  expected <- layout$offset + seq_along(terms$indices) - 1
  consecutive <- terms$indices == expected
  make_triangle(terms$data[consecutive], layout$row_length, layout$row_start)
}

#' @rdname get_triangle
#' @export
get_triangle_diagonal <- function(oeis_id, diagonal_index, layout = NULL) {
  layout <- .resolve_layout(oeis_id, layout)
  make_lookup_diagonal(
    get_triangle(oeis_id, layout), diagonal_index, layout$row_length
  )
}

#' @rdname get_triangle
#' @export
get_triangle_cells <- function(oeis_id, layout = NULL) {
  layout <- .resolve_layout(oeis_id, layout)
  terms <- .get_layout_terms(oeis_id, layout)
  position <- terms$indices - layout$offset + 1
  lengths <- .row_lengths(
    max(position, 0), layout$row_length, layout$row_start
  )
  n <- rep(.row_numbers(lengths, layout$row_start), lengths)
  k <- sequence(lengths) - 1 + layout$column_start
  known <- position <= length(n)
  list(
    n = n[position[known]],
    k = k[position[known]],
    value = terms$data[known]
  )
}

# Lengths of the rows that hold the first `n_terms` cells, up to the first
# empty row.
#' @noRd
.row_lengths <- function(n_terms, row_length, row_start) {
  lengths <- numeric()
  total <- 0
  while (total < n_terms) {
    current <- as.numeric(row_length(row_start + length(lengths)))
    if (current < 1) {
      break
    }
    lengths[length(lengths) + 1] <- current
    total <- total + current
  }
  lengths
}

#' @noRd
.row_numbers <- function(lengths, row_start) {
  row_start + seq_along(lengths) - 1
}

#' @noRd
.no_terms <- function() {
  list(indices = integer(), data = gmp::as.bigz(integer()))
}

# The ID in upper case without outer spaces, if valid.
#' @noRd
.normalize_id <- function(oeis_id) {
  id <- toupper(trimws(oeis_id))
  if (!is.character(oeis_id) || length(id) != 1 || !check_id(id)) {
    stop("Invalid OEIS ID: ", toString(oeis_id))
  }
  id
}

#' @noRd
.resolve_layout <- function(oeis_id, layout) {
  if (is.null(layout)) {
    return(get_triangle_layout(oeis_id))
  }
  if (!inherits(layout, "TriangleLayout")) {
    stop("`layout` must be a TriangleLayout object")
  }
  layout
}

# Terms of the b-file, checking that they start at the offset of the layout.
#' @noRd
.get_layout_terms <- function(oeis_id, layout) {
  terms <- get_triangle_terms(oeis_id)
  if (length(terms$indices) > 0 && terms$indices[1] != layout$offset) {
    stop(
      "The b-file of ", .normalize_id(oeis_id), " starts at index ",
      terms$indices[1], ", but the layout has offset ", layout$offset
    )
  }
  terms
}
