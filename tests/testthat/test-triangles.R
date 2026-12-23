# SPDX-License-Identifier: MIT
# Organization: MathOpenTools
# Copyright (c) 2026 Hunter Hogan
# Copyright (c) 2026 Enrique Pérez Herrero

.PASCAL <- TriangleLayout(
  offset = 0, row_length = function(n) n + 1, row_start = 0, column_start = 0
)

# Rows as plain numbers, to compare them with the expected ones.
.as_numbers <- function(rows) lapply(rows, as.numeric)

# Serve `terms` as the b-file of every ID, without cached terms; the URLs
# asked for are recorded in `log$urls`.
.serve <- function(indices, terms, log = new.env(),
                   env = parent.frame()) {
  clear_triangle_cache()
  withr::defer(clear_triangle_cache(), envir = env)
  text <- paste(indices, as.character(terms), collapse = "\n")
  local_mocked_bindings(
    .oeis_get_text = function(url, timeout = 10) {
      log$urls <- c(log$urls, url)
      text
    },
    .env = env
  )
}

test_that("make_triangle allows a partial last row", {
  n_cells <- function(n) n
  expect_length(make_triangle(integer(), n_cells, 2), 0)
  expect_equal(
    make_triangle(c(11, 13, 17, 19, 23), n_cells, 2),
    list("2" = c(11, 13), "3" = c(17, 19, 23))
  )
  expect_equal(
    make_triangle(c(11, 13, 17, 19), n_cells, 2),
    list("2" = c(11, 13), "3" = c(17, 19))
  )
})

test_that("make_lookup_diagonal selects the known cells", {
  n_cells <- function(n) n
  rows <- list("2" = c(11, 13), "3" = c(17, 19, 23), "5" = 29)
  first <- make_lookup_diagonal(rows, 1, n_cells)
  expect_equal(first$n, c(2, 3))
  expect_equal(first$value, gmp::as.bigz(c(13, 23)))
  expect_equal(
    make_lookup_diagonal(rows, 2, n_cells)$value, gmp::as.bigz(c(11, 19))
  )
  for (index in c(0, 6)) {
    none <- make_lookup_diagonal(rows, index, n_cells)
    expect_length(none$n, 0)
    expect_length(none$value, 0)
    expect_s3_class(none$value, "bigz")
  }
  expect_error(make_lookup_diagonal(rows, 1.5, n_cells), "integer")
})

test_that("the lookups keep big terms exact", {
  big <- gmp::as.bigz(2)^100 + 0:2
  .serve(0:2, big)
  expect_equal(get_triangle("A007318", .PASCAL)[["1"]], big[2:3])
  expect_equal(
    get_triangle_diagonal("A007318", 1, .PASCAL)$value, big[c(1, 3)]
  )
  expect_equal(get_triangle_cells("A007318", .PASCAL)$value, big)
})

test_that("a registered triangle is read by row, diagonal and cell", {
  .serve(2:6, c(601, 607, 613, 617, 619))
  expect_equal(
    .as_numbers(get_triangle("A400429")),
    list("2" = 601, "3" = 607, "4" = c(613, 617), "5" = 619)
  )

  first <- get_triangle_diagonal("A400429", 1)
  expect_equal(first$n, c(2, 3, 4))
  expect_equal(first$value, gmp::as.bigz(c(601, 607, 617)))
  second <- get_triangle_diagonal("A400429", 2)
  expect_equal(second$n, c(4, 5))
  expect_equal(second$value, gmp::as.bigz(c(613, 619)))

  cells <- get_triangle_cells("A400429")
  expect_equal(cells$n, c(2, 3, 4, 4, 5))
  expect_equal(cells$k, c(1, 1, 1, 2, 1))
  expect_equal(cells$value, gmp::as.bigz(c(601, 607, 613, 617, 619)))
})

test_that("a missing index ends the rows but does not move the cells", {
  .serve(c(2, 5), c(11, 19))
  expect_equal(.as_numbers(get_triangle("A400429")), list("2" = 11))
  cells <- get_triangle_cells("A400429")
  expect_equal(cells$n, c(2, 4))
  expect_equal(cells$k, c(1, 2))
  expect_equal(cells$value, gmp::as.bigz(c(11, 19)))
})

test_that("indices out of order or repeated are arranged", {
  .serve(c(3, 2, 3), c(5, 11, 13))
  terms <- get_triangle_terms("A400429")
  expect_equal(terms$indices, 2:3)
  expect_equal(terms$data, gmp::as.bigz(c(11, 13)))
})

test_that("a custom layout reads any triangle", {
  .serve(0:5, c(1, 1, 1, 1, 2, 1))
  expect_equal(
    .as_numbers(get_triangle("A007318", .PASCAL)),
    list("0" = 1, "1" = c(1, 1), "2" = c(1, 2, 1))
  )
  expect_equal(get_triangle_diagonal("A007318", 2, .PASCAL)$n, c(1, 2))
})

test_that("a row of length 0 ends the triangle", {
  .serve(1:2, c(5, 7))
  layout <- TriangleLayout(1, function(n) if (n == 1) 1 else 0, 1, 1)
  expect_equal(.as_numbers(get_triangle("A000045", layout)), list("1" = 5))
  cells <- get_triangle_cells("A000045", layout)
  expect_equal(cells$n, 1)
  expect_equal(cells$value, gmp::as.bigz(5))
})

test_that("a layout with another offset is an error", {
  .serve(1:2, c(5, 7))
  message <- "starts at index 1, but the layout has offset 0"
  expect_error(get_triangle("A007318", .PASCAL), message)
  expect_error(get_triangle_cells("A007318", .PASCAL), message)
})

test_that("an unregistered triangle needs its layout", {
  message <- "A000045 is not a registered triangle"
  expect_error(get_triangle("A000045"), message)
  expect_error(get_triangle_cells("A000045"), message)
  expect_error(get_triangle_diagonal("A000045", 1), message)
  expect_error(get_triangle_layout("A000045"), message)
  expect_error(get_triangle("A000045", list(offset = 0)), "TriangleLayout")
})

test_that("the OEIS ID is checked, ignoring case and spaces", {
  for (id in list("", "A45", "B000045", NA, NULL, 45, c("A000045", "A1"))) {
    expect_error(get_triangle(id, .PASCAL), "Invalid OEIS ID")
  }
  log <- new.env()
  .serve(2, 601, log)
  expect_equal(get_triangle(" a400429 "), get_triangle("A400429"))
  expect_length(log$urls, 1)
})

test_that("TriangleLayout checks its arguments", {
  n_cells <- function(n) n
  expect_error(TriangleLayout("1", n_cells, 1, 1), "`offset`")
  expect_error(TriangleLayout(1, 3, 1, 1), "`row_length`")
  expect_error(TriangleLayout(1, n_cells, 1.5, 1), "`row_start`")
  expect_error(TriangleLayout(1, n_cells, 1, NA), "`column_start`")
})

test_that("the registered layouts are those of the Python package", {
  expect_length(TRIANGLE_LAYOUTS, 16)
  # Offset, first row, first column and lengths of the rows 5 and 6
  summary <- vapply(TRIANGLE_LAYOUTS, function(layout) {
    c(
      layout$offset, layout$row_start, layout$column_start,
      layout$row_length(5), layout$row_length(6)
    )
  }, numeric(5))
  expect_equal(summary[, "A001263"], c(1, 1, 1, 5, 6))
  expect_equal(summary[, "A053121"], c(0, 0, 0, 6, 7))
  expect_equal(summary[, "A259698"], c(2, 2, 1, 4, 5))
  expect_equal(summary[, "A259689"], c(2, 2, 2, 2, 3))
  expect_equal(summary[, "A259974"], c(1, 1, 1, 3, 3))
  expect_equal(summary[, "A400429"], c(2, 2, 1, 2, 3))
})

test_that("the terms are kept until the cache is cleared", {
  .serve(2, 11)
  expect_equal(get_triangle_terms("A400429")$indices, 2)
  local_mocked_bindings(
    .oeis_get_text = function(url, timeout = 10) "2 11\n3 13"
  )
  expect_equal(get_triangle_terms("A400429")$indices, 2)
  expect_null(clear_triangle_cache())
  expect_equal(get_triangle_terms("A400429")$indices, 2:3)
})

test_that("the cache keeps the last 64 sequences used", {
  log <- new.env()
  .serve(0, 1, log)
  ids <- sprintf("A%06d", 1:65)
  for (id in ids[1:64]) get_triangle_terms(id)
  get_triangle_terms(ids[1])
  get_triangle_terms(ids[65])
  expect_length(log$urls, 65)
  get_triangle_terms(ids[1])
  expect_length(log$urls, 65)
  get_triangle_terms(ids[2])
  expect_length(log$urls, 66)
})

test_that("a failed download gives no rows and is tried again", {
  .serve(2, 11)
  local({
    local_mocked_bindings(
      .oeis_get_text = function(url, timeout = 10) stop("network error")
    )
    expect_warning(rows <- get_triangle("A400429"), "network error")
    expect_length(rows, 0)
    expect_warning(cells <- get_triangle_cells("A400429"), "network error")
    expect_length(cells$n, 0)
    expect_length(cells$value, 0)
  })
  expect_equal(.as_numbers(get_triangle("A400429")), list("2" = 11))
})
