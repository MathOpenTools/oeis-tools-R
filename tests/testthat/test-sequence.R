# SPDX-License-Identifier: MIT
# Organization: MathOpenTools
# Copyright (c) 2026 Enrique Pérez Herrero
.fake_get_text_for <- function(json_text, bfile_text = "0 0\n") {
  function(url, timeout = 10) {
    if (grepl("fmt=json", url, fixed = TRUE)) json_text else bfile_text
  }
}

.build_seq_json <- function(fields) {
  as.character(jsonlite::toJSON(list(fields), auto_unbox = TRUE))
}

test_that("Sequence parses JSON fields, dates, links, and embeds a b-file", {
  payload <- .build_seq_json(list(
    id = "M1234 N5678",
    data = "1,1,2,3,5,8",
    name = "Fibonacci numbers",
    comment = c("First comment", "Second comment"),
    reference = c("Ref A", "Ref B"),
    formula = "a(n)=a(n-1)+a(n-2)",
    example = "a(5)=5",
    maple = "seq(fibonacci(n),n=0..10);",
    mathematica = "Table[Fibonacci[n], {n,0,10}]",
    program = "Python: ...",
    xref = "Cf. A000204",
    keyword = "nonn",
    offset = "0,2",
    author = "_Tom Verhoeff_, _N. J. A. Sloane_",
    references = "Some extra reference",
    revision = "42",
    time = "2024-01-02 03:04:05",
    created = "2000-01-01 00:00:00",
    link = c(
      '<a href="/A000045">Main entry</a>',
      '<a href="https://example.com/ref">External ref</a>',
      'See also <a href="/wiki">wiki</a>'
    )
  ))

  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000045")

  expect_equal(seq$id, "A000045")
  expect_equal(seq$m_id, "M1234")
  expect_equal(seq$n_id, "N5678")
  expect_equal(seq$data_raw, "1,1,2,3,5,8")
  expect_equal(seq$data, gmp::as.bigz(c(1, 1, 2, 3, 5, 8)))
  expect_equal(seq$name, "Fibonacci numbers")
  expect_equal(seq$comment, "First comment\nSecond comment")
  expect_equal(seq$reference, "Ref A\nRef B")
  expect_equal(seq$author, c("Tom Verhoeff", "N. J. A. Sloane"))
  expect_equal(seq$keyword, "nonn")
  expect_equal(seq$offset, c(0L, 2L))
  expect_equal(seq$time, as.POSIXct("2024-01-02 03:04:05", tz = "UTC"))
  expect_equal(seq$created, as.POSIXct("2000-01-01 00:00:00", tz = "UTC"))
  expect_match(
    seq$link, "[Main entry](https://oeis.org/A000045)",
    fixed = TRUE
  )
  expect_match(
    seq$link, "[External ref](https://example.com/ref)",
    fixed = TRUE
  )
  expect_match(seq$link, "[wiki](https://oeis.org/wiki)", fixed = TRUE)
  expect_s3_class(seq$bfile, "BFile")
  expect_equal(seq$bfile$oeis_id, "A000045")
})

test_that("Sequence rejects an invalid OEIS id", {
  expect_error(Sequence("invalid-id"), "Invalid OEIS ID")
})

test_that("Sequence propagates HTTP errors from the JSON endpoint", {
  testthat::local_mocked_bindings(
    .oeis_get_text = function(url, timeout = 10) stop("request failed")
  )

  expect_error(Sequence("A000001"), "request failed")
})

test_that("Sequence author parsing drops trailing year tokens", {
  payload <- .build_seq_json(list(
    id = "M0001 N0001",
    author = "_N. J. A. Sloane_, 1964"
  ))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000001")
  expect_equal(seq$author, "N. J. A. Sloane")
})

test_that("Sequence author parsing drops trailing full-date tokens", {
  payload <- .build_seq_json(list(
    id = "M0001 N0001",
    author = "_Pierre CAMI_, Apr 28 2012"
  ))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000001")
  expect_equal(seq$author, "Pierre CAMI")
})

test_that("Sequence offset parsing ignores invalid tokens", {
  payload <- .build_seq_json(list(id = "M0001 N0001", offset = "1, bad, -3"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000001")
  expect_equal(seq$offset, c(1L, -3L))
})

test_that("Sequence keyword parsing splits and drops empty tokens", {
  payload <- .build_seq_json(list(
    id = "M0001 N0001",
    keyword = "nonn, easy, ,look"
  ))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000001")
  expect_equal(seq$keyword, c("nonn", "easy", "look"))
})

test_that("get_bfile_info reports stats when b-file data is available", {
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(
    .oeis_get_text = .fake_get_text_for(payload,
      bfile_text = "0 0\n1 1\n2 1\n3 2\n4 3\n"
    )
  )

  seq <- Sequence("A000001")
  info <- get_bfile_info(seq)

  expect_true(info$available)
  expect_equal(info$length, 5)
  expect_equal(info$first, gmp::as.bigz(0))
  expect_equal(info$last, gmp::as.bigz(3))
  expect_equal(info$min, gmp::as.bigz(0))
  expect_equal(info$max, gmp::as.bigz(3))
})

test_that("get_bfile_info reports unavailable when b-file data is missing", {
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload,
    bfile_text = ""
  ))

  seq <- Sequence("A000001")
  expect_warning(info <- get_bfile_info(seq), "has no terms")

  expect_false(info$available)
  expect_equal(info$length, 0)
  expect_null(info$first)
  expect_null(info$last)
  expect_null(info$min)
  expect_null(info$max)
})

test_that("get_xref_ids extracts unique OEIS ids in first-seen order", {
  payload <- .build_seq_json(list(
    id = "M0001 N0001",
    xref = c(
      "Essentially the partial sums of A001468.",
      "Cf. A000201, A001622, A003622.",
      "Cf. A004919, A004920, A000201."
    )
  ))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000001")
  expect_equal(
    get_xref_ids(seq),
    c("A001468", "A000201", "A001622", "A003622", "A004919", "A004920")
  )
})

test_that("get_data_values re-parses whatever is currently in $data", {
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))
  seq <- Sequence("A000001")

  seq$data <- "1,2,3,5,8,13"
  expect_equal(get_data_values(seq), gmp::as.bigz(c(1, 2, 3, 5, 8, 13)))

  seq$data <- list(1, "abc", NULL, 5)
  expect_equal(get_data_values(seq), gmp::as.bigz(c(1, 5)))

  seq$data <- 12345
  expect_equal(get_data_values(seq), gmp::as.bigz(integer(0)))
})

test_that("get_keyword_description resolves through the instance method", {
  payload <- .build_seq_json(list(id = "M0001 N0001", keyword = "nonn, easy"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))
  seq <- Sequence("A000001")

  expect_equal(
    get_keyword_description(seq, "nonn"),
    "Displayed terms are nonnegative (later terms may still become negative)."
  )
  expect_equal(
    get_keyword_description(seq, "  EASY "),
    "It is easy to produce terms of this sequence."
  )
  expect_null(get_keyword_description(seq, "missing"))
})

test_that("get_graph_png downloads once and caches by default", {
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))
  seq <- Sequence("A000001")

  calls <- 0L
  png_bytes <- as.raw(c(0x89, 0x50, 0x4e, 0x47))
  testthat::local_mocked_bindings(
    .oeis_get_raw = function(url, timeout = 10) {
      calls <<- calls + 1L
      png_bytes
    }
  )

  expect_equal(get_graph_png(seq), png_bytes)
  expect_equal(get_graph_png(seq), png_bytes)
  expect_equal(calls, 1L)
})

test_that("get_graph_png bypasses the cache when use_cache = FALSE", {
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))
  seq <- Sequence("A000001")

  calls <- 0L
  testthat::local_mocked_bindings(
    .oeis_get_raw = function(url, timeout = 10) {
      calls <<- calls + 1L
      as.raw(calls)
    }
  )

  get_graph_png(seq, use_cache = FALSE)
  get_graph_png(seq, use_cache = FALSE)
  expect_equal(calls, 2L)
})

test_that("get_graph_image returns PNG bytes outside Jupyter", {
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))
  seq <- Sequence("A000001")
  png_bytes <- as.raw(c(0x89, 0x50, 0x4e, 0x47))
  testthat::local_mocked_bindings(.oeis_get_raw = function(
    url,
    timeout = 10
  ) {
    png_bytes
  })
  withr::local_options(jupyter.in_kernel = NULL)

  expect_equal(get_graph_image(seq), png_bytes)
})

test_that("get_graph_image displays via IRdisplay inside Jupyter", {
  skip_if_not_installed("IRdisplay")
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))
  seq <- Sequence("A000001")
  png_bytes <- as.raw(c(0x89, 0x50, 0x4e, 0x47))
  testthat::local_mocked_bindings(.oeis_get_raw = function(
    url,
    timeout = 10
  ) {
    png_bytes
  })
  withr::local_options(jupyter.in_kernel = TRUE)

  shown <- NULL
  testthat::local_mocked_bindings(
    display_png = function(data = NULL, file = NULL, width = NULL,
                           height = NULL) {
      shown <<- list(data = data, width = width)
    },
    .package = "IRdisplay"
  )

  expect_invisible(get_graph_image(seq, width = 300))
  expect_equal(shown, list(data = png_bytes, width = 300))
})

test_that("Sequence errors clearly when the OEIS has no entry", {
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for("null"))
  expect_error(Sequence("A999999"), "No OEIS entry found for A999999")
})

test_that("link parsing substitutes href without an anchor tag", {
  payload <- .build_seq_json(list(
    id = "M0001 N0001",
    link = 'See href="/wiki/Fibonacci" for details'
  ))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000001")
  expect_match(
    seq$link, 'href="https://oeis.org/wiki/Fibonacci"',
    fixed = TRUE
  )
})

test_that("get_bibtex includes authors, creation date, title, and url", {
  payload <- .build_seq_json(list(
    id = "M1234 N5678",
    name = "Fibonacci numbers",
    author = "_Tom Verhoeff_, _N. J. A. Sloane_",
    created = "2000-01-01 00:00:00"
  ))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000045")
  bibtex <- get_bibtex(seq)

  expect_true(startsWith(bibtex, "@misc{A000045,"))
  expect_match(bibtex, "author       = {Tom Verhoeff and N. J. A. Sloane}",
    fixed = TRUE
  )
  expect_match(bibtex, "title        = {A000045: Fibonacci numbers}",
    fixed = TRUE
  )
  expect_match(
    bibtex,
    "howpublished = {The {O}n-{L}ine {E}ncyclopedia of {I}nteger {S}equences}",
    fixed = TRUE
  )
  expect_match(bibtex, "year         = {2000}", fixed = TRUE)
  expect_match(bibtex, "month        = jan", fixed = TRUE)
  expect_match(bibtex, "day          = {01}", fixed = TRUE)
  expect_match(bibtex, "date         = {2000-01-01}", fixed = TRUE)
  expect_match(
    bibtex, "url          = {https://oeis.org/A000045}",
    fixed = TRUE
  )
})

test_that("get_bibtex keeps the names with a comma in braces", {
  payload <- .build_seq_json(list(author = "_A. One_ and _B. Two, Jr._"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  bibtex <- get_bibtex(Sequence("A000001"))

  expect_match(bibtex, "{A. One and {B. Two, Jr.}}", fixed = TRUE)
})

test_that("get_bibtex works without authors or a creation date", {
  payload <- .build_seq_json(list(id = "M0001 N0001"))
  testthat::local_mocked_bindings(.oeis_get_text = .fake_get_text_for(payload))

  seq <- Sequence("A000001")
  bibtex <- get_bibtex(seq)

  expect_match(bibtex, "author       = {OEIS Foundation Inc.}", fixed = TRUE)
  expect_match(bibtex, "title        = {A000001}", fixed = TRUE)
  expect_match(bibtex, "year         = {}", fixed = TRUE)
  expect_false(grepl("month", bibtex, fixed = TRUE))
  expect_match(bibtex, "date         = {}", fixed = TRUE)
  expect_match(
    bibtex, "url          = {https://oeis.org/A000001}",
    fixed = TRUE
  )
})

test_that(".parse_data_values takes lists, skips non-numbers", {
  expect_equal(.parse_data_values(list("1", "2", "3")), gmp::as.bigz(c(
    1, 2,
    3
  )))
  expect_equal(.parse_data_values(NULL), gmp::as.bigz(integer(0)))
  expect_equal(.parse_data_values(42), gmp::as.bigz(integer(0)))
  expect_equal(
    .parse_data_values(list("1", "abc", NULL, "5")),
    gmp::as.bigz(c(1, 5))
  )
  expect_equal(
    .parse_data_values("-2, -1, 0, 1, 2, ..., bad"),
    gmp::as.bigz(c(-2, -1, 0, 1, 2))
  )
})

test_that(".parse_authors handles list input and rejects non-standard input", {
  expect_equal(.parse_authors(c("_Alice_", "_Bob_")), c("Alice", "Bob"))
  expect_equal(.parse_authors(NULL), character(0))
  expect_equal(.parse_authors(42), character(0))
})

test_that(".parse_authors stops at the dates and the credits", {
  expect_equal(
    .parse_authors("_N. J. A. Sloane_ and _Mira Bernstein_, Apr 28 1994"),
    c("N. J. A. Sloane", "Mira Bernstein")
  )
  expect_equal(
    .parse_authors("Simon Plouffe and _N. J. A. Sloane_"),
    c("Simon Plouffe", "N. J. A. Sloane")
  )
  expect_equal(
    .parse_authors("_Enoch Haga_ and _G. L. Honaker, Jr._, Apr 09 2000"),
    c("Enoch Haga", "G. L. Honaker, Jr.")
  )
  expect_equal(
    .parse_authors(paste0(
      "_N. J. A. Sloane_, Apr 14 2010, based on a ",
      "communication from _Don Knuth_"
    )),
    "N. J. A. Sloane"
  )
  expect_equal(
    .parse_authors(paste0(
      "_N. J. A. Sloane_ and _Mira Bernstein_, following a ",
      "suggestion from _Marc LeBrun_"
    )),
    c("N. J. A. Sloane", "Mira Bernstein")
  )
  expect_equal(
    .parse_authors(paste0(
      "_Emeric Deutsch_, Feb 16 2011 (based on communication ",
      "from _Vladeta Jovovic_)"
    )),
    "Emeric Deutsch"
  )
  expect_equal(
    .parse_authors(paste0(
      "_Artur Jasinski_ with assistance from Bob Hanlon, Oct ",
      "14 2008"
    )),
    "Artur Jasinski"
  )
  expect_equal(
    .parse_authors(paste0(
      "_N. J. A. Sloane_. Entry revised by _Eric W. ",
      "Weisstein_, Jun 12 2012"
    )),
    "N. J. A. Sloane"
  )
  expect_equal(
    .parse_authors("Originally submitted by _Clark Kimberling_, Aug 27 2008"),
    "Clark Kimberling"
  )
  expect_equal(
    .parse_authors("_Pierre CAMI_, Apr 28, 2012"),
    "Pierre CAMI"
  )
})

test_that(".parse_offset handles list input and rejects non-standard input", {
  expect_equal(.parse_offset(c(0, 2)), c(0L, 2L))
  expect_equal(.parse_offset(NULL), integer(0))
  expect_equal(.parse_offset(42), integer(0))
})

test_that(".parse_keywords takes lists, rejects other input", {
  expect_equal(.parse_keywords(c("nonn", "easy")), c("nonn", "easy"))
  expect_equal(.parse_keywords(NULL), character(0))
  expect_equal(.parse_keywords(42), character(0))
})

test_that("plot.Sequence uses the b-file, else $data", {
  payload <- .build_seq_json(list(id = "M0001 N0001", data = "1,1,2,3,5,8"))
  testthat::local_mocked_bindings(
    .oeis_get_text = .fake_get_text_for(payload,
      bfile_text = "0 1\n1 1\n2 2\n3 3\n4 5\n5 8\n6 13\n"
    )
  )
  seq <- Sequence("A000045")

  p <- plot(seq, show = FALSE, return_plot = TRUE)
  expect_equal(length(p$layers[[1]]$data$y), 7)

  seq$bfile <- structure(list(oeis_id = seq$id, indices = NULL, data = NULL),
    class = "BFile"
  )
  p2 <- plot(seq, show = FALSE, return_plot = TRUE)
  expect_equal(length(p2$layers[[1]]$data$y), 6)
})

# A sequence from a minimal record with other fields, without a request.
.fake_sequence <- function(id = "A000045", ...) {
  .new_sequence(id, list(name = "Fibonacci", data = "0,1,1", ...))
}

test_that("ext joins the extensions", {
  seq <- .fake_sequence(ext = list("More terms", "Typo fixed"))
  expect_equal(seq$ext, "More terms\nTypo fixed")
  expect_equal(.fake_sequence()$ext, "")
})

test_that("either of the old M and N numbers can be missing", {
  none <- .fake_sequence()
  expect_null(none$m_id)
  expect_null(none$n_id)
  only_m <- .new_sequence("A004001", list(id = "M0276"))
  expect_equal(only_m$m_id, "M0276")
  expect_null(only_m$n_id)
  only_n <- .new_sequence("A213385", list(id = "N0320"))
  expect_null(only_n$m_id)
  expect_equal(only_n$n_id, "N0320")
})

test_that("get_adjacent_ids gives the nearest A-numbers", {
  seq <- .fake_sequence()
  expect_equal(get_adjacent_ids(seq, 1), c("A000044", "A000046"))
  expect_equal(get_adjacent_ids(seq)[c(1, 6)], c("A000042", "A000048"))
  expect_equal(get_adjacent_ids(seq, 0), character())
  expect_equal(
    get_adjacent_ids(.fake_sequence("A000002"), 2),
    c("A000001", "A000003", "A000004")
  )
  expect_equal(get_adjacent_ids(.fake_sequence("A100000"), 1)[2], "A100001")
  expect_error(get_adjacent_ids(seq, -1), "non-negative")
  expect_error(get_adjacent_ids(seq, 1.5), "integer")
})

test_that("get_context_ids ignores titles and other lines", {
  testthat::local_mocked_bindings(
    .oeis_get_text = function(url, timeout = 10) {
      expect_equal(url, "https://oeis.org/A000045")
      expect_equal(timeout, 3)
      paste0(
        '<div class=sectline>Cf. <a href="/A000032">A000032</a>.</div>\n',
        "<div class=sectline>Sequence in context: ",
        '<a href="/A039834" title="See A000045.">A039834</a> * ',
        '<a href="/A324969" title="Unlabeled">A324969</a></div>\n',
        "<div class=sectline>Adjacent sequences: ",
        '<a href="/A000044">A000044</a></div>'
      )
    }
  )
  ids <- get_context_ids(.fake_sequence(), timeout = 3)
  expect_equal(ids, c("A039834", "A324969"))
})

test_that("get_context_ids fails if the page lacks the line", {
  testthat::local_mocked_bindings(
    .oeis_get_text = function(url, timeout = 10) "<html>Other</html>"
  )
  expect_error(get_context_ids(.fake_sequence()), "A000045 has no")
})

test_that("as.data.frame gives one row with the main fields", {
  seq <- .fake_sequence(
    id = "A000045", keyword = "nonn,core", offset = "0,4",
    author = "_Ann A_, _Bob B_", references = 6214L, revision = 2660L,
    created = "1991-04-30T03:00:00-04:00"
  )
  df <- as.data.frame(seq)
  expect_equal(dim(df), c(1, 13))
  expect_named(df, c(
    "id", "name", "data", "offset", "keyword", "author", "ext", "m_id",
    "n_id", "references", "revision", "created", "time"
  ))
  expect_equal(df$data, "0,1,1")
  expect_equal(df$offset, "0,4")
  expect_equal(df$keyword, "nonn,core")
  expect_equal(df$author, "Ann A, Bob B")
  expect_equal(df$references, "6214")
  expect_equal(df$m_id, NA_character_)
  expect_equal(df$created, seq$created)
  expect_true(is.na(df$time))

  # An entry without optional fields can be bound to the others
  both <- rbind(df, as.data.frame(.fake_sequence("A000046")))
  expect_equal(both$id, c("A000045", "A000046"))
  expect_s3_class(both$created, "POSIXct")
})
