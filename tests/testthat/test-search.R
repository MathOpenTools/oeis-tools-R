# SPDX-License-Identifier: MIT
# Organization: MathOpenTools
# Copyright (c) 2026 Enrique Pérez Herrero
.FOUND <- paste0(
  '[{"number":45,"name":"Fibonacci numbers","data":"0,1,1,2"},',
  '{"number":108,"name":"Catalan numbers","data":"1,1,2,5"}]'
)

# Fake .oeis_get_text() that records the requested URLs in `log$urls`.
.fake_search <- function(json = .FOUND, text = "", log = new.env()) {
  function(url, timeout = 10) {
    log$urls <- c(log$urls, url)
    log$timeout <- timeout
    if (grepl("fmt=json", url, fixed = TRUE)) json else text
  }
}

test_that("oeis_search returns complete sequences in one request", {
  log <- new.env()
  local_mocked_bindings(.oeis_get_text = .fake_search(log = log))

  results <- oeis_search("  keyword:core fibonacci ")

  expect_s3_class(results, "oeis_search")
  expect_length(results, 2)
  expect_s3_class(results[[1]], "Sequence")
  expect_equal(results[[1]]$id, "A000045")
  expect_equal(results[[2]]$id, "A000108")
  expect_equal(results[[2]]$data, gmp::as.bigz(c(1, 1, 2, 5)))
  expect_equal(log$urls, paste0(
    "https://oeis.org/search?q=keyword%3Acore%20fibonacci",
    "&n=10&sort=relevance&fmt=json"
  ))
})

test_that("oeis_search joins terms and passes its options", {
  log <- new.env()
  local_mocked_bindings(.oeis_get_text = .fake_search(log = log))

  oeis_search(c(1, -2, 1e15), limit = 100, sort = "number", timeout = 3)
  expect_match(log$urls, "q=1%2C-2%2C1000000000000000&n=100", fixed = TRUE)
  expect_match(log$urls, "sort=number", fixed = TRUE)
  expect_equal(log$timeout, 3)

  oeis_search(gmp::as.bigz(2)^100)
  expect_match(log$urls[2], "q=1267650600228229401496703205376", fixed = TRUE)
})

test_that("oeis_search never returns more than `limit`", {
  local_mocked_bindings(.oeis_get_text = .fake_search())
  expect_length(oeis_search("fibonacci", limit = 1), 1)
})

test_that("oeis_search rejects wrong arguments without a request", {
  log <- new.env()
  local_mocked_bindings(.oeis_get_text = .fake_search(log = log))

  expect_error(oeis_search("  "), "empty")
  expect_error(oeis_search(numeric()), "empty")
  expect_error(oeis_search(c(1.5, 2)), "integers")
  expect_error(oeis_search(c(1, NA)), "integers")
  expect_error(oeis_search(c("a", "b")), "string or a vector")
  expect_error(oeis_search("fibonacci", limit = 0), "limit")
  expect_error(oeis_search("fibonacci", limit = 101), "limit")
  expect_error(oeis_search("fibonacci", limit = 2.5), "limit")
  expect_error(oeis_search("fibonacci", sort = "bogus"), "sort")
  expect_null(log$urls)
})

test_that("oeis_search tells no results from too many", {
  local_mocked_bindings(
    .oeis_get_text = .fake_search("null", "No results.")
  )
  none <- oeis_search("zzqqxx")
  expect_s3_class(none, "oeis_search")
  expect_length(none, 0)
  expect_equal(dim(as.data.frame(none)), c(0L, 3L))

  local_mocked_bindings(
    .oeis_get_text = .fake_search("null", "Too many results. Please narrow.")
  )
  expect_error(oeis_search("the"), "Too many results.*the")
})

test_that("oeis_search results print, subset and convert to a data frame", {
  local_mocked_bindings(.oeis_get_text = .fake_search())
  results <- oeis_search("fibonacci")

  expect_output(print(results), "2 results\nA000045  Fibonacci numbers\n")
  expect_equal(
    as.data.frame(results[2]),
    data.frame(id = "A000108", name = "Catalan numbers", data = "1,1,2,5")
  )
})

test_that("Sequence downloads the b-file once, when it is used", {
  log <- new.env()
  local_mocked_bindings(
    .oeis_get_text = .fake_search(text = "0 0\n1 1\n", log = log)
  )

  seq <- Sequence("A000045")
  expect_length(log$urls, 1)

  expect_equal(get_bfile_info(seq)$length, 2)
  expect_s3_class(seq$bfile, "BFile")
  expect_length(log$urls, 2)
})
