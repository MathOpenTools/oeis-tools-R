# oeis.tools (development version)

* New `oeis_search()` searches the OEIS by text or by terms and returns up to
  100 complete `Sequence` objects from a single request; `as.data.frame()`
  turns them into a table.
* New `get_triangle()`, `get_triangle_diagonal()` and `get_triangle_cells()`
  read a b-file as a triangle, by row, diagonal or cell, as in the Python
  package. Sixteen triangles are registered (`TRIANGLE_LAYOUTS`); any other
  one can be described with `TriangleLayout()`. The terms are downloaded once
  per session, until `clear_triangle_cache()` is called.
* `Sequence()` keeps the extensions of the entry in `ext`. New
  `get_adjacent_ids()` and `get_context_ids()` give the nearest sequences by
  A-number and by terms, and `as.data.frame()` turns a sequence into one row.
* New `oeis_total_sequences()` returns the number of sequences in the OEIS.
* `Sequence()$n_id` is right when the entry has an N-number but no M-number,
  such as A213385; it was stored in `m_id`.
* `Sequence()` downloads the b-file the first time it is used, not when the
  object is created: one request less when only the metadata is needed.
* The new field `error` of a `BFile` tells a failed download
  (`"oeis_download_error"`) from a malformed b-file (`"oeis_parse_error"`).
  A malformed b-file now gives a warning too, as documented.
* `Sequence()$author` and `get_bibtex()` split the authors joined by "and"
  (A007318) and leave out the credits after them, such as "based on a
  communication from".
* The help of `Sequence()` lists its fields, and the README examples show the
  current OEIS output.
* The GitHub organization is now MathOpenTools: `URL`,
  `BugReports` and the README use the new name.
* The README shows four badges (CRAN, R-CMD-check, R version, licence).
* The code keeps to 79 characters per line (`.lintr`), and every source
  file starts with a copyright line. Nothing changes for users.
* REUSE 3.3: SPDX headers (MIT; MathOpenTools as organization, Enrique
  Pérez Herrero as copyright holder), `REUSE.toml` for the rest and the
  licence text in `LICENSES/`, all left out of the package; CI runs
  `reuse lint`.

# oeis.tools 0.3.1

## Breaking changes

* `create_bfile()` no longer writes to the working directory by default:
  `output_path` must now be supplied.

## Bug fixes and improvements

* New `oeis_available()` reports whether the OEIS web service can be reached
  (it may refuse requests from some cloud and CI hosts).
* `get_graph_image()` failed whenever 'IRdisplay' was installed (it passed an
  argument `display_png()` does not accept). It now calls `display_png()`
  correctly, and only inside a Jupyter kernel.
* HTTP requests now identify themselves with an `oeis.tools` User-Agent
  instead of a browser User-Agent string. (The 0.3.0 NEWS incorrectly said
  this was already the case.)
* Network and HTTP failures now raise an informative error naming the URL,
  and `Sequence()` reports a clear error when no OEIS entry exists.

## Documentation

* Every exported function now has examples; examples that need the internet
  run only when `oeis_available()` is `TRUE`.
* Documented the return value of `plot.Sequence()`.
* New package title and description.

# oeis.tools 0.3.0

## New features

* `Sequence` gains `get_bibtex()`, `get_data_values()`, `get_graph_image()`,
  `get_graph_png()` and `get_keyword_description()`.
* `BFile` gains `get_bfile_indices()`; new `create_bfile()` helper.
* `plot_data()` supports overlaying several b-files on one plot (`p` argument)
  and returning the plot object (`return_plot`).

## Documentation

* New "Getting started" vignette and expanded README.
* Public API now mirrors the Python
  [oeis-tools](https://github.com/MathOpenTools/oeis-tools) package.
* Added citation information (`citation("oeis.tools")` and `CITATION.cff`).

## Internal

* Expanded test suite; package passes `R CMD check --as-cran`.

# oeis.tools 0.2.0

* Initial release: `Sequence` and `BFile` S3 classes, OEIS metadata and
  b-file fetching, `gmp::bigz` term storage, and `ggplot2` plotting.
