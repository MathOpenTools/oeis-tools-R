# oeis.tools plan

## Status

- **0.3.1 accepted on CRAN** (first release; submitted 2026-09-26 from commit
  `69a2a93`, tag `v0.3.1`). README now carries CRAN badges and
  `install.packages("oeis.tools")`.
- GitHub release `v0.3.1` published 2026-10-13.

## Next steps

### Next version (0.3.2 or later)

- Remove `lintr` from `Suggests` in DESCRIPTION. Nothing in `R/`, `tests/` or
  `vignettes/` uses it; only the lint workflow does, and that installs it
  separately (`extra-packages: any::lintr`).

### Port from OEIS.R (done 2026-12-23)

`OEIS.R` (github.com/EnriquePH/OEIS.R, 0.2.0, archived) is superseded by this
package. Ported, the same as in the Python package: `oeis_search()`,
`oeis_total_sequences()`, the field `ext`, `get_adjacent_ids()`,
`get_context_ids()` and `as.data.frame()`.

Not ported: `OEIS_status()` (not in the JSON API), `OEIS_cf()` (the same as
`get_xref_ids()`), `OEIS_formerly()` (already in `m_id` and `n_id`),
`OEIS_xml()`, `OEIS_internal_format()` (old page format) and
`OEIS_mathematica()` (already in `Sequence$mathematica`).
