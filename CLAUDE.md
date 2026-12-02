# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working
with code in this repository.

## Overview

**lotri** provides a domain specific language for building symmetric,
block diagonal matrices – the omega and sigma matrices of the nlmixr2
ecosystem. It is mixed R and C/C++: the DSL is parsed in R
(`R/lotri.R`), while block concatenation and the nesting/repeat
machinery live in C (`src/lotriLstToMat.*`, `src/matlist.*`,
`src/lotriNest.*`).

## Build and Development Commands

``` sh
R CMD INSTALL .                       # install
Rscript -e 'devtools::document()'     # regenerate man/ and NAMESPACE
Rscript -e 'devtools::test()'         # run the test suite
R CMD build . && R CMD check --as-cran lotri_*.tar.gz
air format .                          # format R code (air 0.11.0, air.toml)
Rscript -e 'lintr::lint_package()'    # lint, as the lint.yaml CI job does
```

CI checks both formatting (`format-check.yaml`) and lints (`lint.yaml`,
`LINTR_ERROR_ON_LINT`), so run `air format .` and
[`lintr::lint_package()`](https://lintr.r-lib.org/reference/lint.html)
before pushing. `air.toml` skips the DSL calls
([`lotri()`](https://nlmixr2.github.io/lotri/reference/lotri.md),
`ini()`, `model()`,
[`quote()`](https://rdrr.io/r/base/substitute.html)), so spacing inside
a [`lotri()`](https://nlmixr2.github.io/lotri/reference/lotri.md) call
in `R/` must be fixed by hand. Put `# fmt: skip` above a statement
holding a literal matrix that air would explode one value per line. air
moves a trailing `{ # nolint` into the function body, where it
suppresses nothing; use `# nolint next: <linter>.` on the line above
instead.

Set `NOT_CRAN=true` when running the suite locally, or the randomized
property tests are skipped.

After changing anything in `src/`, remove the stale objects
(`rm -f src/*.o src/*.so`) before reinstalling; `make` will otherwise
report “Nothing to be done” and quietly keep the old C.

## Key conventions

- **Never use `:::` in a test file.** testthat sources test files inside
  the package’s own namespace, so both exported and non-exported
  (`.foo`) internal functions are directly callable by name –
  `lotri:::.lotriSameSplit(...)` should just be `.lotriSameSplit(...)`,
  and `lotri:::.lotriGetMatrixFromEnv(...)` should just be
  `.lotriGetMatrixFromEnv(...)`. `:::` is unnecessary and CodeFactor’s
  `lintr-undesirable_operator_linter` flags it on every PR that
  introduces one.

- **A new matrix attribute must not be a prefix of, or prefixed by, an
  existing one.** [`attr()`](https://rdrr.io/r/base/attr.html) partial
  matches by default, so adding `lotriSame` alongside
  `lotriLabels`/`lotriFix`/`lotriPriors` made `attr(x, "lotri")`
  ambiguous. Read the condition property list with
  `attr(x, "lotri", exact=TRUE)`.

- **Setting any `lotri*` attribute requires the `lotriFix` class.**
  Without `class(x) <- c("lotriFix", class(x))`,
  [`print()`](https://rdrr.io/r/base/print.html),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) and
  [`as.expression()`](https://rdrr.io/r/base/expression.html) dispatch
  to the default methods and the attribute is silently invisible.

- **The parser’s row counters are load bearing.** `env$eta1` means
  different things in the plus form (the block’s base) and the line form
  (the block’s first row, with `env$lastN` counting its rows). A branch
  that opens or extends a block must settle a preceding line-form block
  with `.resetLastN()` first, or it writes on top of it. Several silent
  wrong-matrix bugs have come from exactly this.

- **Check a candidate parser bug against the base commit before treating
  it as a regression.** Install the unmodified package to a separate
  library (`R CMD INSTALL -l /tmp/mainlib ~/src/lotri`) and compare; a
  good deal of surprising behaviour is long standing.

## CRAN tests: never assert on timing

- Never put a wall-clock timing expectation in a test that can run on
  CRAN: no `expect_lt()`/`expect_true()` on
  [`Sys.time()`](https://rdrr.io/r/base/Sys.time.html) differences,
  [`system.time()`](https://rdrr.io/r/base/system.time.html),
  [`proc.time()`](https://rdrr.io/r/base/proc.time.html),
  `bench`/`microbenchmark` results, or any other elapsed-time threshold.
  CRAN check machines are shared and heavily loaded, so elapsed time
  there is random and a timing assertion fails at random. Example:
  nlmixr2plot `test-model-diagram.R` asserted a `modelGraph()` call took
  \< 30 s; on CRAN it took 48.4 s and failed.
- Test the result, not the speed. If a speed regression guard is really
  needed, put it only in a test that starts with `skip_on_cran()` (or
  the package’s own CRAN skip helper), and never in examples or
  vignettes.
- Tests that take more than a few seconds should also skip on CRAN.
