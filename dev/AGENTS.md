# AGENTS.md

R package `broom.helpers` (CRAN): helpers to work with
[`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
tibbles from regression models. GPL-3, maintained by Joseph Larmarange.

## Commands

``` r

# install dev deps (Suggests are heavy/optional: brms, glmmTMB, lme4, ...)
devtools::install_deps()

# regenerate docs (roxygen2 markdown = TRUE); NEVER hand-edit man/*.Rd or NAMESPACE
devtools::document()

# tests (testthat edition 3)
devtools::test()                                  # all
devtools::test(filter = "tidy_plus_plus")         # one file
devtools::load_all(); testthat::test_file("tests/testthat/test-add_n.R")

# lint (CI runs lintr::lint_package() with LINTR_ERROR_ON_LINT=true)
lintr::lint_package()

# full check (CI matrix: macOS, Windows, R-devel/release/oldrel on Ubuntu)
devtools::check()
```

Lint config (`.lintr`): line length 100; `object_name_linter`,
`object_length_linter`, `object_usage_linter` disabled.

## Architecture

- Two function families, one file per function in `R/`:
  - `model_*()` inspect a fitted model object
    (e.g. [`model_get_terms()`](https://larmarange.github.io/broom.helpers/dev/reference/model_get_terms.md),
    [`model_identify_variables()`](https://larmarange.github.io/broom.helpers/dev/reference/model_identify_variables.md)).
  - `tidy_*()` transform the
    [`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html)
    tibble
    (e.g. [`tidy_add_reference_rows()`](https://larmarange.github.io/broom.helpers/dev/reference/tidy_add_reference_rows.md)).
- [`tidy_plus_plus()`](https://larmarange.github.io/broom.helpers/dev/reference/tidy_plus_plus.md)
  (R/tidy_plus_plus.R) is the all-in-one orchestrator; its roxygen
  header lists the exact order of `tidy_*` steps. If you add a step
  there, update that list.
- Variable/term selectors use **cards/gtsummary syntax** via
  [`cards::process_selectors()`](https://pharmaverse.github.io/cards/reference/process_selectors.html)
  / `process_formula_selectors()`, not bare tidyselect. dplyr helpers
  (`all_of`, `where`, …) are re-exported in `R/reexport.R`.
- Optional-model support is guarded by
  [`assert_package()`](https://larmarange.github.io/broom.helpers/dev/reference/assert_package.md)
  (R/assert_package.R); tests use `skip_if_not_installed()` heavily
  since many Suggests are optional.

## Data

`data/supported_models.rda` is generated from `data-raw/DATASET.R`
(`usethis::use_data()`). Edit `data-raw/DATASET.R` and re-run it; do not
edit the `.rda` by hand. It is rendered in the vignette and in
[`?supported_models`](https://larmarange.github.io/broom.helpers/dev/reference/supported_models.md).

## Git

- **Never commit directly.** All commits must be reviewed by a human
  first. Prepare changes and leave them staged/unstaged for the
  maintainer to review and commit.

## Conventions

- New behavior changes get an entry under
  `# broom.helpers (development version)` at the top of `NEWS.md`.
- Test files mirror source: `tests/testthat/test-<function>.R`. No
  snapshot tests (no `_snaps/` dir).
- `vignettes/articles/` is in `.Rbuildignore` (not built into the
  package); only `vignettes/broom-helpers.Rmd` is.
- `lifecycle` is available as an Rd macro (`RdMacros: lifecycle`) for
  deprecation notices.
- Releases: bump version in DESCRIPTION + NEWS.md, update
  `cran-comments.md`, run revdep checks via the `recheck` workflow
  (`.github/workflows/recheck.yml`).

## CI

GitHub Actions: `R-CMD-check.yaml` (5 configs, `--no-manual`),
`lint.yaml`, `test-coverage.yaml` (covr → codecov), `pkgdown.yaml` (on
release/push).
