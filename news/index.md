# Changelog

## csquares v0.1.1.0011

- More consistent spelling of ‘c-squares’ throughout the documentation
  (see [PR](https://github.com/pepijn-devries/csquares/pull/58)
  [\#58](https://github.com/pepijn-devries/csquares/issues/58)),
  following these rules:
  - “csquares”, when specifically referring to this package or the S3
    class.
  - “c-squares”, in running text.
  - “C-squares”, at the beginning of a sentence.
  - “C-Squares”, when title case is required.
  - “c-square”, singular form without an “s” when referring to a single
    grid cell.
- Split large functions into smaller ones in
  [PR](https://github.com/pepijn-devries/csquares/pull/57)
  [\#57](https://github.com/pepijn-devries/csquares/issues/57)
- Added [pkgcheck](https://docs.ropensci.org/pkgcheck/) workflow in
  [commit
  630509a](https://github.com/pepijn-devries/csquares/pull/54/changes/630509aa288a0fa124598e29375859dbb770d332)
- Merged `"csquares-objects"` and `"tidy"` vignettes into a single
  vignette, which is used as ‘Get started’ `pkgdown` page. As suggested
  by
  [robitalec](https://github.com/ropensci/software-review/issues/830#issuecomment-7779429720)
  in [commit
  9c950cb](https://github.com/pepijn-devries/csquares/commit/9c950cbddb8f57340ef44343a53eca9570fea4f2)
- Added simplified world map for demonstration purposes in [commit
  e17fa65](https://github.com/pepijn-devries/csquares/commit/e17fa65c711a90de0409239be2dcb8675da1e4cd)
- Formatted code with [Air](https://posit-dev.github.io/air/) in [commit
  a2ab944](https://github.com/pepijn-devries/csquares/commit/a2ab9444e843010a8e3cba68be3009157f98462f)
- Addressed `jarl` issues as reported by
  [robitalec](https://github.com/ropensci/software-review/issues/830#issuecomment-7779429720)
  in [commit
  0a71545](https://github.com/pepijn-devries/csquares/commit/0a71545042bdb3b9772d92f3dec1069c8d76d000)
- Added rOpenSci badge to README in [commit
  014e831](https://github.com/pepijn-devries/csquares/commit/014e831e6afd63f607a0f711663f2a0b958de4d1)
- Fix for failing test as reported by
  [maurolepore](https://github.com/ropensci/software-review/issues/830#issuecomment-7112997864)
  in [commit
  39d06a](https://github.com/pepijn-devries/csquares/commit/39d06a04a5783f484e3b7dcb6d66d9036ce38cf9)

## csquares v0.1.1

CRAN release: 2026-11-23

- Added reference to Rees (2015)
- Added
  [`vignette("boundary-cases")`](https://pepijn-devries.github.io/csquares/articles/boundary-cases.md)
- Replaced deprecated tidyverse function calls
- Fix for [issue](https://github.com/pepijn-devries/csquares/issues/38)
  [\#38](https://github.com/pepijn-devries/csquares/issues/38)
- Redesigned logo
- Organised reference page
- Cleaned code to pass `pkgcheck::pkgcheck()`
- Reduced dependency footprint
- Corrected some typos

## csquares v0.1.0

CRAN release: 2024-08-29

- Added code coverage workflow and badge
- Improved test coverage
- Reduce file size of vignettes
- Several minor fixes

## csquares v0.0.7

CRAN release: 2024-07-25

- Added functions to convert ICES rectangles
- Added tidyverse join operations
- Added vignettes:
  - `vignette("tidy")`
  - `vignette("csquares-objects")`
  - [`vignette("ices")`](https://pepijn-devries.github.io/csquares/articles/ices.md)
- Methods that (potentially) rename columns should update the value for
  the `csquares_col` attribute. This is now fixed for:
  `names.csquares()` and
  [`cbind.csquares()`](https://pepijn-devries.github.io/csquares/reference/csquares-methods.md)
- Implemented `vctrs` cast mechanisms
- Better methods for showing and printing `csquares`

## csquares v0.0.6

CRAN release: 2024-07-19

- Improved support for tidyverse and base generics
  - C-squares properties are now preserved when calling tidyverse and
    base methods
- Implementation of
  [`summarise.csquares()`](https://pepijn-devries.github.io/csquares/reference/tidyverse.md)
  is changed to better match tidyverse generic
  - The previous implementation of
    [`summarise.csquares()`](https://pepijn-devries.github.io/csquares/reference/tidyverse.md)
    (\<= v0.0.5) is migrated to
    [`resample_csquares()`](https://pepijn-devries.github.io/csquares/reference/resample_csquares.md)
- Several minor corrections

## csquares v0.0.5

CRAN release: 2024-07-05

- Added function to expand wildcards
- Added function to match wildcards
- Added vignette about wildcards
- Added multiple methods for base and tidyverse S3 generics
- Added self tests
- Several minor corrections

## csquares v0.0.3

CRAN release: 2024-06-24

- Initial release
- Features to encode and decode c-squares
