# cleanNPN

<!-- badges: start -->
[![R-CMD-check](https://github.com/pitt-songlab/cleanNPN/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pitt-songlab/cleanNPN/actions)
[![R-universe status](https://pitt-songlab.r-universe.dev/badges/cleanNPN)](https://pitt-songlab.r-universe.dev/cleanNPN)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)
<!-- badges: end -->

cleanNPN provides tools for cleaning phenophase observation data from the
[USA National Phenology Network (USA-NPN)](https://www.usanpn.org), and for
calculating metrics such as the day of first "yes" from the cleaned data. It
is intended for researchers who work with USA-NPN status and intensity data.

Raw status records can contain conflicting reports from different observers,
isolated "yes" or "no" records that don't fit the surrounding observations,
and records outside the biologically plausible part of the year. cleanNPN
lets you filter these out with a configurable sequence of steps.

Key features:

- Resolve conflicting reports by keeping the record from the most experienced observer
- Filter records using counts of "no" records before, and "yes" records after, each observation
- Restrict records to a day-of-year window
- Calculate the day of first "yes" for each individual, phenophase, and year
- Download example red maple data directly from the USA-NPN

## Installation

Install the released version from [R-universe](https://pitt-songlab.r-universe.dev):

``` r
install.packages(
  "cleanNPN",
  repos = c("https://pitt-songlab.r-universe.dev", "https://cloud.r-project.org")
)
```

Or install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("pitt-songlab/cleanNPN")

# or with remotes
# install.packages("remotes")
remotes::install_github("pitt-songlab/cleanNPN")
```

### System requirements

- R (>= 4.1.0), because the package uses the native pipe `|>`
- Required packages (installed automatically): dplyr, lubridate, rlang, rnpn, slider
- An internet connection is needed only for `download_test_data()`

## Quick Start

The package includes two example datasets of red maple (*Acer rubrum*)
observations from 2025: `df_leaf` and `df_flower`.

``` r
library(cleanNPN)

# Resolve observer conflicts, keep records followed by at least one "yes"
# within 7 days, and restrict to days 60-200
cleaned <- clean_data(
  df_leaf,
  calculate_observation_option = "by_year",
  min_trailing_yes = 1, trailing_window_days = 7,
  min_doy = 60, max_doy = 200
)

# Day of year of the first "yes" for each individual, phenophase, and year
calc_first_yes(cleaned)
```

## Usage

### Example 1: Run the full cleaning sequence

`clean_data()` runs up to four steps, and each step runs only when its
arguments are supplied. Progress messages are printed for each step; wrap the
call in `suppressMessages()` to silence them.

``` r
cleaned <- clean_data(
  df_leaf,
  calculate_observation_option = "all_years",
  min_leading_no = 1, leading_window_days = 7,
  min_trailing_yes = 1, trailing_window_days = 7,
  min_doy = 60, max_doy = 200
)
```

### Example 2: Use the steps individually

Each step is also available as its own function, so you can inspect
intermediate results.

``` r
resolved <- clean_by_resolving_conflict(df_flower, "by_year")
counted  <- clean_by_trailing_yes(resolved, trailing_window_days = 7)
in_window <- clean_by_window(counted, min_doy = 60, max_doy = 200)
```

### Example 3: Download fresh data

``` r
leaf_obs <- download_test_data("leaf")
```

## Function Reference

| Function | Description |
|---|---|
| `clean_data()` | Run any combination of the cleaning steps in one call |
| `clean_by_resolving_conflict()` | Keep the record from the most experienced observer when observers disagree |
| `clean_by_leading_no()` | Count "no" records in a window *before* each observation |
| `clean_by_trailing_yes()` | Count "yes" records in a window *after* each observation |
| `clean_by_window()` | Keep only records within a day-of-year range |
| `calc_first_yes()` | Find the day of first "yes" per individual, phenophase, and year |
| `download_test_data()` | Download example red maple data from the USA-NPN |

## Documentation

- [R-universe page](https://pitt-songlab.r-universe.dev/cleanNPN)
- Help pages: `?clean_data`, or `help(package = "cleanNPN")`
- Vignette: `vignette("getting-started")`

## Data

| Dataset | Description |
|---|---|
| `df_leaf` | 2,248 red maple leaf phenophase records from 2025 |
| `df_flower` | 1,907 red maple flower phenophase records from 2025 |

Both datasets have 24 columns and come from the
[USA National Phenology Network](https://www.usanpn.org). See `?df_leaf` for
a description of each column.

## Testing

The package has [testthat](https://testthat.r-lib.org) unit tests covering all
exported functions. To run them from within R or RStudio, with your working
directory set to the package root:

``` r
devtools::test()
```

## Citation

To cite this package in publications, run `citation("cleanNPN")` in R, or use:

Shepherd B, Song Y (2026). *cleanNPN: Reproducible Workflow for Cleaning National Phenology Network Status and Intensity Data*. <https://github.com/pitt-songlab/cleanNPN>.

## Community Guidelines

Contributions are welcome! Please read the
[contributing guidelines](.github/CONTRIBUTING.md).

- Report bugs or request features via [GitHub Issues](https://github.com/pitt-songlab/cleanNPN/issues)
- Submit pull requests against the `main` branch

If you report a bug, please include a minimal reproducible example (reprex).
For questions about usage or a specific workflow, please open an issue on
[GitHub Issues](https://github.com/pitt-songlab/cleanNPN/issues).

## License

This package is released under the [MIT License](LICENSE).

## Acknowledgments

## Acknowledgments

cleanNPN works with data collected by the volunteer and professional observers
who contribute to [Nature's Notebook](https://www.usanpn.org/nn), the
observation program of the
[USA National Phenology Network](https://www.usanpn.org). Thank you to the
USA-NPN and its observers for making these data openly available.

Data access in this package relies on the
[rnpn](https://github.com/usa-npn/rnpn) package.

## Contact

Please use [GitHub Issues](https://github.com/pitt-songlab/cleanNPN/issues) for questions and bug reports.
