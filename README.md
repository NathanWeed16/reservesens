# reservesens

`reservesens` calculates how observed incremental claims affect Mack
chain-ladder reserve point estimates. It accepts a cumulative triangle and
returns derivatives for each observed claim cell, both by reserve accident
year and for the total reserve. It can also fully recalculate reserves after a
finite claim change, allowing the derivative approximation to be checked.

## Installation

Install the package from this GitHub repository with:

```r
install.packages("remotes")
remotes::install_github("NathanWeed16/reservesens")
```

Install from `NathanWeed16/reservesens` after the repository is published.
From a local checkout of this repository, install with `R CMD INSTALL .`.

The analytical functions use base R. The optional 3-D bar plot requires the
`plot3D` package.

## Quick start

```r
library(reservesens)

# Rows are accident years; columns are development periods.
cumulative <- matrix(
  c(100, 150, 180,
    120, 170, NA,
    150, NA,  NA),
  nrow = 3,
  byrow = TRUE
)

incremental <- cumulative_to_incremental(cumulative)
sensitivity <- mack_reserve_sensitivity(cumulative)
sensitivity$total_reserve

# Change the first incremental claim by 1 and compare actual vs. predicted.
finite_reserve_change(cumulative, 1, 1, delta = 1)$total
```

The derivative is local: multiplying it by a claim change gives a first-order
prediction. `finite_reserve_change()` returns the actual result after refitting
the development factors as well as that prediction.

## Checks and development

Run the package checks from the repository root with:

```sh
R CMD check .
```

The test suite is in `tests/`. The profiling script in `inst/benchmarks/` is
optional and is not run during package checks.

## Method

The analytical formulas generalize the impact-function formulas in Avanzi,
Lavender, Taylor et al. (2024), “On the impact of outliers in loss reserving,”
*European Actuarial Journal*, 14, 257–296,
<https://doi.org/10.1007/s13385-023-00356-2>.

