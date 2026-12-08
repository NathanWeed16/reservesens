# Base-R test suite for the package. These checks run as part of R CMD check
# and deliberately avoid requiring optional triangle or testing packages.

library(reservesens)

# Define a small cumulative triangle to test functions on
triangle <- matrix(
  c(100, 150, 180,
    120, 170, NA,
    150, NA,  NA),
  nrow = 3,
  byrow = TRUE,
  dimnames = list(paste0("AY", 1:3), paste0("Dev", 1:3))
)

# Compare the expected incremental triangle with the actual obtained incremental triangle and
# stop if the two are not identical in dimension and content
incremental <- cumulative_to_incremental(triangle)
expected_incremental <- matrix(
  c(100, 50, 30,
    120, 50, NA,
    150, NA, NA),
  nrow = 3,
  byrow = TRUE,
  dimnames = dimnames(triangle)
)
stopifnot(isTRUE(all.equal(incremental, expected_incremental)))
stopifnot(identical(dimnames(incremental), dimnames(triangle)))

# Independent reserve refit used as the numerical reference for finite
# differences. This starts from incremental data and repeats the model steps.
recalculate_reserves <- function(incremental_triangle) {

  # First, rebuild the cumulative triangle
  n <- nrow(incremental_triangle)
  cumulative <- incremental_to_cumulative(incremental_triangle)

  # Compute the development factors from scratch
  factors <- numeric(max(0L, n - 1L))
  if (n > 1L) {
    for (s in seq_len(n - 1L)) {
      rows <- seq_len(n - s)
      factors[s] <- sum(cumulative[rows, s + 1L]) /
        sum(cumulative[rows, s])
    }
  }

  # Compute the reserve for each accident year i
  vapply(seq_len(n), function(i) {
    first_factor <- n - i + 1L
    indices <- if (first_factor < n) {
      seq.int(first_factor, n - 1L)
    } else {
      integer(0)
    }
    cumulative[i, first_factor] * (prod(factors[indices]) - 1)
  }, numeric(1))
}

# Run the main function on the test triangle and ensure the outputs have the desired dimensions, structure, etc.
sensitivity <- mack_reserve_sensitivity(triangle)
stopifnot(identical(dim(sensitivity$total_reserve), c(3L, 3L)))
stopifnot(identical(dim(sensitivity$accident_year_sensitivity), c(3L, 3L, 3L)))
stopifnot(all(is.na(sensitivity$total_reserve[is.na(incremental)])))
stopifnot(all(is.finite(sensitivity$total_reserve[!is.na(incremental)])))

# For every observed value in the triangle, compute the central finite difference and compare it to the
# analytical result (should be equal to a tolerance of 2e-6)
for (k in seq_len(nrow(incremental))) {
  for (j in which(!is.na(incremental[k, ]))) {
    claim <- incremental[k, j]
    h <- 1e-5 * max(1, abs(claim))
    plus <- minus <- incremental
    plus[k, j] <- claim + h
    minus[k, j] <- claim - h
    finite_difference <- (
      recalculate_reserves(plus) - recalculate_reserves(minus)
    ) / (2 * h)
    analytic <- sensitivity$accident_year_sensitivity[k, j, ]
    stopifnot(isTRUE(all.equal(
      unname(finite_difference), unname(analytic), tolerance = 2e-6
    )))
    stopifnot(isTRUE(all.equal(
      sum(finite_difference), sensitivity$total_reserve[k, j],
      tolerance = 2e-6
    )))
  }
}

# Initialize and populate two new test triangles, incremental5 (the incremental) and triangle5 (the cumulative)
n5 <- 5L
incremental5 <- matrix(10 + seq_len(n5^2), nrow = n5)
for (i in seq_len(n5)) {
  observed <- seq_len(n5 - i + 1L)
  if (length(observed) < n5) {
    incremental5[i, (max(observed) + 1L):n5] <- NA_real_
  }
}
triangle5 <- incremental_to_cumulative(incremental5)

# Compare the output of mack_reserve_sensitivity to the expected dimensions and values given by
# the central finite difference
sensitivity5 <- mack_reserve_sensitivity(triangle5)
stopifnot(identical(dim(sensitivity5$accident_year_sensitivity), c(5L, 5L, 5L)))
for (k in seq_len(n5)) {
  for (j in seq_len(n5 - k + 1L)) {
    claim <- incremental5[k, j]
    h <- 1e-5 * max(1, abs(claim))
    plus <- minus <- incremental5
    plus[k, j] <- claim + h
    minus[k, j] <- claim - h
    finite_difference <- (
      recalculate_reserves(plus) - recalculate_reserves(minus)
    ) / (2 * h)
    analytic <- sensitivity5$accident_year_sensitivity[k, j, ]
    stopifnot(isTRUE(all.equal(
      unname(finite_difference), unname(analytic), tolerance = 2e-6
    )))
  }
}

# Change the original test triangle by a small amount and get the change from finite_reserve_change
delta <- 1e-3
change <- finite_reserve_change(triangle, 2, 1, delta)

# Compute the actual reserve change "by hand"
changed_incremental <- incremental
changed_incremental[2, 1] <- changed_incremental[2, 1] + delta
actual_total <- sum(recalculate_reserves(changed_incremental)) -
  sum(recalculate_reserves(incremental))

# Compare the results to ensure both the change is close to the "by hand" version and the derivative approx
stopifnot(isTRUE(all.equal(change$total$actual_change, actual_total)))
stopifnot(abs(change$total$actual_change - change$total$predicted_change) < 1e-5)

# One-period triangles have no future development and therefore zero reserve.] (check that)
one_period <- matrix(42)
one_period_sensitivity <- mack_reserve_sensitivity(one_period)
stopifnot(identical(unname(one_period_sensitivity$total_reserve), matrix(0)))

# Invalid triangle shapes and claim selections should fail with errors.
stopifnot(inherits(try(mack_reserve_sensitivity(matrix(1:6, 2, 3)),
                       silent = TRUE), "try-error"))
stopifnot(inherits(try(mack_reserve_sensitivity(matrix(c(1, NA, 2, 3), 2)),
                       silent = TRUE), "try-error"))
stopifnot(inherits(try(finite_reserve_change(triangle, 2, 3, 1),
                       silent = TRUE), "try-error"))
stopifnot(inherits(try(finite_reserve_change(triangle, 2, 1, NA_real_),
                       silent = TRUE), "try-error"))

message("reservesens base-R test suite passed.")
