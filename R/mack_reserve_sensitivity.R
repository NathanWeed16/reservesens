# Calculate analytical reserve sensitivities for a cumulative loss triangle.
#
# The returned derivatives are with respect to observed incremental claims.
# Rows are accident years and columns are development periods. This version
# supports square triangles with the standard upper-left observed pattern.
#
# For a link factor f[s] = A[s] / B[s], the quotient rule gives
#   d f[s] / d X[k,j] = I(k <= n-s) / B[s] *
#     (I(j <= s+1) - f[s] * I(j <= s)).
# Accident-year reserve derivatives then follow from the product rule for the
# future link factors. Total-reserve derivatives sum the accident-year results.
#
#' Calculate analytical Mack reserve sensitivities
#'
#' @param cumulative_triangle A numeric square cumulative triangle. Observed
#'   values must occupy the upper-left triangle; unobserved cells must be `NA`.
#' @return A list containing `total_reserve` (an n-by-n derivative matrix),
#'   `accident_year_sensitivity` (an n-by-n-by-n array), and
#'   `development_factors` (the estimated link ratios).
#' @export
mack_reserve_sensitivity <- function(cumulative_triangle) {
  # Conversion supplies the observed-cell mask and confirms that the
  # cumulative triangle can be represented as row-wise increments.
  incremental <- cumulative_to_incremental(cumulative_triangle)
  cumulative_triangle <- as.matrix(cumulative_triangle)

  if (nrow(cumulative_triangle) != ncol(cumulative_triangle)) {
    stop("`cumulative_triangle` must be square.", call. = FALSE)
  }

  n <- nrow(cumulative_triangle)
  if (n == 0L) {
    stop("`cumulative_triangle` must have at least one row.", call. = FALSE)
  }

  if (any(is.nan(cumulative_triangle))) {
    stop("Use NA for unobserved cells; NaN is not supported.", call. = FALSE)
  }

  observed <- !is.na(incremental)
  for (i in seq_len(n)) {
    observed_through <- n - i + 1L
    if (!all(observed[i, seq_len(observed_through)]) ||
        (observed_through < n && any(observed[i, (observed_through + 1L):n]))) {
      stop(
        "Observed cells must form the standard upper-left loss triangle.",
        call. = FALSE
      )
    }
  }

  if (any(!is.finite(cumulative_triangle[observed]))) {
    stop("Observed cumulative values must be finite.", call. = FALSE)
  }

  # Estimate volume-weighted age-to-age factors from the observed rows:
  # f[s] = sum(C[1:(n-s), s+1]) / sum(C[1:(n-s), s]).
  development_factors <- numeric(max(0L, n - 1L))
  factor_denominators <- numeric(max(0L, n - 1L))
  if (n > 1L) {
    for (s in seq_len(n - 1L)) {
      rows <- seq_len(n - s)
      numerator <- sum(cumulative_triangle[rows, s + 1L])
      denominator <- sum(cumulative_triangle[rows, s])
      if (!is.finite(numerator) || !is.finite(denominator) || denominator == 0) {
        stop(
          sprintf(
            "The cumulative link-factor sums for development period %d are non-finite or have a zero denominator.",
            s
          ),
          call. = FALSE
        )
      }
      development_factors[s] <- numerator / denominator
      factor_denominators[s] <- denominator
    }
  }

  row_names <- rownames(cumulative_triangle)
  column_names <- colnames(cumulative_triangle)
  factor_names <- if (n > 1L) {
    paste0(seq_len(n - 1L), "-to-", 2:n)
  } else {
    character(0)
  }
  names(development_factors) <- factor_names

  sensitivity_dimnames <- list(
    claim_accident_year = row_names,
    claim_development_year = column_names,
    reserve_accident_year = row_names
  )
  by_accident_year <- array(
    NA_real_,
    dim = c(n, n, n),
    dimnames = sensitivity_dimnames
  )
  total_reserve <- matrix(
    NA_real_,
    nrow = n,
    ncol = n,
    dimnames = dimnames(cumulative_triangle)
  )

  for (k in seq_len(n)) {
    last_observed <- n - k + 1L

    for (j in seq_len(last_observed)) {
      # Differentiate each link factor affected by the incremental claim
      # X[k, j]. A cumulative value in row k includes this claim when j is
      # no later than that cumulative development period.
      factor_derivative <- numeric(max(0L, n - 1L))
      if (n > 1L) {
        for (s in seq_len(n - 1L)) {
          if (k <= n - s) {
            factor_derivative[s] <- (
              as.numeric(j <= s + 1L) -
                development_factors[s] * as.numeric(j <= s)
            ) / factor_denominators[s]
          }
        }
      }

      for (i in seq_len(n)) {
        # Accident year i is observed through first_factor = n - i + 1;
        # its reserve is C[i, first_factor] * (factor_product - 1).
        first_factor <- n - i + 1L
        factor_indices <- if (first_factor < n) {
          seq.int(first_factor, n - 1L)
        } else {
          integer(0)
        }
        factor_product <- prod(development_factors[factor_indices])

        # Product rule, written without dividing by a factor so zero factors
        # are handled as well.
        product_derivative <- 0
        for (s in factor_indices) {
          other_indices <- factor_indices[factor_indices != s]
          product_derivative <- product_derivative +
            prod(development_factors[other_indices]) * factor_derivative[s]
        }

        direct_derivative <- if (k == i) factor_product - 1 else 0
        reserve_derivative <- direct_derivative +
          cumulative_triangle[i, first_factor] * product_derivative
        by_accident_year[k, j, i] <- reserve_derivative
      }

      # The total-reserve derivative is the sum over reserve accident years.
      total_reserve[k, j] <- sum(by_accident_year[k, j, ])
    }
  }

  list(
    total_reserve = total_reserve,
    accident_year_sensitivity = by_accident_year,
    development_factors = development_factors
  )
}

