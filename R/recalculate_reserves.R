# Refit the volume-weighted development factors and all accident-year
# reserves for a cumulative triangle. This is the full recalculation used to
# measure the actual finite change.
#
#' Recalculate Mack chain-ladder reserves
#'
#' Recomputes the volume-weighted development factors and accident-year
#' reserves for a cumulative triangle.
#'
#' @param cumulative_triangle A numeric square cumulative triangle with the
#'   standard upper-left observed pattern and `NA` in unobserved cells.
#' @return A numeric vector of accident-year reserve estimates.
#' @keywords internal
recalculate_reserves <- function(cumulative_triangle) {
  cumulative_triangle <- as.matrix(cumulative_triangle)
  n_triangle <- nrow(cumulative_triangle)

  if (n_triangle != ncol(cumulative_triangle)) {
    stop("`cumulative_triangle` must be square.", call. = FALSE)
  }

  factors <- numeric(max(0L, n_triangle - 1L))

  # If the triangle is comprised of more than just one observation, calculate the development factors.
  if (n_triangle > 1L) {
    for (s in seq_len(n_triangle - 1L)) {
      rows <- seq_len(n_triangle - s)
      numerator <- sum(cumulative_triangle[rows, s + 1L])
      denominator <- sum(cumulative_triangle[rows, s])
      if (!is.finite(numerator) || !is.finite(denominator) || denominator == 0) {
        stop(
          sprintf(
            "Cannot recalculate reserves: invalid link-factor sums at development %d.",
            s
          ),
          call. = FALSE
        )
      }
      factors[s] <- numerator / denominator
    }
  }

  # Calculate the reserves using the factors we computed.
  reserves <- numeric(n_triangle)
  names(reserves) <- rownames(cumulative_triangle)
  for (i in seq_len(n_triangle)) {
    first_factor <- n_triangle - i + 1L
    factor_indices <- if (first_factor < n_triangle) {
      seq.int(first_factor, n_triangle - 1L)
    } else {
      integer(0)
    }
    reserves[i] <- cumulative_triangle[i, first_factor] *
      (prod(factors[factor_indices]) - 1)
  }

  reserves
}
