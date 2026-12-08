# Compare the actual and derivative-predicted reserve change for claims.
#
# The input is cumulative; claim coordinates refer to
# the corresponding incremental triangle and use 1-based matrix indices.
#
#' Recalculate reserves after changing incremental claims
#'
#' Applies additive changes to observed incremental claims, converts the
#' modified increments back to cumulative values, and refits the chain-ladder
#' factors. It also returns the first-order derivative prediction for comparison.
#'
#' @param cumulative_triangle A numeric square cumulative triangle with the
#'   standard upper-left observed pattern and `NA` in unobserved cells.
#' @param claim_accident_year Row index or vector of row indices for the
#'   incremental claims to change.
#' @param claim_development_year Column index or vector of column indices for
#'   the incremental claims to change.
#' @param delta Finite additive change or vector of additive changes, one for
#'   each selected claim. The three input vectors must have equal lengths. Each
#'   selected claim must be distinct, and all listed changes are applied
#'   together.
#' @return A list with changed claim details, per-accident-year results, and
#'   total-reserve results. Approximation error is actual minus predicted change.
#' @examples
#' triangle <- matrix(c(100, 150, 120, NA), nrow = 2, byrow = TRUE)
#' finite_reserve_change(triangle, 1, 1, delta = 1)$total
#' @export
finite_reserve_change <- function(
    cumulative_triangle,
    claim_accident_year,
    claim_development_year,
    delta) {
  if (!is.numeric(delta) || is.complex(delta) || length(delta) == 0L ||
      anyNA(delta) || any(!is.finite(delta))) {
    stop("`delta` must be a non-empty numeric vector of finite values.",
         call. = FALSE)
  }

  incremental <- cumulative_to_incremental(cumulative_triangle)
  cumulative_triangle <- as.matrix(cumulative_triangle)
  if (nrow(cumulative_triangle) != ncol(cumulative_triangle)) {
    stop("`cumulative_triangle` must be square.", call. = FALSE)
  }

  n <- nrow(incremental)
  validate_index <- function(index, name) {
    if (!is.numeric(index) || is.complex(index) || length(index) == 0L ||
        anyNA(index) || any(!is.finite(index)) || any(index < 1L | index > n) ||
        any(index != as.integer(index))) {
      stop(sprintf("`%s` must contain integer indices from 1 to %d.", name, n),
           call. = FALSE)
    }
    as.integer(index)
  }

  k <- validate_index(claim_accident_year, "claim_accident_year")
  j <- validate_index(claim_development_year, "claim_development_year")
  if (length(k) != length(j) || length(k) != length(delta)) {
    stop(
      "`claim_accident_year`, `claim_development_year`, and `delta` must have equal lengths.",
      call. = FALSE
    )
  }

  coordinates <- cbind(k, j)
  if (anyDuplicated(data.frame(k = k, j = j))) {
    stop("Each selected claim cell must be unique.", call. = FALSE)
  }
  original_claim <- incremental[coordinates]
  if (anyNA(original_claim)) {
    stop("All selected claim cells must be observed (not NA).", call. = FALSE)
  }

  changed_claim <- original_claim + delta
  if (any(!is.finite(changed_claim))) {
    stop("All changed incremental claims must remain finite.", call. = FALSE)
  }

  base_reserves <- recalculate_reserves(cumulative_triangle)
  changed_incremental <- incremental
  changed_incremental[coordinates] <- changed_claim
  # Rebuild the cumulative triangle; all later cumulative cells in a changed
  # accident year reflect the changed increment.
  changed_cumulative <- incremental_to_cumulative(changed_incremental)
  changed_reserves <- recalculate_reserves(changed_cumulative)

  # The analytical prediction is the local derivative multiplied by delta.
  sensitivity <- mack_reserve_sensitivity(cumulative_triangle)
  predicted_by_year <- numeric(n)
  for (claim_index in seq_along(delta)) {
    predicted_by_year <- predicted_by_year +
      sensitivity$accident_year_sensitivity[k[claim_index], j[claim_index], ] *
      delta[claim_index]
  }
  actual_by_year <- changed_reserves - base_reserves
  error_by_year <- actual_by_year - predicted_by_year

  year_labels <- rownames(cumulative_triangle)
  if (is.null(year_labels)) {
    year_labels <- as.character(seq_len(n))
  }

  by_accident_year <- data.frame(
    reserve_accident_year = year_labels,
    base_reserve = base_reserves,
    changed_reserve = changed_reserves,
    actual_change = actual_by_year,
    predicted_change = predicted_by_year,
    approximation_error = error_by_year,
    row.names = NULL
  )

  actual_total_change <- sum(actual_by_year)
  predicted_total_change <- sum(sensitivity$total_reserve[coordinates] * delta)
  total <- data.frame(
    base_reserve = sum(base_reserves),
    changed_reserve = sum(changed_reserves),
    actual_change = actual_total_change,
    predicted_change = predicted_total_change,
    approximation_error = actual_total_change - predicted_total_change
  )

  list(
    claim_change = list(
      accident_year_index = k,
      development_year_index = j,
      original_increment = original_claim,
      delta = delta,
      changed_increment = changed_claim
    ),
    by_accident_year = by_accident_year,
    total = total
  )
}

