#' Convert between cumulative and incremental claims triangles
#'
#' Rows represent accident years and columns represent development periods.
#' For cumulative input, the first development value is unchanged and later
#' increments are adjacent cumulative differences. For incremental input,
#' each cumulative value is the row-wise running sum. Missing values propagate
#' across the remainder of their row when converting increments to cumulative.
#'
#' @param triangle A numeric matrix or data frame containing the triangle to
#'   convert.
#' @return A numeric matrix with the same dimensions and dimnames.
#' @examples
#' cumulative <- matrix(c(100, 150, 120, NA), nrow = 2, byrow = TRUE)
#' cumulative_to_incremental(cumulative)
#' incremental <- matrix(c(100, 50, 120, NA), nrow = 2, byrow = TRUE)
#' incremental_to_cumulative(incremental)
#' @export
#
# `triangle` may be a numeric matrix or a data frame with numeric columns.
# Rows represent accident years and columns represent development periods.
# The first development value is already incremental; later values use
# X[i, j] = C[i, j] - C[i, j - 1].
# Missing cells (for example, the unobserved lower part of a triangle) remain
# missing. An increment is only calculated when both its cumulative value and
# the preceding cumulative value are observed.
cumulative_to_incremental <- function(triangle) {
  if (is.data.frame(triangle)) {
    if (!all(vapply(triangle, is.numeric, logical(1)))) {
      stop("All columns of `triangle` must be numeric.", call. = FALSE)
    }
    triangle <- as.matrix(triangle)
  } else if (!is.matrix(triangle)) {
    stop("`triangle` must be a numeric matrix or data frame.", call. = FALSE)
  }

  if (!is.numeric(triangle)) {
    stop("`triangle` must contain numeric values.", call. = FALSE)
  }

  if (nrow(triangle) == 0L || ncol(triangle) == 0L) {
    stop("`triangle` must have at least one row and one column.", call. = FALSE)
  }

  # Copy first so the first development column remains unchanged.
  incremental <- triangle

  if (ncol(triangle) > 1L) {
    for (j in 2:ncol(triangle)) {
      observed_pair <- !is.na(triangle[, j]) & !is.na(triangle[, j - 1L])
      incremental[observed_pair, j] <-
        triangle[observed_pair, j] - triangle[observed_pair, j - 1L]
      incremental[!observed_pair, j] <- NA_real_
    }
  }

  incremental
}

#' @rdname cumulative_to_incremental
#' @export
incremental_to_cumulative <- function(triangle) {
  if (is.data.frame(triangle)) {
    if (!all(vapply(triangle, is.numeric, logical(1)))) {
      stop("All columns of `triangle` must be numeric.", call. = FALSE)
    }
    triangle <- as.matrix(triangle)
  } else if (!is.matrix(triangle)) {
    stop("`triangle` must be a numeric matrix or data frame.", call. = FALSE)
  }

  if (!is.numeric(triangle) || is.complex(triangle)) {
    stop("`triangle` must contain real numeric values.", call. = FALSE)
  }

  if (nrow(triangle) == 0L || ncol(triangle) == 0L) {
    stop("`triangle` must have at least one row and one column.", call. = FALSE)
  }

  cumulative <- matrix(
    NA_real_,
    nrow = nrow(triangle),
    ncol = ncol(triangle),
    dimnames = dimnames(triangle)
  )

  for (i in seq_len(nrow(triangle))) {
    cumulative[i, ] <- cumsum(triangle[i, ])
  }

  cumulative
}

# Example:
# cumulative <- matrix(
#   c(100, 160, 190,
#     120, 180, NA,
#     140, NA,  NA),
#   nrow = 3,
#   byrow = TRUE
# )
# cumulative_to_incremental(cumulative)
